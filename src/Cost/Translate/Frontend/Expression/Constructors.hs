module Cost.Translate.Frontend.Expression.Constructors
    ( emitConstruction
    , prepareThunk
    ) where

import Control.Monad (zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , Prepare
    , Render
    , fieldAction
    )
import Cost.Translate.Frontend.Expression.ConstructorSites
import Cost.Translate.Frontend.Expression.Thunks
import Cost.Translate.Frontend.Resolve (constructorResolver)
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Output qualified as O
import Data.Bifunctor (first, second)
import GHC

type Build = StateT [O.Decl] (Either String)
type Action = Build (Maybe String, O.Expr)
type Field = String -> Build Argument

data Construction = Construction [O.Decl] (Maybe String) O.Expr

collectAction :: Action -> Either String Construction
collectAction build = do
    ((name, body), declarations) <- runStateT build []
    pure (Construction (reverse declarations) name body)

renderConstruction :: Construction -> O.Expr
renderConstruction (Construction declarations _ body) = O.letE declarations body

suspendConstruction :: String -> Construction -> Argument
suspendConstruction slot (Construction ds (Just name) body) =
    let (allocation, ref) = suspendArgument slot (O.v name)
     in (O.letS (ds ++ [O.val name [] body]) : allocation, ref)
suspendConstruction slot tree = suspendArgument slot (renderConstruction tree)

emitConstruction ::
    Env -> Render -> LHsExpr GhcRn -> Maybe (Either String O.Expr)
emitConstruction env render =
    fmap (fmap renderConstruction . collectAction) . node env render

prepareThunk :: Env -> Render -> Prepare
prepareThunk env render slot expr
    | Just thunk <- reuseThunk env expr = pure ([], thunk)
    | Just build <- wrapped env (node env render) expr =
        suspendConstruction slot <$> collectAction build
    | otherwise = suspendArgument slot <$> render expr

type Recognize = LHsExpr GhcRn -> Maybe Action

node :: Env -> Render -> Recognize
node env render expr = case constructorSite (constructorResolver env) expr of
    Just (Fields con fields) ->
        Just (construct env (argumentKey expr) con (map fieldPlan fields))
    Just (Cells xs) -> Just (list 0 xs)
    Just InvalidRecord ->
        Just (lift (Left "record construction field layout mismatch"))
    Nothing -> Nothing
    where
        list _ [] = pure (Nothing, O.ret (O.v "L.NilT"))
        list depth (x : xs) =
            construct
                env
                (listKey expr depth)
                "L.ConsT"
                [child x, suspendChild (list (depth + 1) xs)]
        fieldPlan = maybe missing child
        missing slot = pure (suspendArgument slot absent)
        absent = O.ret (failureExpr "source missing record field")
        child field slot
            | Just thunk <- reuseThunk env field = pure ([], thunk)
            | Just build <- wrapped env (node env render) field =
                suspendChild build slot
            | otherwise = do
                let prepare = prepareThunk env render
                (before, body) <- lift (fieldAction env prepare render field)
                let name
                        | compound body =
                            Just (plannedAction env (fieldActionKey field))
                        | otherwise = Nothing
                suspend before slot (name, body)

wrapped :: Env -> Recognize -> Recognize
wrapped env recognize = go
    where
        go expr = case unLoc expr of
            HsPar _ nested -> go nested
            ExprWithTySig _ e sig -> signedAction env expr sig <$> go e
            _ -> recognize expr

signedAction :: Env -> LHsExpr GhcRn -> LHsSigWcType GhcRn -> Action -> Action
signedAction env expr sig action =
    second (annotateAction env expr sig) <$> case sig_bndrs annotated of
        HsOuterExplicit _ (_ : _) -> do
            tree@(Construction _ name _) <- lift (collectAction action)
            pure (name, renderConstruction tree)
        _ -> action
    where
        annotated = unLoc (hswc_body sig)

compound :: O.Expr -> Bool
compound e = case unLoc e of
    HsPar _ nested -> compound nested
    ExprWithTySig _ nested _ -> compound nested
    HsApp _ fn _ -> compound fn
    HsAppType _ fn _ -> compound fn
    HsVar {} -> False
    _ -> True

construct :: Env -> String -> String -> [Field] -> Action
construct env key con fields = do
    arguments <- zipWithM ($) fields (argumentNames env key (length fields))
    let name
            | all (null . fst) arguments = Nothing
            | otherwise = Just (plannedAction env (constructorActionKey key))
    pure (name, lazyArguments arguments (returnConstructor con))

suspendChild :: Action -> Field
suspendChild build slot = build >>= suspend [] slot

suspend :: [O.Stmt] -> String -> (Maybe String, O.Expr) -> Build Argument
suspend prefix slot (name, body) = do
    (before, action) <- case name of
        Nothing -> pure (prefix, body)
        Just label -> (,O.v label) <$> define prefix (O.val label [] body)
    pure (first (before ++) (suspendArgument slot action))
    where
        define [] declaration = [] <$ modify' (declaration :)
        define stmts declaration = pure (stmts ++ [O.letS [declaration]])
