module Cost.Translate.Frontend.Expression.Constructors
    ( emitCallOrConstruction
    , prepareThunk
    ) where

import Control.Applicative ((<|>))
import Control.Monad (zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , FieldAction (..)
    , Prepare
    , PrepareIn
    , Render
    , fieldAction
    , ordinaryCall
    , renderCall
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

collectAction :: Action -> Either String (Maybe String, O.Expr)
collectAction build = do
    ((name, body), declarations) <- runStateT build []
    pure (name, O.letE (reverse declarations) body)

emitCallOrConstruction ::
    Env -> Render -> LHsExpr GhcRn -> Maybe (Either String O.Expr)
emitCallOrConstruction env render =
    fmap (fmap snd . collectAction) . callOrNode env render

prepareThunk :: Env -> Render -> Prepare
prepareThunk env render slot expr = do
    (arg, defs) <- runStateT (input env render slot expr) []
    pure (first ([O.letS (reverse defs) | not (null defs)] ++) arg)

input :: Env -> Render -> PrepareIn Build
input env render slot expr
    | Just thunk <- reuseThunk env expr = pure ([], thunk)
    | Just build <- wrapped env (callOrNode env render) expr =
        suspendChild build slot
    | otherwise = suspendArgument slot <$> lift (render expr)

type Recognize = LHsExpr GhcRn -> Maybe Action

callOrNode :: Env -> Render -> Recognize
callOrNode env render expr =
    node env render expr <|> do
        call <- ordinaryCall env expr
        pure ((Nothing,) <$> renderCall (input env render) call)

node :: Env -> Render -> Recognize
node env render expr = case constructorSite (constructorResolver env) expr of
    Just (Fields con fields) ->
        Just (construct env (argumentKey expr) con (map fieldPlan fields))
    Just (Cells xs) -> Just (list (listCellKeys expr xs))
    Just InvalidRecord ->
        Just (lift (Left "record construction field layout mismatch"))
    Nothing -> Nothing
    where
        list [] = pure (Nothing, O.ret (O.v "L.NilT"))
        list ((key, x) : xs) =
            construct env key "L.ConsT" [child x, suspendChild (list xs)]
        fieldPlan = maybe missing child
        missing slot = pure (suspendArgument slot absent)
        absent = O.ret (failureExpr "source missing record field")
        child field slot
            | Just thunk <- reuseThunk env field = pure ([], thunk)
            | Just build <- wrapped env (node env render) field =
                suspendChild build slot
            | otherwise = do
                FieldAction {prerequisites, actionBody} <-
                    fieldAction env (input env render) value field
                let name
                        | compound actionBody =
                            Just (plannedAction env (fieldActionKey field))
                        | otherwise = Nothing
                suspend prerequisites slot (name, actionBody)
        value field = case wrapped env (callOrNode env render) field of
            Just build -> snd <$> build
            Nothing -> lift (render field)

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
        HsOuterExplicit _ (_ : _) -> lift (collectAction action)
        _ -> action
    where
        annotated = unLoc (hswc_body sig)

compound :: O.Expr -> Bool
compound e = any block (collect e :: [HsExpr GhcPs])
    where
        block HsDo {} = True
        block HsLet {} = True
        block HsIf {} = True
        block HsCase {} = True
        block HsLam {} = True
        block _ = False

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
