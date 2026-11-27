module Cost.Translate.Frontend.Expression.Constructors
    ( construction
    , renderConstruction
    , suspendConstruction
    ) where

import Control.Monad (guard, unless, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Cost.Translate.Callable (spine)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , Prepare
    , fieldThunk
    )
import Cost.Translate.Frontend.Expression.Thunks
import Cost.Translate.Frontend.Resolve (resolve)
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Output qualified as O
import Data.Bifunctor (second)
import GHC
import GHC.Types.Basic (Boxity (..))

-- Collect only definitions in this constructor tree. Each field still supplies
-- its allocation statements to its immediate parent, in field order.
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

-- When the whole tree is an argument, keep its sibling definitions together
-- at that allocation. A small argument with no named children stays inline.
suspendConstruction :: String -> Construction -> Argument
suspendConstruction slot (Construction ds@(_ : _) (Just name) body) =
    let (allocation, ref) = suspendArgument slot (O.v name)
     in (O.letS (ds ++ [O.val name [] body]) : allocation, ref)
suspendConstruction slot tree = suspendArgument slot (renderConstruction tree)

construction ::
    Env -> Prepare -> LHsExpr GhcRn -> Maybe (Either String Construction)
construction env prepare = fmap collectAction . wrapped
    where
        node expr = case unLoc expr of
            ExplicitTuple _ [Present _ a, Present _ b] Boxed ->
                Just (positional "M.PairT" [a, b])
            ExplicitList _ elements -> Just (list 0 elements)
            RecordCon _ name fields -> do
                Constructor con count labels <- lookupEnv (unLoc name) env
                pure $ do
                    unless (length labels == count) $
                        lift (Left "record construction field layout mismatch")
                    construct env key con (recordFields child labels fields)
            HsApp {} -> uncurry named (spine expr)
            OpApp _ l op r
                | HsVar _ n <- unLoc op
                , builtin (unLoc n) "GHC.Types" ":" ->
                    Just (positional "L.ConsT" [l, r])
                | otherwise -> named op [l, r]
            _ -> Nothing
            where
                key = argumentKey expr
                positional con = construct env key con . map child
                named op args = do
                    HsVar _ n <- pure (unLoc op)
                    Constructor con count _ <- resolve env (unLoc n)
                    guard (length args == count)
                    pure (positional con args)
                list _ [] = pure (Nothing, O.ret (O.v "L.NilT"))
                list depth (x : xs) =
                    construct
                        env
                        (listKey expr depth)
                        "L.ConsT"
                        [child x, suspendChild (list (depth + 1) xs)]
        child expr slot = case wrapped expr of
            Just build -> suspendChild build slot
            Nothing -> lift (fieldThunk env prepare slot expr)
        wrapped expr = case unLoc expr of
            HsPar _ nested -> wrapped nested
            ExprWithTySig _ nested sig ->
                signedAction env expr sig <$> wrapped nested
            _ -> node expr

signedAction :: Env -> LHsExpr GhcRn -> LHsSigWcType GhcRn -> Action -> Action
signedAction env expr sig action =
    second (annotateAction env expr sig) <$> case sig_bndrs annotated of
        -- An explicit forall scopes its variables over the annotated body.
        HsOuterExplicit _ (_ : _) -> do
            tree@(Construction _ name _) <- lift (collectAction action)
            pure (name, renderConstruction tree)
        _ -> action
    where
        annotated = unLoc (hswc_body sig)

recordFields ::
    (LHsExpr GhcRn -> Field) -> [Name] -> HsRecordBinds GhcRn -> [Field]
recordFields child labels fields = map field labels
    where
        supplied =
            [ (fieldName (unLoc (hfbLHS f)), hfbRHS f)
            | L _ f <- rec_flds fields
            ]
        field label = maybe missing child (lookup label supplied)
        missing slot = pure (suspendArgument slot absent)
        absent = O.ret (failureExpr "source missing record field")

construct :: Env -> String -> String -> [Field] -> Action
construct env key con fields = do
    arguments <- zipWithM ($) fields (argumentNames env key (length fields))
    let name
            | all (null . fst) arguments = Nothing
            | otherwise = Just (plannedAction env (constructorActionKey key))
    pure (name, lazyArguments arguments (returnConstructor con))

suspendChild :: Action -> Field
suspendChild build slot = do
    (name, body) <- build
    case name of
        Nothing -> pure (suspendArgument slot body)
        Just label -> do
            modify' (O.val label [] body :)
            pure (suspendArgument slot (O.v label))
