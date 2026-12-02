module Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , FieldAction (..)
    , Prepare
    , PrepareIn
    , Render
    , ordinaryCall
    , renderCall
    , fieldAction
    , matchInlineableShortBind
    ) where

import Control.Monad (guard)
import Cost.Translate.Callable (spine)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Thunks
    ( lazyArguments
    , reuseThunk
    , suspendArgument
    )
import Cost.Translate.Frontend.Expression.Values (pureScalar)
import Cost.Translate.Frontend.Resolve (resolve)
import Cost.Translate.Frontend.Syntax (argumentKey, collect, fieldName)
import Cost.Translate.Output qualified as O
import Data.Maybe (isNothing)
import GHC
import GHC.Types.Name.Occurrence (varName)

type Argument = ([O.Stmt], O.Expr)
data FieldAction = FieldAction
    { prerequisites :: [O.Stmt]
    , actionBody :: O.Expr
    , inlineAction :: Bool
    }
type PrepareIn m = String -> LHsExpr GhcRn -> m Argument
type Prepare = PrepareIn (Either String)
type Render = Env -> LHsExpr GhcRn -> Either String O.Expr

type Input = (String, LHsExpr GhcRn)
data Call = Call [Input] ([O.Expr] -> O.Expr) Bool
data CallForm = PrefixCall | InfixCall | SelectorCall deriving (Eq)

inputs :: Env -> LHsExpr GhcRn -> [LHsExpr GhcRn] -> [Input]
inputs env site args =
    zip (argumentNames env (argumentKey site) (length args)) args

ordinaryCall :: Env -> LHsExpr GhcRn -> Maybe Call
ordinaryCall env site = case unLoc site of
    HsApp {} -> case spine site of
        (L _ (HsVar _ n), args) -> named PrefixCall (unLoc n) args
        (L _ (HsRecSel _ f), [arg]) -> named SelectorCall (fieldName f) [arg]
        _ -> Nothing
    OpApp _ l (L _ (HsVar _ n)) r -> named InfixCall (unLoc n) [l, r]
    _ -> Nothing
    where
        named form n args = case resolve env n of
            Just (Function target count) ->
                call form count (O.call target) (form /= SelectorCall) args
            Just (Adapter fn count) ->
                call form count (O.app fn) False args
            _ -> Nothing
        call form count invoke allowHoist args = do
            let saturated = length args == count
                wrap = if saturated then id else O.ret
                slots = inputs env site args
            guard (saturated || (form == PrefixCall && length args < count))
            pure (Call slots (wrap . invoke) (saturated && allowHoist))

renderCall :: (Monad m) => PrepareIn m -> Call -> m O.Expr
renderCall prepare (Call args invoke _) =
    (`lazyArguments` invoke) <$> traverse (uncurry prepare) args

fieldAction ::
    (Monad m) =>
    Env ->
    PrepareIn m ->
    (LHsExpr GhcRn -> m O.Expr) ->
    LHsExpr GhcRn ->
    m FieldAction
fieldAction env prepare render expr = case ordinaryCall env (bare expr) of
    Just (Call args invoke True) -> do
        let plans = map (uncurry plan) args
        inside <- traverse snd plans
        pure (classify (concatMap fst plans) (lazyArguments inside invoke))
    _ -> classify [] <$> render expr
    where
        plan n arg
            | isNothing (reuseThunk env arg)
            , Just value <- pureScalar env arg =
                let (bind, ref) = suspendArgument n (O.ret value)
                 in (bind, pure ([], ref))
            | otherwise = ([], prepare n arg)

classify :: [O.Stmt] -> O.Expr -> FieldAction
classify before body = case matchInlineableShortBind body of
    Just action -> FieldAction before action True
    Nothing -> FieldAction before body (blockFree body)

matchInlineableShortBind :: O.Expr -> Maybe O.Expr
matchInlineableShortBind (L loc (HsPar ext inner)) =
    L loc . HsPar ext <$> matchInlineableShortBind inner
matchInlineableShortBind (L loc (ExprWithTySig ext inner sig)) =
    (\action -> L loc (ExprWithTySig ext action sig))
        <$> matchInlineableShortBind inner
matchInlineableShortBind body = do
    HsDo _ (DoExpr Nothing) stmts <- pure (unLoc body)
    [L _ (BindStmt _ pat rhs), L _ (LastStmt _ end _ _)] <- pure (unLoc stmts)
    VarPat _ binder <- pure (unLoc pat)
    HsApp _ f arg <- pure (unLoc rhs)
    let lazy = O.rdr varName "M.lazy"
    guard (headName f == Just lazy && blockFree arg && blockFree end)
    guard (lazy `notElem` collect arg)
    HsApp _ fn lastArg <- pure (unLoc end)
    case unLoc lastArg of
        HsVar _ use
            | unLoc use == unLoc binder
            , unLoc binder `notElem` collect fn ->
                pure (O.op ">>=" rhs fn)
        _ -> body <$ guard (unLoc binder `elem` collect end)
    where
        headName e = case unLoc e of
            HsVar _ n -> Just (unLoc n)
            HsAppType _ fn _ -> headName fn
            _ -> Nothing

bare :: LHsExpr GhcRn -> LHsExpr GhcRn
bare expr = case unLoc expr of
    HsPar _ nested -> bare nested
    _ -> expr

blockFree :: O.Expr -> Bool
blockFree e = not (any block (collect e :: [HsExpr GhcPs]))
    where
        block HsDo {} = True
        block HsLet {} = True
        block HsIf {} = True
        block HsCase {} = True
        block HsLam {} = True
        block _ = False
