module Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , FieldAction (..)
    , Prepare
    , PrepareIn
    , Render
    , ordinaryCall
    , renderCall
    , fieldAction
    , applyArguments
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
import Cost.Translate.Frontend.Syntax (argumentKey, fieldName)
import Cost.Translate.Output qualified as O
import Data.Maybe (isNothing)
import GHC

type Argument = ([O.Stmt], O.Expr)
data FieldAction = FieldAction
    { prerequisites :: [O.Stmt]
    , actionBody :: O.Expr
    }
type PrepareIn m = String -> LHsExpr GhcRn -> m Argument
type Prepare = PrepareIn (Either String)
type Render = LHsExpr GhcRn -> Either String O.Expr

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
        named form n args = do
            Function target count <- resolve env n
            let saturated = length args == count
                wrap = if saturated then id else O.ret
                slots = inputs env site args
                hoist = saturated && form /= SelectorCall
            guard (saturated || (form == PrefixCall && length args < count))
            pure (Call slots (wrap . O.call target) hoist)

renderCall :: (Monad m) => PrepareIn m -> Call -> m O.Expr
renderCall prepare (Call args invoke _) =
    (`lazyArguments` invoke) <$> traverse (uncurry prepare) args

applyArguments ::
    Env ->
    Prepare ->
    LHsExpr GhcRn ->
    ([O.Expr] -> O.Expr) ->
    [LHsExpr GhcRn] ->
    Either String O.Expr
applyArguments env prepare site finish args =
    renderCall prepare (Call (inputs env site args) finish False)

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
        pure (FieldAction (concatMap fst plans) (lazyArguments inside invoke))
    _ -> FieldAction [] <$> render expr
    where
        plan n arg
            | isNothing (reuseThunk env arg)
            , Just value <- pureScalar env arg =
                let (bind, ref) = suspendArgument n (O.ret value)
                 in (bind, pure ([], ref))
            | otherwise = ([], prepare n arg)

bare :: LHsExpr GhcRn -> LHsExpr GhcRn
bare expr = case unLoc expr of
    HsPar _ nested -> bare nested
    _ -> expr
