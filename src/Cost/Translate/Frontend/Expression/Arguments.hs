module Cost.Translate.Frontend.Expression.Arguments
    ( Argument
    , FieldAction (..)
    , Prepare
    , PrepareIn
    , Render
    , ordinaryCall
    , renderCall
    , fieldAction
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
        let body = lazyArguments inside invoke
            inline = singleAllocation (concatMap fst inside) || blockFree body
        pure (FieldAction (concatMap fst plans) body inline)
    _ -> do
        body <- render expr
        pure (FieldAction [] body (blockFree body))
    where
        singleAllocation :: [O.Stmt] -> Bool
        singleAllocation [L _ (BindStmt _ _ (L _ (HsApp _ f arg)))]
            | HsVar _ n <- unLoc f
            , unLoc n == O.rdr varName "M.lazy" =
                blockFree arg && unLoc n `notElem` collect arg
        singleAllocation _ = False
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

blockFree :: O.Expr -> Bool
blockFree e = not (any block (collect e :: [HsExpr GhcPs]))
    where
        block HsDo {} = True
        block HsLet {} = True
        block HsIf {} = True
        block HsCase {} = True
        block HsLam {} = True
        block _ = False
