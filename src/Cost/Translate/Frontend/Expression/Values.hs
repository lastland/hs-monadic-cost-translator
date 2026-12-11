module Cost.Translate.Frontend.Expression.Values
    ( knownValue
    , reference
    , pureScalar
    , returningScalarIn
    , withScalar
    , withBoolOperand
    , returnBoolOperand
    ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans.Class (MonadTrans (lift))
import Control.Monad.Trans.Identity (IdentityT (..))
import Cost.Translate.Builtins (ValueBuiltin (UnitValue), builtinValue)
import Cost.Translate.Callable (spine)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Scalar
import Cost.Translate.Frontend.Expression.Thunks (reuseThunk)
import Cost.Translate.Frontend.NamePlan (plannedActions, plannedOperands)
import Cost.Translate.Frontend.Resolve (resolveAt)
import Cost.Translate.Frontend.Syntax (actionKey, argumentKey)
import Cost.Translate.Output qualified as O
import Cost.Translate.Primitive (Primitive (..))
import Cost.Translate.Typed (hasFreshAnnotationVariables, sourceKey)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import GHC
import GHC.Builtin.Types (boolTy, charTy, unitTy)
import GHC.Core.TyCo.Compare (eqType)

type Expression = LHsExpr GhcRn
type PrepareIn m = Env -> String -> Expression -> m ([O.Stmt], O.Expr)
type Prepare = PrepareIn (Either String)
type BranchIn m = Env -> O.Expr -> m O.Expr
type Branch = BranchIn (Either String)

data ScalarValue
    = Ready [O.Stmt] Env O.Expr
    | Action [O.Stmt] Env O.Expr (Maybe (O.Expr -> Env))

consume ::
    (Monad m) =>
    (Bool -> BranchIn m) ->
    String ->
    ScalarValue ->
    m O.Expr
consume branch _ (Ready before env value) =
    O.doE before <$> branch (not (null before)) env value
consume branch name (Action before env action scope) =
    O.doE (before ++ [O.bind name action])
        <$> branch (isJust scope) (maybe env ($ value) scope) value
    where
        value = O.v name

returningScalarIn ::
    (MonadTrans t, Monad (t (Either String))) =>
    PrepareIn (t (Either String)) ->
    PrepareIn (t (Either String)) ->
    Env ->
    Expression ->
    Maybe (t (Either String) O.Expr)
returningScalarIn direct isolated env expr =
    emitStrictPrimitiveIn
        direct
        isolated
        env
        expr
        (\_ value -> pure (O.ret value))

withScalar ::
    Prepare ->
    Env ->
    Expression ->
    Branch ->
    Maybe (Either String O.Expr)
withScalar prepare env expr branch =
    emitBoolCondition env prepare expr branch
        <|> emitStrictPrimitive env prepare expr branch

emitBoolCondition ::
    Env ->
    Prepare ->
    Expression ->
    Branch ->
    Maybe (Either String O.Expr)
emitBoolCondition env prepare expression branch = do
    (_, ty) <- reference env expression
    guard (eqType ty boolTy)
    let (var, _) = spine expression
        site = actionKey "condition" (getLocA var)
    name <- Map.lookup site (plannedActions (namePlan env))
    pure (withBoolOperand prepare env name name var branch)

withBoolOperand ::
    Prepare ->
    Env ->
    String ->
    String ->
    Expression ->
    Branch ->
    Either String O.Expr
withBoolOperand prepare env thunkName valueName expr branch = do
    value <- operand prepare env boolTy thunkName expr
    let scoped = case value of
            Ready {} -> value
            Action before env' act scope ->
                Action [] env' (O.doE before act) scope
    consume (const branch) valueName scoped

returnBoolOperand ::
    Prepare -> Env -> String -> Expression -> Either String O.Expr
returnBoolOperand prepare env thunkName expr = do
    value <- operand prepare env boolTy thunkName expr
    pure $ case value of
        Ready before _ rhs -> O.doE before (O.ret rhs)
        Action before _ act _ -> O.doE before act

reference :: Env -> Expression -> Maybe (Name, Type)
reference env expression = case unLoc expression of
    HsPar _ nested -> reference env nested
    ExprWithTySig _ nested signature -> do
        pair@(_, ty) <- reference env nested
        checkSignature env expression signature ty
        pure pair
    HsVar _ located -> do
        let name = unLoc located
            key = sourceKey (getLocA expression)
        Thunk _ <- resolveAt env expression name
        (ty, _) <- Map.lookup key (inferredExpressions env)
        pure (name, ty)
    _ -> Nothing

knownValue :: Env -> Expression -> Maybe (Type, O.Expr)
knownValue env expression = do
    key@(_, ty) <- reference env expression
    (ty,) <$> knownScalar env key

remember :: Env -> Type -> Expression -> Maybe (O.Expr -> Env)
remember env expected expression = case reference env expression of
    Just key@(_, ty)
        | eqType ty expected -> Just (\value -> rememberScalar key value env)
    _ -> Nothing

operand ::
    (Monad m) =>
    PrepareIn m ->
    Env ->
    Type ->
    String ->
    Expression ->
    m ScalarValue
operand prepare env expected thunkName expression
    | Just call <- scalarCall env expression
    , eqType expected (scalarResultType call)
    , Just (before, scope, value) <- strictTree env call =
        pure (Ready before scope value)
    | Just value <- valueAt env expected expression = pure (Ready [] env value)
    | otherwise = do
        (before, thunk) <- prepare env thunkName expression
        let action = O.call "M.force" [thunk]
        pure (Action before env action (remember env expected expression))

strictTree :: Env -> ScalarCall -> Maybe ([O.Stmt], Env, O.Expr)
strictTree env call = do
    StrictOperator op <- pure (scalarOperation call)
    let site = argumentKey (scalarSite call)
        child = strictChild (scalarOperandType call)
    (a, b) <- Map.lookup site (plannedOperands (namePlan env))
    (left, inner, lhs) <- child env a (scalarLeft call)
    (right, outer, rhs) <- child inner b (scalarRight call)
    pure (left ++ right, outer, O.op op lhs rhs)
    where
        strictChild ty scope binder expr =
            case reference scope expr of
                Just key@(_, actual) | eqType ty actual ->
                    case knownValue scope expr of
                        Just (_, value) -> pure ([], scope, value)
                        Nothing -> do
                            thunk <- reuseThunk scope expr
                            let value = O.v binder
                                force = O.bind binder (O.call "M.force" [thunk])
                                next = rememberScalar key value scope
                            pure ([force], next, value)
                _
                    | Just value <- scalarLiteral scope ty expr ->
                        pure ([], scope, value)
                _ -> do
                    nested <- scalarCall scope expr
                    guard (eqType ty (scalarResultType nested))
                    strictTree scope nested

emitStrictPrimitive ::
    Env ->
    Prepare ->
    Expression ->
    Branch ->
    Maybe (Either String O.Expr)
emitStrictPrimitive env prepare expression branch =
    runIdentityT
        <$> emitStrictPrimitiveIn
            (lifted prepare)
            (lifted prepare)
            env
            expression
            (\scope value -> IdentityT (branch scope value))
    where
        lifted f scope slot expr = IdentityT (f scope slot expr)

emitStrictPrimitiveIn ::
    (MonadTrans t, Monad (t (Either String))) =>
    PrepareIn (t (Either String)) ->
    PrepareIn (t (Either String)) ->
    Env ->
    Expression ->
    BranchIn (t (Either String)) ->
    Maybe (t (Either String) O.Expr)
emitStrictPrimitiveIn direct isolated env expression branch = do
    call <- scalarCall env expression
    StrictOperator op <- pure (scalarOperation call)
    let site = argumentKey (scalarSite call)
        ty = scalarOperandType call
        values = Map.lookup site (plannedOperands (namePlan env))
    pure $ case (argumentNames env site 2, values) of
        ([x, y], Just (a, b)) -> do
            left <- operand direct env ty x (scalarLeft call)
            let next introduced scope lhs = do
                    let prepareRight = if introduced then isolated else direct
                    right <- operand prepareRight scope ty y (scalarRight call)
                    let finish _ inner rhs = branch inner (O.op op lhs rhs)
                    consume finish b right
            consume next a left
        _ -> lift (Left "strict scalar argument layout mismatch")

pureScalar :: Env -> Expression -> Maybe O.Expr
pureScalar env = fmap snd . typedValue env

valueAt :: Env -> Type -> Expression -> Maybe O.Expr
valueAt env expected expression = do
    (actual, value) <- typedValue env expression
    guard (eqType expected actual)
    pure value

typedValue :: Env -> Expression -> Maybe (Type, O.Expr)
typedValue env expression = case unLoc expression of
    HsPar _ nested -> typedValue env nested
    ExprWithTySig _ nested signature -> do
        guard (not (hasFreshAnnotationVariables signature))
        (ty, _) <- Map.lookup site (inferredExpressions env)
        (ty,) <$> valueAt env ty nested
    HsOverLit {} -> Map.lookup site (scalarEvidence env) >>= literal
    HsLit {} -> literal charTy
    HsVar _ name | builtinValue (unLoc name) == Just UnitValue -> literal unitTy
    HsVar {} -> knownValue env expression <|> literal boolTy
    _ -> do
        call <- scalarCall env expression
        ([], _, value) <- strictTree env call
        pure (scalarResultType call, value)
    where
        site = sourceKey (getLocA expression)
        literal ty = (ty,) <$> scalarLiteral env ty expression
