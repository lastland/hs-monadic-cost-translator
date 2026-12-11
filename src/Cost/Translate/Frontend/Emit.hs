module Cost.Translate.Frontend.Emit (emitBind) where

import Control.Monad (unless, void)
import Cost.Translate.Builtins (ValueBuiltin (ErrorValue), builtinValue)
import Cost.Translate.Callable (spine)
import Cost.Translate.Frontend.Allocation (freshPrimed)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Conditions
import Cost.Translate.Frontend.Expression.Constructors
import Cost.Translate.Frontend.Expression.Thunks
import Cost.Translate.Frontend.Expression.Values (knownValue)
import Cost.Translate.Frontend.Gates
import Cost.Translate.Frontend.LocalValues
import Cost.Translate.Frontend.Match.Facts (inheritScalars)
import Cost.Translate.Frontend.Match.Fallback (withFallback)
import Cost.Translate.Frontend.Patterns
import Cost.Translate.Frontend.Resolve
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Output qualified as O
import Data.Map.Strict qualified as Map
import GHC
import GHC.Data.Bag (bagToList)
import GHC.Types.Basic (RecFlag (..))

emitBind :: Env -> LHsBind GhcRn -> Either String O.Decl
emitBind outer binding = case unLoc binding of
    FunBind _ name matches -> do
        let params = parameterNames outer (unLoc name) matches
        body <- matchesWith emitMatchBody outer Nothing (map O.v params) matches
        fname <- case lookupEnv (unLoc name) outer of
            Just (Function n _) -> Right n
            _ -> Left "expected function binding"
        pure
            ( O.val
                fname
                (map O.p params)
                (O.doE [O.thenS tick | arity matches > 0] body)
            )
    _ -> bindingError binding

emitGuards ::
    Env -> [LGRHS GhcRn (LHsExpr GhcRn)] -> GuardEnd -> Either String O.Expr
emitGuards env [] fallback = fallback env Right
emitGuards env (located@(L _ (GRHS _ guards body)) : rest) fallback = do
    let failures = scanr ((||) . canMiss) False guards
    unless (or failures) (void (emitGuards env rest fallback))
    emitGuardStatements env body (zip guards (drop 1 failures)) following
    where
        canMiss (L _ statement) = case statement of
            LetStmt {} -> False
            BodyStmt _ expr _ _ -> constantCondition env expr /= Just True
            BindStmt _ pat _ -> not (totalPattern env pat)
            _ -> True
        following scope build = case rest of
            [] -> fallback (inheritScalars scope env) build
            _ -> do
                next <- emitGuards (inheritScalars scope env) rest fallback
                withFallback label next build
        label = actionName env "nextGuard" (getLocA located)

emitMatchBody ::
    Env -> Match GhcRn (LHsExpr GhcRn) -> GuardEnd -> Either String O.Expr
emitMatchBody env match failure =
    withLocals env (grhssLocalBinds rhs) $ \scope ->
        emitGuards scope (grhssGRHSs rhs) failure
    where
        rhs = m_grhss match

emitGuardStatements ::
    Env ->
    LHsExpr GhcRn ->
    [(GuardLStmt GhcRn, Bool)] ->
    GuardEnd ->
    Either String O.Expr
emitGuardStatements scope body [] _
    | probingMatchExit scope = Right (O.tuple [])
    | otherwise = emitExpr scope body
emitGuardStatements env body ((L _ (BodyStmt _ expr _ _), later) : gs) next =
    underCondition emitThunk emitExpr env expr continue
    where
        continue common choose
            | constantCondition env expr == Just True =
                choose (yes next) (const (Right (O.tuple [])))
            | later = next common $ \miss ->
                let joined _ build = build miss
                 in choose (yes joined) (const (Right miss))
            | otherwise = choose (yes next) (`next` Right)
        yes end scope = emitGuardStatements scope body gs end
emitGuardStatements scope body ((s@(L _ (BindStmt _ pat expr)), _) : gs) next =
    withMatchThunk scope (actionName scope "guardThunk" site) expr $ \ref ->
        matchGuard
            scope
            site
            expr
            (ref, pat)
            (\s' -> emitGuardStatements s' body gs)
            next
    where
        site = getLocA s
emitGuardStatements scope body ((L _ (LetStmt _ locals), _) : gs) next =
    withLocals scope locals (\scope' -> emitGuardStatements scope' body gs next)
emitGuardStatements _ _ _ _ = Left "unsupported guard statement"

withLocals ::
    Env ->
    HsLocalBinds GhcRn ->
    (Env -> Either String O.Expr) ->
    Either String O.Expr
withLocals env locals finish = case locals of
    EmptyLocalBinds _ -> finish env
    HsValBinds _ binds -> do
        signatures <- localSignatures env binds
        withTypedValBinds signatures env binds finish
    _ -> Left "local binding form not implemented yet"

withTypedValBinds ::
    Map.Map Name O.Ty ->
    Env ->
    HsValBinds GhcRn ->
    (Env -> Either String O.Expr) ->
    Either String O.Expr
withTypedValBinds sigs env binds finish = case binds of
    XValBindsLR (NValBinds groups _) -> groupsGo env groups
    _ -> Left "unrenamed local bindings"
    where
        groupsGo scope [] = finish scope
        groupsGo scope ((recursive, bs) : rest) = do
            let bindings = bagToList bs
                functions = localFunctions scope bindings
            mapM_ checkLocalBinding bindings
            case recursive of
                Recursive -> do
                    checkRecursiveGroup functions bindings
                    let scope' = extendEnv functions scope
                    declarations <- concat <$> mapM (typedBind scope') bindings
                    continuation <- groupsGo scope' rest
                    pure (O.letE declarations continuation)
                NonRecursive ->
                    emitLocalBindings sigs scope bindings (`groupsGo` rest)
        typedBind scope b@(L _ (FunBind _ name _)) =
            typedDeclarations sigs scope (unLoc name) <$> emitBind scope b
        typedBind _ b = bindingError b

emitLocalBindings ::
    Map.Map Name O.Ty ->
    Env ->
    [LHsBind GhcRn] ->
    (Env -> Either String O.Expr) ->
    Either String O.Expr
emitLocalBindings _ scope [] done = done scope
emitLocalBindings sigs scope (b@(L _ (FunBind _ name matches)) : rest) done =
    case unLoc (mg_alts matches) of
        [L _ match]
            | null (m_pats match) ->
                emitLocalValue
                    sigs
                    scope
                    b
                    name
                    match
                    (\scope' -> emitLocalBindings sigs scope' rest done)
        _ -> do
            let target = localName scope (unLoc name)
                function = Function target (arity matches)
                scope' =
                    insertEnv
                        (unLoc name)
                        function
                        scope
            declaration <-
                typedDeclarations sigs scope' (unLoc name) <$> emitBind scope' b
            continuation <- emitLocalBindings sigs scope' rest done
            pure (O.letE declaration continuation)
emitLocalBindings _ _ (binding : _) _ = bindingError binding

emitLocalValue ::
    Map.Map Name O.Ty ->
    Env ->
    LHsBind GhcRn ->
    LocatedN Name ->
    Match GhcRn (LHsExpr GhcRn) ->
    (Env -> Either String O.Expr) ->
    Either String O.Expr
emitLocalValue signatures scope binding name match done = do
    checkLocalAliases scope match
    action <- emitMatchBody scope match $ \_ build ->
        build (failureExpr "source guard failure")
    let source = unLoc name
        n = localName scope source
        bindingType = Map.lookup source (inferredBindings scope)
        allocation = lazyThunk action
        annotated = case Map.lookup source signatures of
            Just signature -> O.ann allocation (O.tc "M.MemoristM" [signature])
            Nothing -> allocation
    continuation <- withLocalThunk scope binding source bindingType (O.v n) done
    pure (O.doE [O.bind n annotated] continuation)

emitExpr :: Env -> LHsExpr GhcRn -> Either String O.Expr
emitExpr env located
    | Just act <- returningCondition emitThunk emitExpr env located = act
    | Just act <- emitCallOrConstruction env emitExpr located = act
emitExpr env located = case unLoc located of
    HsOverLit _ literal -> emitLiteral env located literal
    HsLit _ (HsChar _ c) -> Right (O.ret (O.char c))
    HsVar _ name
        | Just (_, value) <- knownValue env located -> Right (O.ret value)
        | otherwise -> emitVariable env located (unLoc name)
    HsPar _ expr -> emitExpr env expr
    ExprWithTySig _ expr signature ->
        annotateAction env located signature <$> emitExpr env expr
    HsIf _ condition yes no ->
        underCondition emitThunk emitExpr env condition $ \_ choose ->
            choose (`emitExpr` yes) (`emitExpr` no)
    HsLet _ locals body -> withLocals env locals (`emitExpr` body)
    HsRecSel _ field -> case resolve env (fieldName field) of
        Just (Function fn _) -> Right (O.ret (O.v fn))
        _ -> unsupportedExpression located
    HsCase _ scrutinee matches ->
        let name = actionName env "caseThunk" (getLocA located)
            compile = matchesWith emitMatchBody env (Just scrutinee)
         in withMatchThunk env name scrutinee $ \ref -> compile [ref] matches
    HsApp {} -> emitApplication env located
    OpApp _ lhs operator rhs -> emitOperator env located operator [lhs, rhs]
    _ -> unsupportedExpression located

emitApplication :: Env -> LHsExpr GhcRn -> Either String O.Expr
emitApplication env located = case unLoc fun of
    HsVar _ name -> emitNamedFailure "call" env located (unLoc name) args
    _ -> unsupportedExpression located
    where
        (fun, args) = spine located

emitOperator ::
    Env ->
    LHsExpr GhcRn ->
    LHsExpr GhcRn ->
    [LHsExpr GhcRn] ->
    Either String O.Expr
emitOperator env located operator args = case unLoc operator of
    HsVar _ name -> emitNamedFailure "operator" env located (unLoc name) args
    _ -> unsupportedExpression located

emitNamedFailure ::
    String ->
    Env ->
    LHsExpr GhcRn ->
    Name ->
    [LHsExpr GhcRn] ->
    Either String O.Expr
emitNamedFailure kind env located name arguments = case resolve env name of
    Just (LiteralFailure message) -> Right (O.ret (failureExpr message))
    _
        | builtinValue name == Just ErrorValue -> do
            message <- literalErrorMessage (getLocA located) arguments
            pure (O.ret (failureExpr message))
    _ -> unsupportedCall kind located name

emitThunk :: Env -> String -> LHsExpr GhcRn -> Either String ([O.Stmt], O.Expr)
emitThunk env = prepareThunk env emitExpr

withMatchThunk ::
    Env ->
    String ->
    LHsExpr GhcRn ->
    (O.Expr -> Either String O.Expr) ->
    Either String O.Expr
withMatchThunk env name located finish = do
    (statements, reference) <- emitThunk env name located
    if signed located
        then do
            body <- finish (O.v name)
            let occupied = occupiedNames env <> usedNames body
                action = freshPrimed occupied (name ++ "Action")
                binding = O.val action [] (O.doE statements (O.ret reference))
            pure (O.letE [binding] (O.doE [O.bind name (O.v action)] body))
        else O.doE statements <$> finish reference
    where
        signed expression = case unLoc expression of
            HsPar _ nested -> signed nested
            ExprWithTySig {} -> True
            _ -> False
