module Cost.Translate.Frontend.Expression.Thunks
    ( emitVariable
    , emitLiteral
    , annotateAction
    , reuseThunk
    , scopedAnnotation
    , suspendArgument
    , lazyArguments
    , lazyThunk
    , failureExpr
    , tick
    , unsupportedExpression
    , unsupportedCall
    , negatedAction
    , conditionalAction
    , emitSaturated
    , emitSaturatedIn
    ) where

import Control.Monad (guard)
import Control.Monad.Trans.Class (MonadTrans (lift))
import Control.Monad.Trans.Identity (IdentityT (..))
import Cost.Translate.Builtins (ValueBuiltin (..), builtinValue)
import Cost.Translate.Frontend.Allocation (freshPrimed)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Gates (locatedAt)
import Cost.Translate.Frontend.Match.Fallback (freeTerms)
import Cost.Translate.Frontend.NamePlan (plannedOperands)
import Cost.Translate.Frontend.Resolve
import Cost.Translate.Frontend.Signatures (monadicType)
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Output qualified as O
import Cost.Translate.Primitive (Destination, primitiveBody, saturatedPrimitive)
import Cost.Translate.Typed
    ( hasFreeVariables
    , hasFreshAnnotationVariables
    , sourceKey
    )
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import GHC
import GHC.Types.Name (getOccString, nameModule_maybe)
import GHC.Types.Name.Occurrence (isTvOcc, occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

emitLiteral :: Env -> LHsExpr GhcRn -> HsOverLit GhcRn -> O.Expr
emitLiteral env located literal =
    O.ret
        ( maybe
            value
            (O.ann value . O.t)
            (Map.lookup location (inferredLiterals env))
        )
    where
        value = O.overLit (ol_val literal)
        location = sourceKey (getLocA located)

emitVariable :: Env -> LHsExpr GhcRn -> Name -> Either String O.Expr
emitVariable env located name =
    annotate <$> case resolveAt env located name of
        Just (Thunk thunk) -> Right (O.call "M.force" [thunk])
        Just (Function fn 0) -> Right (O.v fn)
        Just (Function fn _) -> Right (O.ret (O.v fn))
        Just (Adapter fn _) -> Right (O.ret fn)
        Just (Constructor con 0 _) -> Right (O.ret (O.v con))
        Just Constructor {} -> unsupportedExpression located
        Just SpecializedThunks {} -> unsupportedExpression located
        Nothing
            | builtinValue name == Just UnitValue ->
                Right (O.ret (O.tuple []))
        Nothing
            | Just value <- booleanConstant name ->
                Right (O.ret (O.v (show value)))
        Nothing
            | builtinValue name == Just NilValue ->
                Right (O.ret (O.v "L.NilT"))
        Nothing
            | builtinValue name == Just UndefinedValue ->
                Right (O.ret (failureExpr "source undefined"))
        Nothing ->
            locatedAt (getLocA located) $
                Left
                    ( "unsupported resolved name "
                        ++ showSDocUnsafe (ppr name)
                        ++ " in "
                        ++ nameScope name
                    )
    where
        annotate = annotateExpression env "M.MemoristM" False located

annotateExpression :: Env -> String -> Bool -> LHsExpr GhcRn -> O.Expr -> O.Expr
annotateExpression env wrapper allowFree located code =
    case expressionEvidence env located of
        Just (ty, rendered)
            | allowFree || not (hasFreeVariables ty) ->
                O.ann code (O.tc wrapper [rendered])
        _ -> code

annotateAction ::
    Env -> LHsExpr GhcRn -> LHsSigWcType GhcRn -> O.Expr -> O.Expr
annotateAction env expr signature =
    annotateExpression
        env
        "M.MemoristM"
        (not (hasFreshAnnotationVariables signature))
        expr

reuseThunk :: Env -> LHsExpr GhcRn -> Maybe O.Expr
reuseThunk env expression = case unLoc expression of
    HsVar _ name
        | Just (Thunk thunk) <- resolveAt env expression (unLoc name) ->
            Just (annotateExpression env "M.Th" False expression thunk)
    HsPar _ nested -> reuseThunk env nested
    ExprWithTySig _ nested signature ->
        annotateExpression
            env
            "M.Th"
            (not (hasFreshAnnotationVariables signature))
            expression
            <$> reuseThunk env nested
    _ -> Nothing

scopedAnnotation :: Env -> LHsExpr GhcRn -> Bool
scopedAnnotation env expression = case unLoc expression of
    HsPar _ nested -> scopedAnnotation env nested
    ExprWithTySig _ nested signature ->
        ( not (hasFreshAnnotationVariables signature)
            && scopedEvidence expression
        )
            || scopedAnnotation env nested
    _ -> False
    where
        scopedEvidence expr = case expressionEvidence env expr of
            Just (ty, rendered)
                | hasFreeVariables ty ->
                    any (isTvOcc . rdrNameOcc) (collect rendered :: [RdrName])
            _ -> False

suspendArgument :: String -> O.Expr -> ([O.Stmt], O.Expr)
suspendArgument name action =
    ([O.bind name (lazyThunk action)], O.v name)

lazyThunk :: O.Expr -> O.Expr
lazyThunk action = O.call "M.lazy" [action]

lazyArguments :: [([O.Stmt], O.Expr)] -> ([O.Expr] -> O.Expr) -> O.Expr
lazyArguments arguments finish =
    O.doE (concatMap fst arguments) (finish (map snd arguments))

failureExpr :: String -> O.Expr
failureExpr message = O.call "Prelude.error" [O.string message]

tick :: O.Expr
tick = O.ann (O.v "M.tick") (monadicType (O.t "()"))

unsupportedExpression :: LHsExpr GhcRn -> Either String a
unsupportedExpression located =
    locatedAt (getLocA located) $
        Left
            ("unsupported expression " ++ showSDocUnsafe (ppr located))

unsupportedCall :: String -> LHsExpr GhcRn -> Name -> Either String a
unsupportedCall kind located name =
    locatedAt (getLocA located) $
        Left
            ( "unsupported "
                ++ kind
                ++ " "
                ++ getOccString name
                ++ " from "
                ++ nameScope name
            )

nameScope :: Name -> String
nameScope name =
    maybe
        "local scope"
        (moduleNameString . moduleName)
        (nameModule_maybe name)

negatedAction :: O.Expr -> O.Expr
negatedAction action =
    O.doE
        [O.bind "operand" action]
        (O.ret (O.call "Prelude.negate" [O.v "operand"]))

conditionalAction :: O.Expr -> O.Expr -> O.Expr -> O.Expr
conditionalAction condition yes no =
    O.doE
        [O.bind name condition]
        (O.ifE (O.v name) yes no)
    where
        name = freshPrimed occupied "condition"
        free = Set.toList (freeTerms (yes, no))
        occupied =
            Set.fromList [occNameString occ | Unqual occ <- free]

emitSaturated ::
    Env ->
    (String -> LHsExpr GhcRn -> Either String ([O.Stmt], O.Expr)) ->
    LHsExpr GhcRn ->
    Destination ->
    Maybe (Either String O.Expr)
emitSaturated env prepare located destination =
    runIdentityT
        <$> emitSaturatedIn
            env
            (\slot expr -> IdentityT (prepare slot expr))
            located
            destination

emitSaturatedIn ::
    (MonadTrans t, Monad (t (Either String))) =>
    Env ->
    (String -> LHsExpr GhcRn -> t (Either String) ([O.Stmt], O.Expr)) ->
    LHsExpr GhcRn ->
    Destination ->
    Maybe (t (Either String) O.Expr)
emitSaturatedIn env prepare located destination = do
    (operator, operation, left, right) <- saturatedPrimitive located
    guard (isNothing (lookupEnv operator env))
    let site = argumentKey located
        values = Map.lookup site (plannedOperands (namePlan env))
    pure $ case (argumentNames env site 2, values) of
        ([x, y], Just (leftName, rightName)) -> do
            (beforeLeft, lhs) <- prepare x left
            (beforeRight, rhs) <- prepare y right
            pure
                ( O.doE (beforeLeft ++ beforeRight) $
                    primitiveBody
                        operation
                        destination
                        (leftName, lhs)
                        (rightName, rhs)
                )
        _ -> lift (Left "primitive argument layout mismatch")

expressionEvidence :: Env -> LHsExpr GhcRn -> Maybe (Type, O.Ty)
expressionEvidence env expression = Map.lookup location evidence
    where
        location = sourceKey (getLocA expression)
        evidence = inferredExpressions env
