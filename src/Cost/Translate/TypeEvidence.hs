module Cost.Translate.TypeEvidence
    ( SourceKey
    , sourceKey
    , expressionCores
    , hasFreeVariables
    , hasFreshAnnotationVariables
    ) where

import Data.List (isSuffixOf, maximumBy)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import GHC
import GHC.Core (CoreExpr)
import GHC.Core.ConLike (conLikeName)
import GHC.Core.TyCo.FVs (tyCoVarsOfType)
import GHC.Data.Strict qualified as Strict
import GHC.HsToCore.Expr (dsLExpr)
import GHC.HsToCore.Monad (initDs)
import GHC.Tc.Types.Evidence (HsWrapper (..))
import GHC.Types.SrcLoc (BufSpan)
import GHC.Types.Var.Set (isEmptyVarSet)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

type SourceKey = Either String (RealSrcSpan, Strict.Maybe BufSpan)

sourceKey :: SrcSpan -> SourceKey
sourceKey (RealSrcSpan virtual buffer) = Right (virtual, buffer)
sourceKey span' = Left (showSDocUnsafe (ppr span'))

expressionCores ::
    HscEnv ->
    TypecheckedModule ->
    [LHsExpr GhcRn] ->
    [LHsExpr GhcTc] ->
    IO (Map.Map SourceKey CoreExpr)
expressionCores session checked source typed = do
    let locations =
            Map.fromListWith
                (+)
                [(location e, 1 :: Int) | e <- source, interesting (unLoc e)]
        original =
            Map.fromListWith
                (\_ outer -> outer)
                [ (location e, e)
                | e <- typed
                , Map.lookup (location e) locations == Just 1
                ]
        names =
            Map.fromListWith
                (++)
                [ (location e, [(unLoc name, getLocA e)])
                | e@(L _ (HsVar _ name)) <- source
                ]
        occurrences = Map.fromListWith (+) [(location e, 1 :: Int) | e <- typed]
        references =
            Map.fromListWith
                (++)
                [ (sourceKey (last path), [(name, path, e)])
                | e <- typed
                , Just (name, path) <- [reference e]
                ]
        selected = Map.mapMaybeWithKey choose original
        choose = recover names occurrences references
    (_, result) <-
        initDs session (fst (tm_internals_ checked)) $
            traverse dsLExpr selected
    maybe (fail "GHC type-evidence desugaring failed") pure result
    where
        location = sourceKey . getLocA
        interesting HsVar {} = True
        interesting HsOverLit {} = True
        interesting ExprWithTySig {} = True
        interesting _ = False

recover ::
    Map.Map SourceKey [(Name, SrcSpan)] ->
    Map.Map SourceKey Int ->
    Map.Map SourceKey [(Name, [SrcSpan], LHsExpr GhcTc)] ->
    SourceKey ->
    LHsExpr GhcTc ->
    Maybe (LHsExpr GhcTc)
recover names counts refs site original = case Map.lookup site names of
    Just [(name, sourceSpan)] -> do
        candidates <- Map.lookup site refs
        let pathLength (_, path, _) = length path
            (_, outerPath, outer) = maximumBy (comparing pathLength) candidates
            sameReference (checkedName, path, _) =
                checkedName == name && path `isSuffixOf` outerPath
            uniqueSpan span' =
                Map.lookup (sourceKey span') counts == Just 1
        if last outerPath == sourceSpan
            && all sameReference candidates
            && length candidates == length outerPath
            && all uniqueSpan outerPath
            then Just outer
            else Nothing
    Nothing
        | Map.lookup site counts == Just 1 -> Just original
    _ -> Nothing
reference :: LHsExpr GhcTc -> Maybe (Name, [SrcSpan])
reference expression = case getLocA expression of
    RealSrcSpan {} -> do
        (name, path) <- nested (unLoc expression)
        pure (name, getLocA expression : path)
    _ -> Nothing
nested :: HsExpr GhcTc -> Maybe (Name, [SrcSpan])
nested (HsVar _ name) = Just (getName (unLoc name), [])
nested (XExpr (ConLikeTc constructor _ _)) = Just (conLikeName constructor, [])
nested (HsPar _ expression) = reference expression
nested (XExpr (WrapExpr (HsWrap wrapper expression)))
    | applications wrapper = nested expression
nested _ = Nothing
applications :: HsWrapper -> Bool
applications (WpCompose left right) = applications left && applications right
applications WpTyApp {} = True
applications WpEvApp {} = True
applications WpHole = True
applications _ = False

hasFreeVariables :: Type -> Bool
hasFreeVariables = not . isEmptyVarSet . tyCoVarsOfType

hasFreshAnnotationVariables :: LHsSigWcType GhcRn -> Bool
hasFreshAnnotationVariables annotation =
    not (null (hsOuterTyVarNames (sig_bndrs (unLoc (hswc_body annotation)))))
