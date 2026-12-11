module Cost.Translate.Frontend.Module (emitModule) where

import Cost.Translate.Datatypes.Assembly (emitDatatypeSections)
import Cost.Translate.Frontend.Emit (emitBind, renderPayload)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Evidence (ExpressionEvidence (..))
import Cost.Translate.Frontend.Gates (checkRecursiveValues)
import Cost.Translate.Frontend.Logs (moduleLogs)
import Cost.Translate.Frontend.ModulePlan
import Cost.Translate.Frontend.Sections
import Cost.Translate.Frontend.Syntax (arity)
import Cost.Translate.Names (generatedName)
import Cost.Translate.Output qualified as O
import Cost.Translate.Pretty (Section (..))
import Cost.Translate.Sharing (Specialization)
import Cost.Translate.Sharing.Producer (emitProducer, planProducers)
import Cost.Translate.Specialize (specializeHelpers)
import Cost.Translate.Typed qualified as Typed
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.LanguageExtensions.Type qualified as Extension
import GHC.Types.Name.Occurrence (OccName, isDataOcc, isTcOcc)

emitModule ::
    Bool ->
    Set.Set OccName ->
    Set.Set Name ->
    String ->
    String ->
    Bool ->
    [TyCon] ->
    Map.Map Name Type ->
    Map.Map Typed.SourceKey String ->
    ExpressionEvidence ->
    Map.Map Name Typed.FunctionType ->
    HsGroup GhcRn ->
    (Either String (HsModule GhcPs, [Section], [Extension.Extension]), String)
emitModule char exports strict target src hash dts raw lits facts types group =
    ( moduleResult
        char
        exports
        target
        src
        hash
        (not (Map.null helperTypes))
        env
        specialized
        group
    , moduleLogs constructorEnv group
    )
    where
        hints = occurrenceTypes facts
        (helperTypes, adjustType) = specializeHelpers group types hints
        adjustedTypes = helperTypes `Map.union` Map.map adjustType raw
        adjustedHints = Map.map adjustType hints
        checkedScopes = Map.mapWithKey scope types
        scope name info
            | name `Map.member` helperTypes =
                empty {Typed.checkedGivens = Typed.checkedGivens givens}
            | otherwise = givens
            where
                empty = Typed.emptyAllocationScope
                givens = Typed.functionGivens adjustType info
        (constructorEnv, specialized) =
            moduleEnvironment
                strict
                dts
                lits
                adjustedTypes
                facts {occurrenceTypes = adjustedHints}
                checkedScopes
                group
        binds = concatMap snd (topLevelGroups group)
        env =
            extendEnv
                [ (unLoc n, Function (generatedName "M" (unLoc n)) (arity ms))
                | L _ (FunBind _ n ms) <- binds
                ]
                constructorEnv

moduleResult ::
    Bool ->
    Set.Set OccName ->
    String ->
    String ->
    Bool ->
    Bool ->
    Env ->
    Map.Map Name [Specialization] ->
    HsGroup GhcRn ->
    Either String (HsModule GhcPs, [Section], [Extension.Extension])
moduleResult char exports target src hash helpers initial specialized group = do
    mapM_ checkRecursiveValues groups
    (kindSupport, datatypeDeclarations) <-
        emitDatatypeSections datatypes
    declarations <-
        concat <$> mapM emitBinding (concatMap snd groups)
    let sections =
            moduleSections
                src
                env
                char
                kindSupport
                datatypeDeclarations
                declarations
        extensions =
            [Extension.PatternSynonyms | any isDataOcc hidden]
                ++ [Extension.ExplicitNamespaces | any isTcOcc hidden]
                ++ moduleExtensions
                    hash
                    (not (Map.null specialized))
                    helpers
                    env
                    declarations
        hidden =
            Set.intersection exports $
                O.declaredNames (concatMap sectionDeclarations sections)
        imports = moduleImports src exports hidden sections
    pure (O.moduleD target imports [], sections, extensions)
    where
        groups = topLevelGroups group
        (workers, calls) = planProducers initial groups
        env = initial {producerCalls = calls}
        datatypes = sourceDatatypes env
        reserved =
            reservedModuleNames datatypes group `Set.union` workerNames
        workerNames = Set.fromList (Map.elems calls)
        plan = namesFor env reserved specialized
        emitBinding binding = do
            (name, ty) <- bindingSignature env binding
            case unLoc binding of
                FunBind _ n _
                    | Just worker <- Map.lookup (unLoc n) workers ->
                        emitProducer renderPayload env name ty worker
                _ -> do
                    code <- emitBind (env {namePlan = plan binding}) binding
                    pure [O.sig name ty, code]
