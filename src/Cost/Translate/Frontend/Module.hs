module Cost.Translate.Frontend.Module (emitModule) where

import Cost.Translate.Datatypes.Assembly (emitDatatypeSections)
import Cost.Translate.Frontend.Emit (emitBind)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Evidence (ExpressionEvidence)
import Cost.Translate.Frontend.Gates (checkRecursiveValues)
import Cost.Translate.Frontend.Logs (moduleLogs)
import Cost.Translate.Frontend.ModulePlan
import Cost.Translate.Frontend.Sections
import Cost.Translate.Frontend.Syntax (arity)
import Cost.Translate.Names (generatedName)
import Cost.Translate.Output qualified as O
import Cost.Translate.Pretty (Section (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.LanguageExtensions.Type qualified as Extension
import GHC.Types.Name.Occurrence (OccName, isDataOcc, isTcOcc)

emitModule ::
    Bool ->
    Set.Set OccName ->
    String ->
    String ->
    Bool ->
    [TyCon] ->
    Map.Map Name Type ->
    ExpressionEvidence ->
    HsGroup GhcRn ->
    (Either String (HsModule GhcPs, [Section], [Extension.Extension]), String)
emitModule char exports target src hash dts types evidence group =
    case moduleEnvironment dts types evidence group of
        Left diagnostic -> (Left diagnostic, "")
        Right constructorEnv ->
            ( moduleResult (withFunctions constructorEnv)
            , moduleLogs constructorEnv group
            )
    where
        binds = concatMap snd (topLevelGroups group)
        withFunctions =
            extendEnv
                [ (unLoc n, Function (generatedName "M" (unLoc n)) (arity ms))
                | L _ (FunBind _ n ms) <- binds
                ]
        moduleResult ::
            Env ->
            Either String (HsModule GhcPs, [Section], [Extension.Extension])
        moduleResult env = do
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
                        ++ moduleExtensions hash env
                hidden =
                    Set.intersection exports $
                        O.declaredNames (concatMap sectionDeclarations sections)
                imports = moduleImports src exports hidden sections
            pure (O.moduleD target imports [], sections, extensions)
            where
                groups = topLevelGroups group
                datatypes = sourceDatatypes env
                reserved = reservedModuleNames datatypes group
                plan = namesFor env reserved
                emitBinding binding = do
                    (name, ty) <- bindingSignature env binding
                    code <- emitBind (env {namePlan = plan binding}) binding
                    pure [O.sig name ty, code]
