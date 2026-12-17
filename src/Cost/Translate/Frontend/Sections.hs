module Cost.Translate.Frontend.Sections
    ( moduleSections
    , moduleImports
    , moduleExtensions
    ) where

import Cost.Translate.Datatypes.BuiltinDemand (builtinDemandSupport)
import Cost.Translate.Datatypes.CharSupport (charSupport)
import Cost.Translate.Datatypes.DemandSupport (generationSupport)
import Cost.Translate.Foldable (foldableSupport)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Syntax (collect)
import Cost.Translate.Output qualified as O
import Cost.Translate.Pretty
    ( Section (..)
    , basicExtensions
    , polymorphicExtensions
    , requiredExtensions
    )
import Cost.Translate.ScalarTypes (scalarSupport)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.Core.Type (splitForAllTyVars)
import GHC.LanguageExtensions.Type qualified as Extension
import GHC.Types.Name.Occurrence (OccName, occNameString)

moduleSections ::
    String -> Env -> Bool -> [O.Decl] -> [O.Decl] -> [O.Decl] -> [Section]
moduleSections source env char kindSupport datatypes declarations =
    filter
        (not . null . sectionDeclarations)
        [ Section
            True
            "scalar support"
            (concat [scalarSupport | needed scalarSupport])
        , Section
            True
            "foldable support"
            (concat [foldableSupport | needed foldableSupport])
        , Section True "datatype conversion and demand support" datatypeSupport
        , Section
            False
            ("source datatypes and conversions from " ++ source)
            (kindSupport ++ datatypes)
        , Section False ("translated bindings from " ++ source) declarations
        ]
    where
        references =
            Set.fromList
                [ occ
                | Unqual occ <-
                    collect (kindSupport ++ datatypes ++ declarations)
                ]
        needed = not . Set.disjoint references . O.declaredNames
        demand =
            not (null (sourceDatatypes env)) || needed (generationSupport char)
        datatypeSupport =
            concat [charSupport | char]
                ++ concat
                    [generationSupport char ++ builtinDemandSupport | demand]

moduleExtensions :: Bool -> Env -> [Extension.Extension]
moduleExtensions magicHash env =
    [Extension.MagicHash | magicHash]
        ++ enabled
    where
        types = Map.elems (inferredBindings env)
        enabled
            | not (null (sourceDatatypes env)) = requiredExtensions False
            | not (all (null . fst . splitForAllTyVars) types) =
                polymorphicExtensions
            | otherwise = basicExtensions

moduleImports ::
    String ->
    Set.Set OccName ->
    [Section] ->
    [LImportDecl GhcPs]
moduleImports source hidden sections =
    preludeImports
        ++ [O.importD "Data.Kind" Nothing | "Type" `Set.member` unqualified]
        ++ [O.importD "Data.Proxy" Nothing | "Proxy" `Set.member` unqualified]
        ++ concat
            [ qualifiedImport "Memorist.Memorist" "M"
            , qualifiedImport "GHC.TypeLits" "TypeLits"
            , qualifiedImport source "Source"
            , qualifiedImport "Test.QuickCheck" "QC"
            , qualifiedImport "Memorist.Example.List" "ML"
            , qualifiedImport "Memorist.Data.List" "L"
            ]
    where
        prelude = "Prelude"
        preludeImports =
            [O.hideImport prelude (Set.toList hidden) | not (Set.null hidden)]
                ++ [O.importD prelude (Just prelude) | any usesHidden names]
        usesHidden (Qual q occ) =
            moduleNameString q == prelude && occ `Set.member` hidden
        usesHidden _ = False
        names = collect (concatMap sectionDeclarations sections) :: [RdrName]
        usedQualifiers = Set.fromList [moduleNameString q | Qual q _ <- names]
        unqualified = Set.fromList [occNameString o | Unqual o <- names]
        qualifiedImport name alias =
            [O.importD name (Just alias) | alias `Set.member` usedQualifiers]
