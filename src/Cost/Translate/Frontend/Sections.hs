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
import Cost.Translate.Frontend.Match.Fallback (freeTerms)
import Cost.Translate.Frontend.Syntax (collect)
import Cost.Translate.Output qualified as O
import Cost.Translate.Pretty
    ( Section (..)
    , basicExtensions
    , polymorphicExtensions
    , requiredExtensions
    )
import Cost.Translate.Validation (scalarSupport)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.Core.Type (splitForAllTyVars)
import GHC.LanguageExtensions.Type qualified as Extension
import GHC.Types.Name.Occurrence (OccName, isVarOcc, occNameString)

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
    Set.Set OccName ->
    [Section] ->
    [LImportDecl GhcPs]
moduleImports source exports reserved sections =
    [preludeImport exports reserved declarations]
        ++ [O.importD "Data.Kind" Nothing | "Type" `Set.member` unqualified]
        ++ [O.importD "Data.Proxy" Nothing | "Proxy" `Set.member` unqualified]
        ++ concat
            [ qualifiedImport "Memorist.Memorist" "M"
            , qualifiedImport prelude prelude
            , qualifiedImport "GHC.TypeLits" "TypeLits"
            , qualifiedImport source "Source"
            , qualifiedImport "Test.QuickCheck" "QC"
            , qualifiedImport "Memorist.Example.List" "ML"
            , qualifiedImport "Memorist.Data.List" "L"
            ]
    where
        prelude = "Prelude"
        declarations = concatMap sectionDeclarations sections
        names = collect declarations :: [RdrName]
        usedQualifiers = Set.fromList [moduleNameString q | Qual q _ <- names]
        unqualified = Set.fromList [occNameString o | Unqual o <- names]
        qualifiedImport name alias =
            [O.importD name (Just alias) | alias `Set.member` usedQualifiers]

preludeImport ::
    Set.Set OccName -> Set.Set OccName -> [O.Decl] -> LImportDecl GhcPs
preludeImport exports hidden declarations =
    fmap restrict base
    where
        prelude = "Prelude"
        base =
            if Set.null hidden
                then O.importD prelude Nothing
                else O.hideImport prelude (Set.toList hidden)
        references =
            freeTerms declarations
                `Set.union` Set.fromList
                    [ Unqual occ
                    | Unqual occ <- collect declarations
                    , not (isVarOcc occ)
                    ]
        used = Set.fromList [occ | Unqual occ <- Set.toList references]
        needed = (exports `Set.intersection` used) Set.\\ hidden
        restrict :: ImportDecl GhcPs -> ImportDecl GhcPs
        restrict declaration =
            declaration
                { ideclAs = Just (noLocA (mkModuleName "UnqualifiedPrelude"))
                , ideclImportList =
                    if Set.null needed
                        then Just (Exactly, noLocA [])
                        else ideclImportList declaration
                }
