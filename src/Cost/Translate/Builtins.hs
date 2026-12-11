module Cost.Translate.Builtins
    ( TypeBuiltin (..)
    , ClassBuiltin (..)
    , ValueBuiltin (..)
    , Primitive (..)
    , builtinType
    , builtinClass
    , builtinValue
    , promotedBuiltin
    , scalarBuiltins
    , containerBuiltins
    , scalarClasses
    , scopedGivenClasses
    , scalarWitnessClasses
    , visibleArguments
    ) where

import Data.List (find)
import GHC (DataCon, Module, Name, TyCon)
import GHC.Builtin.Names
import GHC.Builtin.Types
import GHC.Core.TyCon (isVisibleTyConBinder, tyConBinders)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name (getName, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (mkVarOcc)

data TypeBuiltin = TypeBuiltin
    { builtinIdentity :: TyCon
    , builtinSource :: String
    , builtinRepresentation :: Maybe (String, String)
    , builtinScalar :: Bool
    , builtinNumeric :: Bool
    , builtinKind :: Maybe String
    , builtinArity :: Int
    , builtinChar :: Bool
    }

data ClassBuiltin = ClassBuiltin
    { builtinConstraint :: String
    , builtinComparison :: Bool
    , builtinFoldable :: Bool
    }

data Primitive = StrictOperator String | Conjunction | Disjunction
    deriving (Eq)

data ValueBuiltin
    = LibraryFunction String Int
    | LibraryConstructor String Int
    | BooleanValue Bool
    | NilValue
    | ConsValue
    | UnitValue
    | Composition
    | Negation
    | ErrorValue
    | UndefinedValue
    | BinaryPrimitive Primitive
    deriving (Eq)

builtinType :: TyCon -> Maybe TypeBuiltin
builtinType tc = find ((== tc) . builtinIdentity) typeBuiltins

scalarBuiltins :: [TypeBuiltin]
scalarBuiltins = filter builtinScalar typeBuiltins

containerBuiltins :: [TypeBuiltin]
containerBuiltins = filter ((> 0) . builtinArity) typeBuiltins

typeBuiltins :: [TypeBuiltin]
typeBuiltins =
    [ scalarRow intTyCon "Int" True False
    , scalarRow integerTyCon "Integer" True False
    , scalarRow boolTyCon "Bool" False True
    , scalarRow floatTyCon "Float" True False
    , scalarRow doubleTyCon "Double" True False
    , scalarRow charTyCon "Char" False True
    , scalarRow unitTyCon "()" False False
    , containerRow listTyCon "[]" "L.List" 1
    , containerRow maybeTyCon "Maybe" "M.Maybe" 1
    , containerRow (tupleTyCon Boxed 2) "(,)" "M.Pair" 2
    ]
        ++ [ TypeBuiltin tc name Nothing False False (Just name) 0 False
           | (tc, name) <-
                [ (naturalTyCon, "TypeLits.Nat")
                , (typeSymbolKindCon, "TypeLits.Symbol")
                , (orderingTyCon, "Ordering")
                ]
           ]

scalarRow :: TyCon -> String -> Bool -> Bool -> TypeBuiltin
scalarRow tc name numeric kind =
    TypeBuiltin
        tc
        name
        (Just (name, name))
        True
        numeric
        (if kind then Just name else Nothing)
        0
        (tc == charTyCon)

containerRow :: TyCon -> String -> String -> Int -> TypeBuiltin
containerRow tc source target arity =
    TypeBuiltin
        tc
        source
        (Just (target ++ "T", target ++ "D"))
        False
        False
        (Just source)
        arity
        False

builtinClass :: Name -> Maybe ClassBuiltin
builtinClass name = lookup name classBuiltins

classBuiltins :: [(Name, ClassBuiltin)]
classBuiltins =
    [ (name, ClassBuiltin target comparison (name == foldableClassName))
    | (name, target, comparison) <-
        [ (numClassName, "Num", False)
        , (eqClassName, "Eq", True)
        , (ordClassName, "Ord", True)
        , (fractionalClassName, "Fractional", False)
        , (floatingClassName, "Floating", False)
        , (integralClassName, "Integral", False)
        , (realClassName, "Real", False)
        , (realFracClassName, "RealFrac", False)
        , (realFloatClassName, "RealFloat", False)
        , (enumClassName, "Enum", False)
        , (boundedClassName, "Bounded", False)
        , (foldableClassName, "FoldableT", False)
        ]
    ]

scalarClasses :: [Name]
scalarClasses =
    [name | (name, entry) <- classBuiltins, not (builtinFoldable entry)]

scopedGivenClasses :: [Name]
scopedGivenClasses =
    [ name
    | (name, entry) <- classBuiltins
    , not (builtinFoldable entry || builtinComparison entry)
    ]

scalarWitnessClasses :: [Name]
scalarWitnessClasses =
    [name | (name, entry) <- classBuiltins, builtinComparison entry]

builtinValue :: Name -> Maybe ValueBuiltin
builtinValue name = case lookup name named of
    Just value -> Just value
    Nothing -> do
        (_, _, value) <- find (matches name) valueDefinitions
        pure value
    where
        named =
            [(negateName, Negation), (otherwiseIdName, BooleanValue True)]
                ++ [(getName c, v) | (c, _, Just v) <- constructorBuiltins]
        matches n (owner, occurrence, _) =
            nameModule_maybe n == Just owner
                && nameOccName n == mkVarOcc occurrence

valueDefinitions :: [(Module, String, ValueBuiltin)]
valueDefinitions =
    [ (gHC_INTERNAL_LIST, "head", LibraryFunction "ML.headM" 1)
    , (gHC_INTERNAL_LIST, "tail", LibraryFunction "ML.tailM" 1)
    , (gHC_INTERNAL_LIST, "filter", LibraryFunction "ML.filterM" 2)
    , (gHC_INTERNAL_LIST, "zipWith", LibraryFunction "ML.zipWithM" 3)
    , (gHC_INTERNAL_BASE, "map", LibraryFunction "ML.mapMM" 2)
    , (gHC_INTERNAL_BASE, ".", Composition)
    , (gHC_INTERNAL_ERR, "error", ErrorValue)
    , (gHC_INTERNAL_ERR, "undefined", UndefinedValue)
    ]
        ++ [ (gHC_INTERNAL_DATA_FOLDABLE, source, LibraryFunction target arity)
           | (source, target, arity) <-
                [ ("foldr", "foldrT", 3)
                , ("foldl", "foldlT", 3)
                , ("concatMap", "concatMapT", 2)
                ]
           ]
        ++ primitiveDefinitions

primitiveDefinitions :: [(Module, String, ValueBuiltin)]
primitiveDefinitions =
    [ (owner, name, BinaryPrimitive (StrictOperator target))
    | (owner, operations) <-
        [ (gHC_INTERNAL_NUM, [(s, s) | s <- ["+", "-", "*"]])
        , (gHC_CLASSES, [(s, s) | s <- ["==", "/=", "<", ">", "<=", ">="]])
        ,
            ( gHC_INTERNAL_REAL
            , ("/", "/") : [(s, "Prelude." ++ s) | s <- integral]
            )
        ]
    , (name, target) <- operations
    ]
        ++ [ (gHC_CLASSES, "&&", BinaryPrimitive Conjunction)
           , (gHC_CLASSES, "||", BinaryPrimitive Disjunction)
           ]
    where
        integral = ["div", "mod", "quot", "rem"]

promotedBuiltin :: DataCon -> Maybe String
promotedBuiltin con =
    lookup con [(c, name) | (c, name, _) <- constructorBuiltins]

constructorBuiltins :: [(DataCon, String, Maybe ValueBuiltin)]
constructorBuiltins =
    [ (nilDataCon, "[]", Just NilValue)
    , (consDataCon, ":", Just ConsValue)
    , (unitDataCon, "()", Just UnitValue)
    , (tupleDataCon Boxed 2, "(,)", Nothing)
    , (trueDataCon, "Prelude.True", Just (BooleanValue True))
    , (falseDataCon, "Prelude.False", Just (BooleanValue False))
    , (justDataCon, "Prelude.Just", Just (LibraryConstructor "M.JustT" 1))
    ,
        ( nothingDataCon
        , "Prelude.Nothing"
        , Just (LibraryConstructor "M.NothingT" 0)
        )
    , (ordLTDataCon, "Prelude.LT", Nothing)
    , (ordEQDataCon, "Prelude.EQ", Nothing)
    , (ordGTDataCon, "Prelude.GT", Nothing)
    ]

visibleArguments :: TyCon -> [a] -> [a]
visibleArguments tc args =
    [a | (binder, a) <- zip binders args, isVisibleTyConBinder binder]
        ++ drop (length binders) args
    where
        binders = tyConBinders tc
