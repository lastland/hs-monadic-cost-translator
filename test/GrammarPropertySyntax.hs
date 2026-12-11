module GrammarPropertySyntax
    ( Expr(..), Op(..), Placement(..), Shape(..), Constraint(..), Poly(..)
    , LocalValue(..), Policy(..), Spec(..), Names(..), names
    , genSpec, shrinkSpec, source, features, exprFeatures, renderExpr
    ) where

import Data.List (intercalate, nub)
import Test.QuickCheck

-- Variables are de Bruijn indices. Generation and shrinking preserve scope.
-- This is an Int expression grammar, not a bag of predefined source fixtures.
data Expr
    = Lit Int | Var Int | Bin Op Expr Expr | Call Int [Expr]
    | Let Expr Expr | If Bool Expr Expr Expr Expr
    | Case Int [Expr] [Expr]
    deriving (Eq, Show)

data Op = Add | Sub | Mul deriving (Eq, Show, Enum, Bounded)
data Placement = InLet | InWhere deriving (Eq, Show, Enum, Bounded)
data Shape = Shape { fields :: Int, constructors :: Int, variables :: Int }
    deriving (Eq, Show)
data Constraint = Numeric | FractionalC | Equality | Ordering
    deriving (Eq, Show, Enum, Bounded)
data Poly = Identity | First | Second deriving (Eq, Show, Enum, Bounded)
data LocalValue
    = NumericValue | FractionalValue | MaybeValue | ListValue
    | ClosedNumericValue | ClosedEqualityValue
    deriving (Eq, Show, Read, Enum, Bounded)

-- Option 4A: generalized zero-arity locals are diagnostic inputs, never accepted
-- grammar. Named functions and locals referring to outer type variables remain.
data Policy = CoreOnly | RejectValues [LocalValue] String
    deriving (Eq, Show)

data Spec = Spec
    { nameSalt :: String, alphaSalt :: String, shape :: Shape
    , placement :: Placement, constraint :: Constraint, poly :: Poly
    , scalarType :: String, constrainedArity :: Int, operator :: Op
    , guarded :: Bool, flippedGuard :: Bool, selectedConstructor :: Int
    , bottomField :: Int, useUndefined :: Bool, localValue :: Maybe LocalValue
    , bodies :: [Expr], entry :: Expr, sharedRhs :: Expr
    , constants :: (Int, Int), samples :: [Int]
    } deriving (Eq, Show)

data Names = Names
    { moduleName :: String, generatedModule :: String, typeName :: String
    , constructorNames :: [String], binding :: String -> String, typeVars :: (String, String)
    }

names :: Bool -> Spec -> Names
names alpha spec = Names ("Module" ++ salt) ("Cost" ++ salt) ("Tree" ++ salt)
    ["Node" ++ salt, "Other" ++ salt] (++ salt)
    ("a" ++ salt, "b" ++ salt)
  where salt = if alpha then alphaSalt spec else nameSalt spec

enum :: (Enum a, Bounded a) => Gen a
enum = elements [minBound .. maxBound]

genSpec :: Policy -> Int -> Gen Spec
genSpec policy depth = do
    salt <- name
    alpha <- name
    sh <- Shape <$> elements [2, 3] <*> elements [1, 2] <*> elements [1, 2]
    place <- enum
    cls <- enum
    ty <- elements $ case cls of
        Numeric -> ["Int", "Integer", "Double"]
        FractionalC -> ["Float", "Double"]
        Equality -> ["Int", "Bool"]
        Ordering -> ["Integer", "Bool"]
    arity <- chooseInt (1, 3)
    pol <- enum
    op <- enum
    guardSyntax <- arbitrary
    guardDirection <- arbitrary
    con <- chooseInt (0, constructors sh - 1)
    skipped <- chooseInt (0, fields sh - 1)
    bottom <- arbitrary
    valueForm <- case policy of
        CoreOnly -> pure Nothing
        RejectValues forms _ -> Just <$> elements forms
    functions <- sequence [genExpr sh depth arity' arity' | arity' <- [0..3]]
    -- All arities are reached. Each argument and helper body is independently
    -- generated, and expressions recursively nest calls, arithmetic and binders.
    args <- mapM (\arity' -> vectorOf arity' (genExpr sh depth 1 4)) [0..3]
    expression <- foldr1 (Bin op) <$> sequence
        [pure (Call arity' arguments) | (arity', arguments) <- zip [0..3] args]
    rhs <- Call 1 . (:[]) <$> genExpr sh depth 1 4
    nums <- (,) <$> chooseInt (-3, 3) <*> chooseInt (1, 4)
    inputs <- vectorOf 3 (chooseInt (-5, 5))
    pure (Spec salt alpha sh place cls pol ty arity op guardSyntax guardDirection
        con skipped bottom valueForm functions expression rhs nums (nub (0 : inputs)))
  where name = (:) <$> elements ['A'..'Z'] <*> vectorOf 6 (elements ['a'..'z'])

genExpr :: Shape -> Int -> Int -> Int -> Gen Expr
genExpr sh depth scope available
    | depth <= 0 = atom
    | otherwise = frequency $
        [(3, atom), (3, Bin <$> enum <*> sub <*> sub)
        ,(2, Let <$> sub <*> genExpr sh (depth - 1) (scope + 1) available)
        ,(2, If <$> arbitrary <*> sub <*> sub <*> sub <*> sub)
        ,(2, Case <$> chooseInt (0, constructors sh - 1)
            <*> vectorOf (fields sh) sub
            <*> vectorOf (constructors sh)
                (genExpr sh (depth - 1) (scope + fields sh) available))]
        ++ [(3, do arity <- chooseInt (0, available - 1)
                   Call arity <$> vectorOf arity sub) | available > 0]
  where
    atom = oneof $ (Lit <$> chooseInt (-4, 4)) :
        [Var <$> chooseInt (0, scope - 1) | scope > 0]
    sub = genExpr sh (depth - 1) scope available

shrinkExpr :: Expr -> [Expr]
shrinkExpr expression = case expression of
    Lit n -> map Lit (shrink n)
    Var _ -> [Lit 0]
    Bin op a b -> [a, b] ++ [Bin op a' b | a' <- shrinkExpr a]
        ++ [Bin op a b' | b' <- shrinkExpr b]
    Call arity args -> args ++ [Call arity args' | args' <- shrinkEach shrinkExpr args]
    Let rhs body -> rhs : [Let rhs' body | rhs' <- shrinkExpr rhs]
        ++ [Let rhs body' | body' <- shrinkExpr body]
    If cmp a b yes no -> [yes, no, a, b] ++
        [If cmp a b yes' no | yes' <- shrinkExpr yes] ++
        [If cmp a b yes no' | no' <- shrinkExpr no]
    Case con args branches -> args ++
        [Case con args' branches | args' <- shrinkEach shrinkExpr args] ++
        [Case con args branches' | branches' <- shrinkEach shrinkExpr branches]

shrinkEach :: (a -> [a]) -> [a] -> [[a]]
shrinkEach _ [] = []
shrinkEach smaller (x:xs) = [y:xs | y <- smaller x] ++
    [x:ys | ys <- shrinkEach smaller xs]

shrinkSpec :: Spec -> [Spec]
shrinkSpec spec =
    [spec { entry = e } | e <- shrinkExpr (entry spec)] ++
    [spec { sharedRhs = Call 1 [e] } | Call 1 [rhs] <- [sharedRhs spec], e <- shrinkExpr rhs] ++
    [spec { bodies = bs } | bs <- shrinkEach shrinkExpr (bodies spec)] ++
    [spec { samples = ns } | ns <- shrinkList shrink (samples spec), not (null ns)]
    -- Keep the local-value category, ADT, signatures and names intact. A shrink
    -- cannot turn a rejected generalized value into an accepted core example.

symbol :: Op -> String
symbol Add = "+"
symbol Sub = "-"
symbol Mul = "*"

parens :: String -> String
parens text = "(" ++ text ++ ")"

renderExpr :: Names -> Shape -> [String] -> Expr -> String
renderExpr ns sh = go
  where
    go scope expression = parens $ case expression of
        Lit n -> show n
        Var index -> scope !! index
        Bin op a b -> go scope a ++ " " ++ symbol op ++ " " ++ go scope b
        Call arity args -> unwords (binding ns ("f" ++ show arity) : map (go scope) args)
        Let rhs body -> "let { " ++ fresh ++ " :: Int; " ++ fresh ++ " = " ++ go scope rhs ++
            " } in " ++ go (fresh:scope) body
          where fresh = binding ns ("v" ++ show (length scope))
        If cmp a b yes no -> "if " ++ go scope a ++ (if cmp then " <= " else " == ")
            ++ go scope b ++ " then " ++ go scope yes ++ " else " ++ go scope no
        Case con args branches -> "case " ++ unwords
            (constructorNames ns !! con : map (go scope) args) ++ " of { " ++
            intercalate "; " [unwords (constructorNames ns !! index : fresh) ++
                " -> " ++ go (fresh ++ scope) body
                | (index, body) <- zip [0..] branches] ++ " }"
          where fresh = [binding ns ("v" ++ show index)
                        | index <- [length scope .. length scope + fields sh - 1]]

source :: Bool -> Spec -> String
source alpha spec = unlines $
    ["{-# LANGUAGE ScopedTypeVariables, FlexibleContexts #-}"
    ,"module " ++ moduleName ns ++ " where"
    ,"data " ++ typeName ns ++ " " ++ unwords vars ++ " = " ++
        intercalate " | " [unwords (con : fieldTypes) |
            con <- take (constructors sh) (constructorNames ns)]
    ] ++ concatMap helper (zip [0..3] (bodies spec)) ++
    [fun "entry" ++ " :: Int -> Int"
    ,localDefinition (fun "entry" ++ " " ++ arg) entryBody localBindings
    ,fun "shared" ++ " :: Int -> " ++ concreteType
    ,localDefinition (fun "shared" ++ " " ++ arg)
        (construct (take (fields sh) [fun "same", fun "same", fun "other"]))
        [fun "same" ++ " :: Int", fun "same" ++ " = " ++ expr [arg] (sharedRhs spec),
         fun "other" ++ " :: Int", fun "other" ++ " = " ++ expr [arg] (sharedRhs spec)]
    ,fun "poison" ++ " :: Int -> " ++ concreteType
    ,fun "poison" ++ " " ++ arg ++ " = " ++ construct
        [if index == bottomField spec then bottom else expr [arg] (sharedRhs spec)
        | index <- [0 .. fields sh - 1]]
    ] ++ generalized
  where
    ns = names alpha spec
    sh = shape spec
    fun = binding ns
    arg = fun "input"
    vars = take (variables sh) [a, b]
    fieldTypes = take (fields sh) (a : repeat (if variables sh == 1 then a else b))
    concreteType = unwords (typeName ns : replicate (variables sh) "Int")
    expr = renderExpr ns sh
    construct args = unwords (constructorNames ns !! selectedConstructor spec : map parens args)
    bottom = if useUndefined spec then "undefined" else "error \"skipped grammar field\""
    localDefinition lhs rhs definitions = case placement spec of
        InLet -> lhs ++ " = let { " ++ intercalate "; " definitions ++ " } in " ++ rhs
        InWhere -> lhs ++ " = " ++ rhs ++ " where { " ++ intercalate "; " definitions ++ " }"
    helper (arity, body) =
        [fun ("f" ++ show arity) ++ " :: " ++ intercalate " -> " (replicate (arity + 1) "Int")
        ,lhs ++ rhs]
      where
        args = [fun ("arg" ++ show i) | i <- [0 .. arity - 1]]
        lhs = unwords (fun ("f" ++ show arity) : args)
        guardExpr = (case args of { [] -> "0"; first:_ -> first }) ++
            (if flippedGuard spec then " < 0" else " >= 0")
        value = expr args body
        rhs | guarded spec = " | " ++ guardExpr ++ " = " ++ value ++
                " | otherwise = " ++ parens (value ++ " + 1")
            | otherwise = " = if " ++ guardExpr ++ " then " ++ value ++
                " else " ++ parens (value ++ " + 1")
    (a, b) = typeVars ns
    x = fun "left"
    y = fun "right"
    z = fun "third"
    polyBindings = case poly spec of
        Identity -> [fun "pick" ++ " :: " ++ a ++ " -> " ++ a,
            fun "pick" ++ " " ++ x ++ " = " ++ x]
        First -> [fun "pick" ++ " :: " ++ a ++ " -> " ++ b ++ " -> " ++ a,
            fun "pick" ++ " " ++ x ++ " " ++ y ++ " = " ++ x]
        Second -> [fun "pick" ++ " :: " ++ a ++ " -> " ++ b ++ " -> " ++ b,
            fun "pick" ++ " " ++ x ++ " " ++ y ++ " = " ++ y]
    selected = case poly spec of
        Identity -> fun "pick" ++ " " ++ fun "local"
        First -> fun "pick" ++ " " ++ fun "local" ++ " True"
        Second -> fun "pick" ++ " True " ++ fun "local"
    (lo, hi) = constants spec
    operands = take (constrainedArity spec) [x, y, z]
    terms = if length operands == 1 then [x, x] else operands
    className = case constraint spec of
        Numeric -> "Num"; FractionalC -> "Fractional"; Equality -> "Eq"; Ordering -> "Ord"
    resultType = case constraint spec of
        Equality -> "Bool"; Ordering -> "Bool"; _ -> a
    operation = case constraint spec of
        Numeric -> intercalate (" " ++ symbol (operator spec) ++ " ") terms
        FractionalC -> parens (intercalate " + " terms) ++ " / " ++ show hi
        Equality -> x ++ (if flippedGuard spec then " /= " else " == ") ++ last terms
        Ordering -> x ++ (if flippedGuard spec then " < " else " >= ") ++ last terms
    typed value = parens (value ++ " :: " ++ scalarType spec)
    literal n = if scalarType spec == "Bool" then show (even n) else show n
    application = unwords (fun "constrained" :
        map (typed . literal) (take (constrainedArity spec) [lo, hi, lo + hi]))
    condition = case constraint spec of
        Equality -> application; Ordering -> application; _ -> parens application ++ " >= 0"
    localBindings = polyBindings ++
        [fun "constrained" ++ " :: " ++ className ++ " " ++ a ++ " => " ++
            intercalate " -> " (replicate (constrainedArity spec) a ++ [resultType])
        ,unwords (fun "constrained" : operands) ++ " = " ++ operation
        ,fun "local" ++ " :: Int"
        ,fun "local" ++ " = " ++ expr [arg] (entry spec)]
    entryBody = "if " ++ condition ++ " then " ++ adjusted selected ++
        " else " ++ parens (adjusted selected ++ " + 1")
    adjusted term = case localValue spec of
        Nothing -> term
        Just _ -> fun "generalized" ++ " " ++ parens term
    generalized = case localValue spec of
        Nothing -> []
        Just form -> [fun "generalized" ++ " :: Int -> Int",
            localDefinition (fun "generalized" ++ " " ++ arg) (use form) (definition form)]
    valueName = fun "value"
    definition form = case form of
        NumericValue -> [valueName ++ " :: Num " ++ a ++ " => " ++ a,
            valueName ++ " = " ++ parens (show lo) ++ " " ++ symbol (operator spec) ++ " " ++ show hi]
        FractionalValue -> [valueName ++ " :: Fractional " ++ a ++ " => " ++ a,
            valueName ++ " = " ++ parens (show lo) ++ " / " ++ show hi]
        MaybeValue -> [valueName ++ " :: Maybe " ++ a, valueName ++ " = Nothing"]
        ListValue -> [valueName ++ " :: [" ++ a ++ "]", valueName ++ " = []"]
        ClosedNumericValue -> [valueName ++ " :: Num Double => Double",
            valueName ++ " = " ++ parens (show lo) ++ " " ++ symbol (operator spec) ++ " " ++ show hi]
        ClosedEqualityValue -> [valueName ++ " :: Eq Char => Bool",
            valueName ++ " = " ++ show (if even lo then 'a' else 'z') ++ " == " ++
                show (if even hi then 'b' else 'z')]
    use form = case form of
        NumericValue -> "if (" ++ valueName ++ " :: Int) > 0 && (" ++ valueName ++
            " :: Double) > 0 then " ++ arg ++ " else " ++ parens (arg ++ " + 1")
        FractionalValue -> "if (" ++ valueName ++ " :: Float) > 0 && (" ++ valueName ++
            " :: Double) > 0 then " ++ arg ++ " else " ++ parens (arg ++ " + 1")
        MaybeValue -> "case (" ++ valueName ++ " :: Maybe Int) of { Nothing -> " ++ arg ++
            "; Just " ++ x ++ " -> " ++ x ++ " }"
        ListValue -> "case (" ++ valueName ++ " :: [Int]) of { [] -> " ++ arg ++
            "; " ++ x ++ " : " ++ y ++ " -> " ++ x ++ " }"
        ClosedNumericValue -> "if " ++ valueName ++ " > 0 then " ++ arg ++
            " else " ++ parens (arg ++ " + 1")
        ClosedEqualityValue -> "if " ++ valueName ++ " then " ++ arg ++
            " else " ++ parens (arg ++ " + 1")

features :: Spec -> [String]
features spec =
    [show (shape spec), show (placement spec), show (poly spec)
    ,show (constraint spec) ++ " " ++ scalarType spec ++ "/" ++ show (constrainedArity spec)
    ,if guarded spec then "guards" else "if"
    ,"bottom field " ++ show (bottomField spec), if useUndefined spec then "undefined" else "error"
    ,show (localValue spec)] ++
    nub (concatMap exprFeatures (entry spec : sharedRhs spec : bodies spec))

exprFeatures :: Expr -> [String]
exprFeatures expression = case expression of
    Lit _ -> ["literal"]
    Var _ -> ["variable"]
    Bin op a b -> show op : concatMap exprFeatures [a, b]
    Call arity args -> ("call/" ++ show arity) : concatMap exprFeatures args
    Let rhs body -> "let-expression" : concatMap exprFeatures [rhs, body]
    If _ a b yes no -> "if-expression" : concatMap exprFeatures [a, b, yes, no]
    Case _ args branches -> "case-expression" : concatMap exprFeatures (args ++ branches)
