module BuiltinChecks (checkBuiltinSupport, checkBuiltinIdentities) where

import BuiltinHarness
import ConstructionAst (collectAst)
import Control.Monad (forM, forM_, unless, when)
import Data.List (isInfixOf)
import GeneratedFunctions (parseHaskellModule)
import GeneratedModules (writeModule)
import GHC (hsmodImports, ideclName, mkModuleName, unLoc)
import GHC.Types.Name.Reader (RdrName(Qual))
import ObserverHarness qualified as Observer
import ReferenceFailure (ExternalDiagnostic(..), externalFailure, translatePublic)
import System.Directory (doesFileExist)
import System.FilePath ((</>), takeBaseName)

checkBuiltinSupport :: IO ()
checkBuiltinSupport = checks "builtin-support"
    [("minimal publication", minimal), ("support namespaces", namespaces),
     ("unused Prelude names under local binders", localPrelude),
     ("joint non-Char and explicit provider", joint),
     ("signature-only constraints and direct list call", signatures)]

checkImplicitPrelude :: FilePath -> IO ()
checkImplicitPrelude output = do
    published <- parseHaskellModule output
    let imports = map (unLoc . ideclName . unLoc) (hsmodImports published)
        qualifiers = [qualifier | Qual qualifier _ <- collectAst published]
    when (mkModuleName "Prelude" `elem` (imports ++ qualifiers)) $
        fail (output ++ ": expected implicit, unqualified Prelude")

minimal :: IO ()
minimal = workspace "minimal" $ \root token -> do
    output <- publish root ("Arithmetic" ++ token) []
        ["run :: Int -> Int -> Int", "run x y = x + y"]
    checkImplicitPrelude output
    (names, imports) <- surface root output
    unless (all (`notElem` names) ["Scalar", "FoldableT", "GeneratedDemand"]
        && all (`notElem` imports) ["Memorist.Example.List", "Memorist.Data.List", "Test.QuickCheck"]) $
        fail ("unused support is public: " ++ show (names, imports))
    observe root (unlines (observerHeader ["import qualified " ++ takeBaseName output ++ " as G"]
        ++ ["main :: IO ()", "main = check \"minimal\" 12 1 (M.fromPure2 G.runM (5 :: Int) (7 :: Int))"]))

localPrelude :: IO ()
localPrelude = workspace "localPrelude" $ \root token -> do
    output <- publish root ("LocalPrelude" ++ token) []
        ["identity, second, third :: a -> a",
         "identity id = id", "second pure = pure", "third error = error"]
    requireCompile root output

namespaces :: IO ()
namespaces = workspace "namespaces" $ \root token -> do
    output <- publish root ("HomeTypes" ++ token) []
        ["import qualified Prelude as P",
         "data Foldable = Foldable P.Int", "data Int = LocalInt P.Int",
         "data Eq = LocalEq P.Int", "run :: Foldable -> P.Int", "run (Foldable n) = n"]
    (names, imports) <- surface root output
    unless (all (`notElem` names) ["foldrT", "foldlT", "concatMapT", "Scalar"]
        && "Memorist.Example.List" `notElem` imports) $
        fail "a home constructor selected a class support block"
    observe root (unlines (observerHeader
        ["import qualified " ++ takeBaseName output ++ " as G", "import qualified HomeTypes" ++ token ++ " as S"]
        ++ ["main :: IO ()", "main = check \"home type identity\" 7 1 (M.fromPure1 G.runM (S.Foldable 7))"]))

joint :: IO ()
joint = workspace "joint" $ \root token -> do
    let inputs =
            [("Numbers", ["data Box = Box Int", "run :: Int -> Int", "run n = n"])
            ,("Flags", ["data Flag = Flag Bool", "run :: Int -> Int", "run n = n"])
            ,("Dead", ["data Box a = Box a", "run :: Int -> Int", "run n = let unused = Box 'x' in n"])
            ,("Comparison", ["data Count = Count Int", "same :: Char -> Bool", "same c = c == 'x'"])
            ]
    outputs <- forM inputs $ \(prefix, body) ->
        publish root (prefix ++ token) ["{-# OPTIONS_GHC -Wno-unused-local-binds #-}"] body
    mapM_ checkImplicitPrelude outputs
    file <- writeModule root "Provider" (provider (map takeBaseName outputs))
    requireCompile root file

signatures :: IO ()
signatures = workspace "signatures" $ \root token -> do
    forM_ [("Scalar", "Eq a => a -> a", "Scalar"),
           ("Foldable", "Foldable t => t Int -> t Int", "FoldableT")] $ \(prefix, ty, expected) -> do
        output <- publish root (prefix ++ token) [] ["keep :: " ++ ty, "keep x = x"]
        (names, _) <- surface root output
        unless (expected `elem` names) (fail ("missing signature support: " ++ expected))
        file <- writeModule root "Provider" (provider [takeBaseName output])
        requireCompile root file
    output <- publish root ("Head" ++ token) ["{-# OPTIONS_GHC -Wno-x-partial #-}"]
        ["first :: [Int] -> Int", "first xs = head xs"]
    (names, imports) <- surface root output
    unless ("FoldableT" `notElem` names && "Memorist.Example.List" `elem` imports) $
        fail "direct head must import ML without selecting Foldable"
    observe root (unlines (observerHeader ["import qualified " ++ takeBaseName output ++ " as G"]
        ++ ["main :: IO ()", "main = check \"direct head\" 7 2 (M.fromPure1 G.firstM ([7] :: [Int]))"]))

checkBuiltinIdentities :: IO ()
checkBuiltinIdentities = checks "builtin-identities"
    [("operators, arities, aliases and source shadows", identities),
     ("home modules with compiler module spellings", moduleIdentities),
     ("home scalar and container type spellings", homeTypes),
     ("home and builtin type indices", typeIndices),
     ("home and external class gates", classGates),
     ("boxed containers and Foldable methods", containers),
     ("private constructor rejection", privateConstructor)]

moduleIdentities :: IO ()
moduleIdentities = forM_
    [("GHC.Internal.Base", ".", "Int -> Int -> Int", "x + y", "10"),
     ("GHC.Classes", "==", "Int -> Int -> Bool", "x > y", "True")] $
    \(owner, operator, ty, body, expected) -> workspace "definingModule" $ \root token -> do
        let leaf = "Home" ++ token
            outputName = "Output" ++ token
            output = root </> (outputName ++ ".hs")
        source <- writeModule root leaf (unlines
            ["module " ++ owner ++ " where", "import Prelude hiding ((" ++ operator ++ "))",
             "(" ++ operator ++ ") :: " ++ ty, "x " ++ operator ++ " y = " ++ body,
             "run :: Int -> " ++ if expected == "True" then "Bool" else "Int",
             "run x = x " ++ operator ++ " 3"])
        translatePublic "builtin translation" source output >>=
            either (externalFailure TranslationDiagnostic leaf) pure
        observe root (unlines (observerHeader ["import qualified " ++ outputName ++ " as G"]
            ++ ["main :: IO ()",
                "main = check \"home defining module\" " ++ expected ++ " 2 (M.fromPure1 G.runM (7 :: Int))"]))

homeTypes :: IO ()
homeTypes = forM_ cases $ \(label, declarations, observations) ->
    workspace label $ \root token -> do
        let name = label ++ token
        output <- publish root name [] declarations
        file <- writeModule root "Provider" (provider [takeBaseName output])
        requireCompile root file
        (names, imports) <- surface root output
        unless (all (`notElem` names) ["Scalar", "foldrT", "foldlT", "concatMapT"]
            && "Memorist.Example.List" `notElem` imports) $
            fail "home type spellings selected builtin class support"
        observe root (unlines (observerHeader
            ["import qualified " ++ name ++ " as S",
             "import qualified " ++ takeBaseName output ++ " as G"]
            ++ ["main :: IO ()", "main = do"]
            ++ concatMap observation observations))
  where
    cases =
        [("HomeScalars",
          ["import Prelude hiding (Int, Bool, Char)", "import qualified Prelude as P",
           "data Int = Small { intPayload :: P.Int }", "data Bool = One | Other",
           "data Char = Glyph { charPayload :: P.Int }",
           "makeInt :: P.Int -> Int", "makeInt n = Small (n + 2)",
           "makeBool :: P.Int -> Bool", "makeBool n = if n P.> 0 then One else Other",
           "makeChar :: P.Int -> Char", "makeChar n = Glyph (n P.* 3)",
           "inspectInt :: Int -> P.Int", "inspectInt (Small n) = n",
           "inspectBool :: Bool -> P.Int", "inspectBool One = 11", "inspectBool Other = 13",
           "inspectChar :: Char -> P.Int", "inspectChar (Glyph n) = n"],
          [("Int", "G.IntT", "inspectInt", 7, 9, "G.SmallD (M.Need 9)"),
           ("Int", "G.IntT", "intPayload", 7, 9, "G.SmallD (M.Need 9)"),
           ("Bool", "G.BoolT", "inspectBool", 7, 11, "G.OneD"),
           ("Bool", "G.BoolT", "inspectBool", 0, 13, "G.OtherD"),
           ("Char", "G.CharT", "inspectChar", 7, 21, "G.GlyphD (M.Need 21)"),
           ("Char", "G.CharT", "charPayload", 7, 21, "G.GlyphD (M.Need 21)")]),
         ("HomeContainers",
          ["import Prelude hiding (Maybe(..), Foldable)", "import qualified Prelude as P",
           "data Maybe a = Nothing | Just a", "data Foldable = Folded { foldedValue :: P.Int }",
           "makeMaybe :: P.Int -> Maybe P.Int",
           "makeMaybe n = if n P.> 0 then Just (n + 1) else Nothing",
           "makeFoldable :: P.Int -> Foldable", "makeFoldable n = Folded (n P.* 2)",
           "inspectMaybe :: Maybe P.Int -> P.Int",
           "inspectMaybe Nothing = 0", "inspectMaybe (Just n) = n",
           "inspectFoldable :: Foldable -> P.Int", "inspectFoldable (Folded n) = n"],
          [("Maybe", "G.MaybeT Int", "inspectMaybe", 7, 8, "G.JustD (M.Need 8)"),
           ("Maybe", "G.MaybeT Int", "inspectMaybe", 0, 0, "G.NothingD"),
           ("Foldable", "G.FoldableT'", "inspectFoldable", 7, 14, "G.FoldedD (M.Need 14)"),
           ("Foldable", "G.FoldableT'", "foldedValue", 7, 14, "G.FoldedD (M.Need 14)")])]
    observation :: (String, String, String, Int, Int, String) -> [String]
    observation (ty, target, inspect, input, expected, demand) =
        ["  let result = M.eval1 (M.fromPure1 G.make" ++ ty ++ "M (" ++ show input ++ " :: Int)) :: M.Annotated (" ++ target ++ ")",
         "      original = S.make" ++ ty ++ " " ++ show input,
         "      restored = M.abstract (M.value result)",
         "  unless (S." ++ inspect ++ " restored == S." ++ inspect ++ " original) (fail \"home type round trip\")",
         "  unless (M.fullDemand (M.value result) == " ++ demand ++ ") (fail \"home type full demand\")",
         "  unless (M.toInteger (M.calcCost result (" ++ demand ++ ")) == 1) (fail \"home type constructor cost\")",
         "  check \"home type inspection\" " ++ show expected ++ " 1 (M.fromPure1 G." ++ inspect ++ "M original)"]

typeIndices :: IO ()
typeIndices = workspace "indices" $ \root token -> do
    let name = "HomeIndices" ++ token
        samples =
            [("flag", "'True", "'S.True"), ("optional", "'Just", "'S.Just"),
             ("nat", "'NatTag", "'S.NatTag"), ("symbol", "'SymbolTag", "'S.SymbolTag"),
             ("number", "3", "3"), ("text", "\"tag\"", "\"tag\"")]
    output <- publish root name ["{-# LANGUAGE DataKinds, PolyKinds #-}"]
        (["import qualified Prelude as P",
          "data Bool = True | False", "data Maybe = Just | Nothing",
          "data Nat = NatTag", "data Symbol = SymbolTag",
          "data Index (a :: k) = Index P.Int",
          "data Flag (a :: Bool) = Flag P.Int", "data Optional (a :: Maybe) = Optional P.Int",
          "data Natural (a :: Nat) = Natural P.Int", "data Symbolic (a :: Symbol) = Symbolic P.Int",
          "data Numeric a = Numeric P.Int [Numeric 3]",
          "data Textual a = Textual P.Int [Textual \"tag\"]",
          "keepNumeric :: Numeric 3 -> Numeric 3", "keepNumeric x = x",
          "keepTextual :: Textual \"tag\" -> Textual \"tag\"", "keepTextual x = x",
          "keepFlag :: Flag 'True -> Flag 'True", "keepFlag x = x",
          "keepOptional :: Optional 'Just -> Optional 'Just", "keepOptional x = x",
          "keepNatural :: Natural 'NatTag -> Natural 'NatTag", "keepNatural x = x",
          "keepSymbolic :: Symbolic 'SymbolTag -> Symbolic 'SymbolTag", "keepSymbolic x = x"]
         ++ concat [[label ++ " :: Index " ++ index ++ " -> Index " ++ index, label ++ " x = x"]
                   | (label, index, _) <- samples])
    file <- writeModule root "Provider" (provider [takeBaseName output])
    requireCompile root file
    observe root (unlines
        (["{-# LANGUAGE DataKinds #-}"] ++ Observer.observerHeader
         ["import Control.Monad (unless)",
          "import qualified Memorist.Data.List as L",
          "import qualified " ++ name ++ " as S", "import qualified " ++ takeBaseName output ++ " as G"]
         ++ ["main :: IO ()", "main = do"]
         ++ concat
            [["  let result = M.eval1 (M.fromPure1 G." ++ label ++ "M (S.Index 7 :: S.Index " ++ index ++ "))",
              "      restored = M.abstract (M.value result) :: S.Index " ++ index,
              "  unless ((case restored of S.Index n -> n) == 7) (fail \"index round trip\")",
              "  unless (M.fullDemand (M.value result) == G.IndexD (M.Need 7)) (fail \"index full demand\")",
              "  unless (M.toInteger (M.calcCost result (G.IndexD (M.Need 7))) == 1) (fail \"index cost\")"]
             | (label, _, index) <- samples]
         ++ concat
            [["  let result = M.eval1 (M.fromPure1 G.keep" ++ ty ++ "M (S." ++ ty ++ " 7 [] :: S." ++ ty ++ " " ++ index ++ "))",
              "      restored = M.abstract (M.value result) :: S." ++ ty ++ " " ++ index,
              "      demand = G." ++ ty ++ "D (M.Need 7) (M.Need L.NilD)",
              "  unless ((case restored of S." ++ ty ++ " n xs -> (n, null xs)) == (7, True)) (fail \"builtin kind round trip\")",
              "  unless (M.fullDemand (M.value result) == demand) (fail \"builtin kind full demand\")",
              "  unless (M.toInteger (M.calcCost result demand) == 1) (fail \"builtin kind cost\")"]
             | (ty, index) <- [("Numeric", "3"), ("Textual", "\"tag\"")]]))

classGates :: IO ()
classGates = forM_ [("Eq", True), ("Foldable", True), ("Show", False)] $ \(cls, home) ->
  workspace "classGate" $ \root token -> do
    let name = "HomeClass" ++ token
        output = root </> "Rejected.hs"
        declarations =
            if home then ["import Prelude hiding (" ++ cls ++ ")",
                          "class " ++ cls ++ " a where", "  witness :: a -> a"]
            else []
        diagnostic = if home then "unsupported declaration" else "unsupported type constraint"
    source <- writeModule root name (unlines
        (["module " ++ name ++ " where"] ++ declarations
         ++ ["keep :: " ++ cls ++ " a => a -> a", "keep x = x"]))
    result <- translatePublic "builtin translation" source output
    exists <- doesFileExist output
    unless (either (diagnostic `isInfixOf`) (const False) result && not exists) $
        fail ("class gate changed: " ++ show result)

identities :: IO ()
identities = workspace "identity" $ \root token -> do
    let name = "Operators" ++ token
        integerOps = [("add", "+"), ("sub", "-"), ("mul", "*"), ("division", "`div`"),
                      ("modulo", "`mod`"), ("quotient", "`quot`"), ("remainder", "`rem`")]
        comparisons = [("equal", "=="), ("unequal", "/="), ("less", "<"), ("greater", ">"),
                       ("lessEqual", "<="), ("greaterEqual", ">=")]
        declarations ty = concatMap (\(fn, op) -> [fn ++ " :: Int -> Int -> " ++ ty, fn ++ " x y = x " ++ op ++ " y"])
    output <- publish root name [] $
        ["import Prelude hiding (head, foldr, negate)", "import qualified Prelude as P"]
        ++ declarations "Int" integerOps ++ declarations "Bool" comparisons
        ++ ["fraction :: Double -> Double -> Double", "fraction x y = x / y",
            "both, eitherValue :: Bool -> Bool -> Bool", "both x y = x && y", "eitherValue x y = x || y",
            "head, foldr, negate :: Int -> Int", "head x = x + 2", "foldr x = x + 3", "negate x = x + 4",
            "selected, negative, bump, lower, composed, qualified :: Int -> Int",
            "selected x = head x + foldr x + negate x", "negative x = -(x + 1)",
            "bump x = x + 2", "lower x = x - 1", "composed x = (lower . bump) x", "qualified x = x P.+ 1",
            "zero :: Int", "zero = 7", "three :: Int -> Int -> Int -> Int", "three x y z = x + y * z",
            "eqIdentity :: P.Eq a => a -> a", "eqIdentity x = x",
            "fracIdentity :: P.Fractional a => a -> a", "fracIdentity x = x"]
        ++ concat [["identity" ++ cls ++ " :: P." ++ cls ++ " a => a -> a",
                    "identity" ++ cls ++ " x = x"]
                  | cls <- ["Num", "Ord", "Floating", "Integral", "Real", "RealFrac", "RealFloat", "Enum", "Bounded"]]
    let imports = ["import qualified " ++ name ++ " as S", "import qualified " ++ takeBaseName output ++ " as G"]
        binary (fn, _) = "  check " ++ show fn ++ " (S." ++ fn ++ " 11 3) 1 (M.fromPure2 G." ++ fn ++ "M (11 :: Int) (3 :: Int))"
        unary fn ticks = "  check " ++ show fn ++ " (S." ++ fn ++ " 7) " ++ show ticks ++ " (M.fromPure1 G." ++ fn ++ "M (7 :: Int))"
    observe root (unlines (observerHeader imports
        ++ ["main :: IO ()", "main = do"] ++ map binary (integerOps ++ comparisons)
        ++ ["  check \"/\" (S.fraction 11 3) 1 (M.fromPure2 G.fractionM (11 :: Double) (3 :: Double))",
            "  check \"&&\" False 1 (M.fromPure2 G.bothM False (error \"cold\" :: Bool))",
            "  check \"||\" True 1 (M.fromPure2 G.eitherValueM True (error \"cold\" :: Bool))",
            "  check \"zero arity\" S.zero 0 G.zeroM",
            "  check \"arity three\" (S.three 2 3 4) 1 (M.fromPure3 G.threeM (2 :: Int) (3 :: Int) (4 :: Int))",
            "  unless (M.value (M.eval1 (M.lazy (pure 'x') >>= G.eqIdentityM)) == 'x') (fail \"Scalar Char\")",
            "  check \"Fractional Float\" (7 :: Float) 1 (M.fromPure1 G.fracIdentityM (7 :: Float))"]
        ++ ["  check " ++ show ("Scalar " ++ ty) ++ " (" ++ value ++ " :: " ++ ty
            ++ ") 1 (M.fromPure1 G.eqIdentityM (" ++ value ++ " :: " ++ ty ++ "))"
           | (ty, value) <- [("Int", "7"), ("Integer", "7"), ("Bool", "True"),
                             ("Float", "7"), ("Double", "7"), ("()", "()")]]
        ++ [unary fn ticks | (fn, ticks) <- [("negative", 1 :: Int), ("composed", 3), ("qualified", 1), ("selected", 4)]]))

containers :: IO ()
containers = workspace "containers" $ \root token -> do
    let name = "Folds" ++ token
    output <- publish root name ["{-# OPTIONS_GHC -Wno-x-partial #-}"] [
        "plus :: Int -> Int -> Int", "plus x y = x + y",
        "list :: [Int] -> Int", "list xs = foldr plus 0 xs",
        "adapter :: [Int] -> Int", "adapter xs = foldr (+) 0 xs",
        "optional :: Maybe Int -> Int", "optional xs = foldl plus 1 xs",
        "pair :: (Bool, Int) -> Int", "pair xs = foldr plus 2 xs",
        "duplicate :: Int -> [Int]", "duplicate x = [x,x]",
        "expand :: Maybe Int -> [Int]", "expand xs = concatMap duplicate xs",
        "bump :: Int -> Int", "bump x = x + 1",
        "positive :: Int -> Bool", "positive x = x > 0",
        "mapped, filtered, rest :: [Int] -> [Int]",
        "mapped xs = map bump xs", "filtered xs = filter positive xs", "rest xs = tail xs",
        "zipped :: [Int] -> [Int] -> [Int]", "zipped xs ys = zipWith plus xs ys",
        "optionalValue :: Int -> Maybe Int", "optionalValue x = Just x",
        "emptyOptional :: Maybe Int", "emptyOptional = Nothing",
        "cons :: Int -> [Int] -> [Int]", "cons x xs = x : xs"]
    observe root (unlines (observerHeader
        ["import qualified " ++ name ++ " as S", "import qualified " ++ takeBaseName output ++ " as G"]
        ++ ["main :: IO ()", "main = do",
        "  check \"list fold\" (S.list [1,2,3]) 8 (M.fromPure1 G.listM ([1,2,3] :: [Int]))",
        "  check \"primitive adapter\" (S.adapter [1,2,3]) 5 (M.fromPure1 G.adapterM ([1,2,3] :: [Int]))",
        "  check \"Maybe fold\" (S.optional (Just 7)) 3 (M.fromPure1 G.optionalM (Just (7 :: Int)))",
        "  check \"pair fold\" (S.pair (False,7)) 3 (M.fromPure1 G.pairM (False,7 :: Int))",
        "  let result = M.eval1 (M.fromPure1 G.expandM (Just (7 :: Int)))",
        "  unless ((M.abstract (M.value result) :: [Int]) == S.expand (Just 7)) (fail \"concatMap\")",
        "  unless (M.toInteger (M.calcCost result (M.fullDemand (M.value result))) == 7) (fail \"concatMap cost\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure1 G.mappedM ([-1,2] :: [Int])))) :: [Int]) == S.mapped [-1,2]) (fail \"map\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure1 G.filteredM ([-1,2] :: [Int])))) :: [Int]) == S.filtered [-1,2]) (fail \"filter\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure1 G.restM ([1,2] :: [Int])))) :: [Int]) == S.rest [1,2]) (fail \"tail\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure2 G.zippedM ([1,2] :: [Int]) ([3,4] :: [Int])))) :: [Int]) == S.zipped [1,2] [3,4]) (fail \"zipWith\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure1 G.optionalValueM (7 :: Int)))) :: Maybe Int) == S.optionalValue 7) (fail \"Just\")",
        "  unless ((M.abstract (M.value (M.eval1 G.emptyOptionalM)) :: Maybe Int) == S.emptyOptional) (fail \"Nothing\")",
        "  unless ((M.abstract (M.value (M.eval1 (M.fromPure2 G.consM (7 :: Int) ([8] :: [Int])))) :: [Int]) == S.cons 7 [8]) (fail \"cons\")"]))

privateConstructor :: IO ()
privateConstructor = workspace "private" $ \root token -> do
    let name = "Private" ++ token
    source <- writeModule root name (unlines ["module " ++ name ++ " (Hidden) where", "data Hidden = Secret Char"])
    -- The public facade must reject a source whose constructor cannot be imported.
    result <- translatePublic "builtin translation" source (root </> "PrivateOutput.hs")
    unless (either ("constructor" `isInfixOf`) (const False) result) $
        fail ("private constructor accepted: " ++ show result)
