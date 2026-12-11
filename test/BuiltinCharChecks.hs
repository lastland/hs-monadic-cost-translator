module BuiltinCharChecks (checkBuiltinChar) where

import BuiltinHarness
import Control.Monad (unless)
import Cost.Translate (translateFile)
import Data.List (isInfixOf)
import GeneratedModules (writeModule)
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName)

data CharCase = CharCase
    { label :: String
    , selectsChar :: Bool
    , declarations :: [String]
    , sourceType :: String
    , targetType :: String
    , sourceValue :: String
    , projection :: String
    , expected :: String
    , demandType :: String
    , fullDemand :: String
    , extraChecks :: [String]
    }

checkBuiltinChar :: IO ()
checkBuiltinChar = checks "builtin-char" $
    [(label sample, conversion sample) | sample <- cases]
    ++ [("physical LINE keys and dead Char", deadMapped),
        ("whole-module gate before pruning", deadGate),
        ("future polymorphic client contract", clientContract)]

conversion :: CharCase -> IO ()
conversion sample = workspace (label sample) $ \root token -> do
    let name = label sample ++ token
    output <- publish root name pragmas (declarations sample)
    -- The negative oracle is a real provider, not a text search for instances.
    unless (selectsChar sample) $ do
        file <- writeModule root "Provider" (provider [takeBaseName output])
        requireCompile root file
    observe root (client sample name (takeBaseName output))

pragmas :: [String]
pragmas = ["{-# LANGUAGE DataKinds, PolyKinds, TypeOperators #-}",
           "{-# OPTIONS_GHC -Wno-unused-local-binds #-}"]

client :: CharCase -> String -> String -> String
client sample source output = unlines $
    ["{-# LANGUAGE DataKinds, PolyKinds, TypeFamilies, TypeOperators #-}",
     "module Main (main) where",
     "import Control.Monad (forM_, unless)",
     "import qualified " ++ source ++ " as S",
     "import qualified " ++ output ++ " as G",
     "import qualified Memorist.Memorist as M",
     "import qualified Test.QuickCheck as QC",
     "original :: " ++ sourceType sample,
     "original = M.abstract represented",
     "represented :: " ++ targetType sample,
     "represented = M.value result",
     "result :: M.Annotated (" ++ targetType sample ++ ")",
     "result = M.eval1 (M.reprM (" ++ sourceValue sample ++ " :: " ++ sourceType sample
         ++ ") :: M.MemoristM (" ++ targetType sample ++ "))",
     "expectedDemand :: " ++ demandType sample,
     "expectedDemand = " ++ fullDemand sample,
     "check :: String -> Bool -> IO ()",
     "check name ok = unless ok (fail name)",
     "main :: IO ()",
     "main = do",
     "  check \"round trip\" ((" ++ projection sample ++ ") == " ++ expected sample ++ ")",
     "  check \"full demand\" (M.fullDemand represented == expectedDemand)",
     "  forM_ [0, 1, 8] $ \\budget -> do",
     "    demands <- QC.generate (QC.vectorOf 20 (G.genDemandBudget budget represented))",
     "    forM_ demands $ \\d -> check \"generated demand cost\" (M.toInteger (M.calcCost result d) == 0)",
     "  arbitraryDemand <- QC.generate (M.arbDemandFrom represented)",
     "  forM_ (arbitraryDemand : expectedDemand : G.shrinkDemandCompatible represented expectedDemand) $ \\d -> do",
     "    check \"demand is total\" (not (null (show d)))",
     "    check \"conversion cost\" (M.toInteger (M.calcCost result d) == 0)"]
    ++ map ("  " ++) (extraChecks sample)

cases :: [CharCase]
cases =
    [boxCase "CharField" True ["data Box = Box Char"] "" "S.Box 'x'" charProjection "'x'" charDemand []
    ,boxCase "BoxSignature" True (box ++ keep "Box Char") " Char" "S.Box 'x'" charProjection "'x'" charDemand []
    ,boxCase "BoxHidden" True (box ++ hidden "Box 'x'") " Char" "S.Box 'x'" charProjection "'x'" charDemand (retained "hidden")
    ,boxCase "RecordHidden" True ("data Box a = Box { payload :: a }" : hidden "Box { payload = 'x' }")
        " Char" "S.Box 'x'" charProjection "'x'" charDemand (retained "hidden")
    ,CharCase "PhantomChar" True ("data Phantom a = Phantom Int" : keep "Phantom Char")
        "S.Phantom Char" "G.PhantomT Char" "S.Phantom 7" "case original of S.Phantom n -> n" "(7 :: Int)"
        "G.PhantomD Char" "G.PhantomD (M.Need 7)" []
    ,CharCase "HigherChar" True ("data Higher f a = Higher (f a)" : keep "Higher ((,) Char) Int")
        "S.Higher ((,) Char) Int" "G.HigherT (M.PairT Char) Int" "S.Higher ('x', 7)"
        "case original of S.Higher p -> p" "('x', 7 :: Int)"
        "G.HigherD (M.PairD Char) Int" "G.HigherD (M.Need (M.PairD (M.Need 'x') (M.Need 7)))" []
    ,indexCase "LiteralIndex" False "Char" "'x'" "'x'" []
    ,indexCase "MaybeLiteralIndex" False "Maybe Char" "('Just 'x')" "('Just 'x')" []
    ,indexCase "PolyKindLiteral" False "k" "('x' :: Char)" "('x' :: Char)" []
    ,indexCase "TypeIndex" True "Maybe k" "('Just Char)" "('Just Char)" []
    ,indexCase "NestedTypeIndex" True "Maybe k" "('Just (Box Char))" "('Just (G.BoxT Char))" box
    ,(indexCase "KindOnly" False "Char" "'x'" "'x'" [])
        { declarations = ["data Index (a :: Char) = Index Int"] }
    ,boxCase "FieldTypeIndex" True
        ["data Index (a :: Maybe k) = Index Int", "data Box = Box (Index ('Just Char))"]
        "" "S.Box (S.Index 7)" "case original of S.Box (S.Index n) -> n" "(7 :: Int)"
        "G.BoxD (M.Need (G.IndexD (M.Need 7)))" []
    ,boxCase "ShadowedChar" False
        ["import Prelude hiding (Char)", "data Char = Letter Int", "data Box = Box Char"]
        "" "S.Box (S.Letter 7)" "case original of S.Box (S.Letter n) -> n" "(7 :: Int)"
        "G.BoxD (M.Need (G.LetterD (M.Need 7)))" []
    ,boxCase "ScalarCharOnly" False (box ++ ["same :: Char -> Bool", "same c = c == 'x'"])
        " Int" "S.Box 7" "case original of S.Box n -> n" "(7 :: Int)" "G.BoxD (M.Need 7)"
        ["check \"raw scalar Char\" (M.value (M.eval1 (M.lazy (pure 'x') >>= G.sameM)))"]
    ,boxCase "LiveMapped" True (box ++ mapped "(n)" "'x'")
        " Char" "S.Box 'x'" charProjection "'x'" charDemand (retained "run")
    ,boxCase "TopCharKept" True
        (box ++ ["run :: Int -> Int", "run n = let unused = Box False in n"] ++ hidden "Box 'x'")
        " Char" "S.Box 'x'" charProjection "'x'" charDemand (retained "hidden")
    ,boxCase "FieldCharKept" True
        ["data Box = Box Char", "run :: Int -> Int", "run n = let unused = Box 'x' in n"]
        "" "S.Box 'x'" charProjection "'x'" charDemand (retained "run")
    ,CharCase "MappedChar" True
        (["data Envelope a = Wrap a", "data Carrier f a = Carry (f a)"] ++ keep "Carrier Envelope Char")
        "S.Carrier S.Envelope Char" "G.CarrierT G.EnvelopeT Char" "S.Carry (S.Wrap 'x')"
        "case original of S.Carry (S.Wrap c) -> c" "'x'"
        "G.CarrierD G.EnvelopeD Char" "G.CarryD (M.Need (G.WrapD (M.Need 'x')))" []
    ,CharCase "EncodedConstructors" True
        ("data a :#: b = a :%: b" : keep "(Int :#: Char)")
        "(Int S.:#: Char)" "G.ConstructorT_58_35_58 Int Char" "(7 S.:%: 'x')"
        "case original of n S.:%: c -> (n,c)" "(7 :: Int, 'x')"
        "G.ConstructorD_58_35_58 Int Char" "G.ConstructorD_58_37_58 (M.Need 7) (M.Need 'x')" []
    ]
  where
    charProjection = "case original of S.Box c -> c"
    charDemand = "G.BoxD (M.Need 'x')"

boxCase :: String -> Bool -> [String] -> String -> String -> String -> String -> String -> [String] -> CharCase
boxCase name char body args value project result =
    CharCase name char body ("S.Box" ++ args) ("G.BoxT" ++ args) value project result ("G.BoxD" ++ args)

indexCase :: String -> Bool -> String -> String -> String -> [String] -> CharCase
indexCase name char kind index target more =
    CharCase name char (more ++ ["data Index (a :: " ++ kind ++ ") = Index Int"] ++ keep ("Index " ++ index))
        ("S.Index " ++ qualify index) ("G.IndexT " ++ target) "S.Index 7" "case original of S.Index n -> n"
        "(7 :: Int)" ("G.IndexD " ++ demandIndex) "G.IndexD (M.Need 7)" []
  where
    qualify value | name == "NestedTypeIndex" = "('Just (S.Box Char))"
                  | otherwise = value
    demandIndex | name == "NestedTypeIndex" = "('Just (G.BoxD Char))"
                | otherwise = target

box :: [String]
box = ["data Box a = Box a"]

keep :: String -> [String]
keep ty = ["keep :: " ++ ty ++ " -> " ++ ty, "keep x = x"]

hidden :: String -> [String]
hidden value = ["hidden :: Int -> Int", "hidden n = case " ++ value ++ " of Box _ -> n"]

retained :: String -> [String]
retained name =
    ["let action = M.fromPure1 G." ++ name ++ "M (7 :: Int)",
     "    actual = M.eval1 action",
     "check \"retained RHS\" (M.value actual == 7)",
     "check \"retained RHS cost\" (M.toInteger (M.calcCost actual (M.fullDemand (M.value actual))) == 1)"]

mapped :: String -> String -> [String]
mapped dead live =
    ["run :: Int -> Int", "run n =", "  let",
     "{-# LINE 40 \"SharedSelection.hs\" #-}",
     "      unused = case Box " ++ dead ++ " of Box _ -> n",
     "{-# LINE 40 \"SharedSelection.hs\" #-}",
     "      usedxx = case Box " ++ live ++ " of Box _ -> n", "  in usedxx"]

deadMapped :: IO ()
deadMapped = workspace "deadMapped" $ \root token -> do
    output <- publish root ("DeadMapped" ++ token) pragmas (box ++ mapped "'x'" "(n)")
    file <- writeModule root "Provider" (provider [takeBaseName output])
    requireCompile root file
    observe root (unlines (take 3 observerHeader ++ ["import qualified " ++ takeBaseName output ++ " as G"]
        ++ drop 3 observerHeader ++ ["main :: IO ()", "main = check \"dead physical site\" 7 1 (M.fromPure1 G.runM (7 :: Int))"]))

deadGate :: IO ()
deadGate = workspace "deadGate" $ \root token -> do
    let name = "DeadGate" ++ token
        output = root </> "Rejected.hs"
    input <- writeModule root name (unlines (pragmas ++ ["module " ++ name ++ " where"] ++ box
        ++ ["run :: Int -> Int", "run n = let unused = (Box 'x', n, n) in n"]))
    result <- translateFile input output
    exists <- doesFileExist output
    unless (either ("unsupported" `isInfixOf`) (const False) result && not exists) $
        fail ("whole-module gate lost: " ++ show result)

clientContract :: IO ()
clientContract = workspace "clientContract" $ \root token -> do
    let name = "Polymorphic" ++ token
    output <- publish root name [] (box ++ ["wrap :: a -> Box a", "wrap x = Box x"])
    let conversionClient imports = unlines $
            ["module Conversion where", "import qualified " ++ name ++ " as S",
             "import qualified " ++ takeBaseName output ++ " as G", "import qualified Memorist.Memorist as M"]
            ++ imports ++ ["converted :: M.MemoristM (G.BoxT Char)", "converted = M.reprM (S.Box 'x')"]
    file <- writeModule root "Conversion" (conversionClient [])
    (status, detail) <- compile root file Nothing
    unless (status /= ExitSuccess && "M.Rep Char" `isInfixOf` detail) $
        fail ("future Char conversion unexpectedly compiled: " ++ detail)
    _ <- writeModule root "Provider" (provider [takeBaseName output])
    supplied <- writeModule root "Conversion" (conversionClient ["import Provider ()"])
    requireCompile root supplied
    observe root (unlines
        (["module Main (main) where", "import Control.Monad (unless)",
         "import qualified " ++ takeBaseName output ++ " as G", "import qualified " ++ name ++ " as S",
         "import qualified Memorist.Memorist as M", "import qualified Test.QuickCheck as QC",
         "represented :: G.BoxT Bool",
         "represented = M.value (M.eval1 (M.reprM (S.Box True) :: M.MemoristM (G.BoxT Bool)))",
         "main :: IO ()", "main = do",
         "  case M.value (M.eval1 (M.lazy (pure 'x') >>= G.wrapM)) of",
         "    G.BoxT field -> unless (M.tval field == 'x') (fail \"raw Char thunk\")",
         "  unless (M.fullDemand represented == G.BoxD (M.Need True)) (fail \"later Bool demand\")",
         "  generated <- QC.generate (G.genDemandBudget 8 represented)",
         "  unless (generated == G.BoxD M.Skip || generated == G.BoxD (M.Need True)) (fail \"later Bool generator\")"]
        ++ concat [["  scalar" ++ show index ++ " <- QC.generate (G.genDemandBudget 8 (" ++ value ++ " :: " ++ ty ++ "))",
                    "  unless (scalar" ++ show index ++ " == " ++ value ++ ") (fail " ++ show ("GeneratedDemand " ++ ty) ++ ")"]
                  | (index, (ty, value)) <- zip [0 :: Int ..]
                      [("Int", "7"), ("Integer", "7"), ("Bool", "True"),
                       ("Float", "7"), ("Double", "7"), ("()", "()")]]))
