-- | Public failure boundaries and source-entry costs, not exception-rendering costs.
module FailureChecks (checkFailures) where

import Control.Monad (forM, forM_, unless, when)
import Cost.Translate (translateFile)
import Data.List (findIndex, isInfixOf, isPrefixOf, tails)
import GeneratedConstruction (checkGeneratedConstruction)
import GeneratedModules (writeModule)
import ReferenceFailure
    ( ExternalDiagnostic(..), checkProcessCrash, externalFailure )
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, getTemporaryDirectory )
import System.Exit (ExitCode(..))
import System.FilePath ((</>), (<.>))
import System.IO.Error (tryIOError)
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

checkFailures :: IO ()
checkFailures = do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary "failure-checks-"
    putStrLn ("Failure fixtures and logs: " ++ root)
    problems <- fmap concat $ forM [("Plain", []),
            ("OverloadedStrings", ["{-# LANGUAGE OverloadedStrings #-}"])] $
        \(mode, pragmas) -> do
            let sandbox = root </> mode
            putStrLn ("Failure literal mode: " ++ mode)
            forM_ messageCases (checkRejected sandbox pragmas boundaryMessage)
            checkRejected sandbox pragmas callableMessage
                ("Callable", "FailureCallable",
                 ["failure :: String -> Int", "failure = P.error"], "failure = P.error")
            checkRuntime sandbox "Accepted"
                (\name -> pragmas ++ acceptedSource name) acceptedObserver
            checkRuntime sandbox "Shadow"
                (\name -> pragmas ++ shadowSource name) shadowObserver
            concat <$> forM discardedCases (\(expected, specimen) -> do
                result <- tryIOError (checkRejected sandbox pragmas expected specimen)
                case result of
                    Left problem -> do
                        putStrLn ("FAIL: " ++ show problem)
                        pure [mode ++ ": " ++ show problem]
                    Right () -> pure [])
    unless (null problems) (fail (unlines problems))
    checkRuntime root "SignedMatches" signedSource signedObserver
    checkRuntime root "SignedADTMatches" signedADTSource signedADTObserver
    putStrLn
        "PASS: failures / 15 message boundaries, callable boundary, \
        \17 discarded-argument boundaries, 2 construction checks, \
        \30 behavioral controls per literal mode at -O0/-O2"
    putStrLn "PASS: signed matches / shadowed captures, computed actions, thunk identity and costs at -O0/-O2"

boundaryMessage :: String
boundaryMessage =
    "error supports only directly applied string-literal messages"

callableMessage :: String
callableMessage =
    "function-valued result has no validated calling convention"

-- Label, actual source module, declarations, and the complete failure site's start.
type Rejected = (String, String, [String], String)

checkRejected :: FilePath -> [String] -> String -> Rejected -> IO ()
checkRejected root pragmas expected (label, name, declarations, marker) = do
    let sandbox = root </> label
        target = "Rejected" ++ label
        output = sandbox </> target <.> "hs"
        contents = unlines
            (pragmas ++ ["{-# LANGUAGE ScopedTypeVariables #-}", "module " ++ name ++ " where",
              "import Prelude", "import qualified Prelude as P"] ++ declarations)
        sentinel = "module " ++ target ++ " where\nsaved :: Int\nsaved = 917\n"
    createDirectoryIfMissing True sandbox
    source <- writeModule sandbox ("Input" ++ label) contents
    site <- sourceSite source contents marker
    runChecked CompilationDiagnostic sandbox "ghc"
        ["-fno-code", "-v0", "-XGHC2021", "-i", "-outputdir", sandbox, source]
    reject source output site
    published <- doesFileExist output
    when published (fail (label ++ ": rejected input published an output"))
    _ <- writeModule sandbox target sentinel
    reject source output site
    retained <- readFile output
    unless (retained == sentinel) $
        fail (label ++ ": rejected input replaced an existing output")
    putStrLn ("PASS: failure boundary / " ++ label ++ " / no publish or replace")
  where
    reject source output site = do
        result <- translateFile source output
        logText <- readFile (output ++ ".log")
        case result of
            Right () -> fail (label ++ ": unsupported failure was accepted")
            Left problem -> unless
                (any (atSite site) (lines problem) &&
                 not (any (`isInfixOf` (problem ++ logText))
                    ["setup error:", "generated-code type error", "Failed candidate:"])) $
                externalFailure TranslationDiagnostic
                    (label ++ ": missing source-located failure boundary") problem
    atSite site line =
        expected `isInfixOf` line &&
        any (`isPrefixOf` line)
            ["unsupported source: " ++ site ++ "-", "unsupported source: " ++ site ++ ":"]

sourceSite :: FilePath -> String -> String -> IO String
sourceSite source contents marker =
    case [(line, column + 1) | (line, text) <- zip [1 :: Int ..] (lines contents),
            Just column <- [findIndex (isPrefixOf marker) (tails text)]] of
        [(line, column)] ->
            pure (source ++ ":" ++ show line ++ ":" ++ show column)
        _ -> fail ("failure fixture needs one source-site marker: " ++ marker)

messageCases :: [Rejected]
messageCases =
    [ example "Variable" ["failure :: String -> Int",
        "failure message = error message"] "error message"
    , example "ArityZero" ["failure :: Int",
        "failure = error ['x']"] "error ['x']"
    , example "ArityTwo" ["failure :: String -> Bool -> Int",
        "failure message flag = error (if flag then message else [])"]
        "error (if"
    , example "ArityThree" ["failure :: Char -> Char -> Bool -> Int",
        "failure x y flag = error (if flag then [x,y] else [y,x])"] "error (if"
    , ("GivenNum", "Source.GivenNum",
        ["message :: forall a. P.Num a => a -> P.String",
         "message _ = ['q']",
         "failure :: forall a. P.Num a => a -> P.Int",
         "failure number = P.error (message (number :: a))"], "P.error (message")
    , example "LetMessage" ["failure :: Char -> Int",
        "failure c = error (let message = [c] in message)"] "error (let"
    , example "CaseMessage" ["failure :: Bool -> Int",
        "failure flag = error (case flag of True -> ['x']; False -> [])"]
        "error (case"
    , example "NestedError" ["failure :: Int",
        "failure = error (error \"nested\")"] "error (error"
    , example "BottomTail" ["failure :: Int",
        "failure = error ('x' : undefined)"] "error ('x'"
    , example "TypedMessage" ["failure :: Int",
        "failure = error (['x'] :: [Char])"] "error (["
    , example "ExtraArguments" ["failure :: String -> Int -> Bool -> Int",
        "failure message number flag = error message number flag"] "error message"
    , example "InfixMessage" ["failure :: String -> Int -> Int",
        "failure message number = message `P.error` number"] "message `P.error`"
    , example "QualifiedMessage" ["failure :: String -> Int",
        "failure message = Prelude.error message"] "Prelude.error message"
    , example "TopMessage" ["message :: String", "message = \"alias\"",
        "failure :: Int", "failure = error message"] "error message"
    , example "LocalMessage" ["failure :: Int -> Int",
        "failure _number = let message = \"alias\" in error message"] "error message"
    ]
  where
    example label declarations marker =
        (label, "Failure" ++ label, declarations, marker)

-- Six prefix sites cover every discarded position at arities one through three.
-- Infix and nested failures exercise the other entry paths without a cross product.
discardedCases :: [(String, Rejected)]
discardedCases = concatMap prefixCases
    [("Error", "error \"discarded\"", "P.error \"discarded\"",
        "(Prelude.error ((\"discarded\" :: String)))"),
     ("Undefined", "undefined", "P.undefined", "(Prelude.undefined)")] ++
    [ specimen "ErrorInfixTuple" "unsupported expression"
        "\"discarded\" `P.error` (False, 'x', 2 :: Int)" "(False, 'x'"
    , specimen "UndefinedInfixFirst" "unsupported expression"
        "(True, 'q', 3 :: Integer) `P.undefined` False" "(True, 'q'"
    , specimen "UndefinedInfixLast" "unsupported operator $"
        "True `Prelude.undefined` (id $ ('q' :: Char))" "id $"
    , specimen "ErrorNested" "unsupported expression"
        "error \"discarded\" (undefined (True, 'q', 1 :: Int))" "(True, 'q'"
    , specimen "UndefinedNested" "unsupported operator $"
        "undefined (error \"nested\" (id $ (Just True)))" "id $"
    ]
  where
    prefixCases (kind, plain, qualified, parenthesized) =
        [ specimen (kind ++ "TupleOne") "unsupported expression"
            (plain ++ " (1 :: Int, True, 'x')") "(1 :: Int, True"
        , specimen (kind ++ "LambdaTwoFirst") lambdaMessage
            (qualified ++ " ((\\x -> x) (1 :: Double)) False") "(\\x -> x) (1 :: Double)"
        , specimen (kind ++ "DollarTwoLast") "unsupported operator $"
            (parenthesized ++ " True (id $ (1 :: Float))") "id $"
        , specimen (kind ++ "TupleThreeFirst") "unsupported expression"
            (qualified ++ " (False, 'x', 2 :: Integer) True 'q'") "(False, 'x'"
        , specimen (kind ++ "LambdaThreeMiddle") lambdaMessage
            (parenthesized ++ " 'q' ((\\x -> x) [True]) (Just 'x')") "(\\x -> x) [True]"
        , specimen (kind ++ "DollarThreeLast") "unsupported operator $"
            (plain ++ " (Just True) [1 :: Int] (id $ (Just 'q'))") "id $"
        ]
    lambdaMessage =
        "function alias or computed function result has no validated calling convention"
    specimen label expected expression marker =
        (expected, ("Discarded" ++ label, "FailureDiscarded" ++ label,
            ["entry :: Int", "entry = " ++ expression], marker))

checkRuntime ::
    FilePath -> String -> (String -> [String]) ->
    (String -> String -> [String]) -> IO ()
checkRuntime root label sourceBody observerBody = do
    let sandbox = root </> label
        name = "Failure" ++ label
        target = "Cost" ++ label
        output = sandbox </> target <.> "hs"
    createDirectoryIfMissing True sandbox
    source <- writeModule sandbox name (unlines (sourceBody name))
    runChecked CompilationDiagnostic sandbox "ghc"
        ["-fno-code", "-v0", "-XGHC2021", "-i", "-outputdir", sandbox, source]
    translateFile source output >>=
        either (externalFailure TranslationDiagnostic (label ++ ": translation")) pure
    checkGeneratedConstruction output
    observer <- writeModule sandbox "Observer" (unlines (observerBody name target))
    forM_ [0 :: Int, 2] $ \optimization -> do
        let objects = sandbox </> ("O" ++ show optimization)
            executable = objects </> "observe"
        createDirectoryIfMissing True objects
        runChecked CompilationDiagnostic objects "ghc"
            ["--make", "-v0", "-Wall", "-Werror", "-Wno-name-shadowing",
             "-XGHC2021", "-dynamic", "-fforce-recomp", "-O" ++ show optimization,
             "-i", "-i" ++ sandbox, "-outputdir", objects,
             "-package", "MemoristANT", "-package", "QuickCheck",
             observer, "-o", executable]
        runChecked ComparisonDiagnostic objects executable []

runChecked ::
    ExternalDiagnostic -> FilePath -> FilePath -> [String] -> IO ()
runChecked origin root executable arguments = do
    (status, out, err) <- readProcessWithExitCode executable arguments ""
    let diagnostic = out ++ err
    case origin of
        CompilationDiagnostic -> writeFile (root </> "compile.log") diagnostic
        _ -> writeFile (root </> "observe.log") diagnostic
    checkProcessCrash status diagnostic
    unless (status == ExitSuccess) $
        externalFailure origin (root ++ ": failure-check process") diagnostic
    putStr out

acceptedSource :: String -> [String]
acceptedSource name =
    ["module " ++ name ++ " where", "import Prelude", "import qualified Prelude as P",
     "zero :: Int", "zero = error \"zero\"",
     "one :: Int -> Int",
     "one n = if n == 0 then P.error \"one\" else n",
     "two :: Int -> Bool -> Int",
     "two n b = if b then n else error (\"two\" :: String)",
     "three :: Int -> Bool -> Char -> Int",
     "three n b _c = if b then n else error ((\"three\"))",
     "overZero :: Int", "overZero = error \"over-zero\" (undefined :: Int)",
     "overTwo :: Int -> Bool -> Int",
     "overTwo _n _b = P.error \"over-two\" _n _b",
     "infixFailure :: Int -> Int", "infixFailure _n = \"infix\" `P.error` _n",
     "qualifiedError :: Int", "qualifiedError = Prelude.error \"qualified\"",
     "undefinedZero :: Int", "undefinedZero = undefined",
     "undefinedOne :: Int -> Int", "undefinedOne _n = P.undefined",
     "undefinedTwo :: Int -> Bool -> Int", "undefinedTwo _n _b = undefined",
     "undefinedThree :: Int -> Bool -> Char -> Int",
     "undefinedThree _n _b _c = P.undefined",
     "appliedUndefined :: Int",
     "appliedUndefined = P.undefined (error \"unused\" :: Int) (error \"unused\" :: Bool)",
     "qualifiedUndefined :: Int", "qualifiedUndefined = Prelude.undefined",
     "work :: Int -> Int", "work n = n + n + 1",
     "dropErrorOne :: Int -> Int",
     "dropErrorOne _n = error \"drop-one\" (work _n)",
     "dropErrorTwo :: Int -> Bool -> Int",
     "dropErrorTwo _n _b = (P.error (\"drop-two\" :: String)) [work _n, error \"unused\"] (Just _b)",
     "dropErrorThree :: Int -> Int",
     "dropErrorThree _n = Prelude.error \"drop-three\" (False, _n) (work (error \"unused\")) (undefined :: Char)",
     "dropErrorInfix :: Int -> Int",
     "dropErrorInfix _n = \"drop-infix\" `P.error` (work _n)",
     "dropUndefinedOne :: Int -> Int",
     "dropUndefinedOne _n = undefined (work _n)",
     "dropUndefinedTwo :: Int -> Int",
     "dropUndefinedTwo _n = (P.undefined) (work (error \"unused\")) (Just _n)",
     "dropUndefinedThree :: Int -> Int",
     "dropUndefinedThree _n = Prelude.undefined (Just _n) [error \"unused\" :: Double] (_n, undefined :: Bool)",
     "dropUndefinedInfix :: Int -> Int",
     "dropUndefinedInfix _n = (work _n) `Prelude.undefined` (Just (error \"unused\" :: Char))",
     "ignore :: Int -> Int", "ignore _n = 17",
     "skipError :: Int", "skipError = ignore (error \"unused\")",
     "skipUndefined :: Int", "skipUndefined = ignore undefined",
     "firstCell :: [Int] -> Int",
     "firstCell xs = case xs of { _ : _ -> 23; [] -> 0 }",
     "skipField :: Int", "skipField = firstCell [undefined :: Int]",
     "coldBranch :: Bool -> Int",
     "coldBranch b = if b then 31 else error \"cold\""]

observerHeader :: [String] -> String -> String -> [String]
observerHeader imports source target =
    ["module Main where",
     "import Control.Monad (unless)",
     "import qualified " ++ source ++ " as S",
     "import qualified " ++ target ++ " as G",
     "import qualified Memorist.Memorist as M"] ++ imports ++
    [
     "cost :: M.MemoristM Int -> Integer",
     "cost m = M.toInteger (M.calcCost (M.eval1 m) 0)",
     "check :: String -> Bool -> IO ()",
     "check label yes = unless yes (fail label)",
     "scalar :: String -> Int -> Int -> Integer -> M.MemoristM Int -> IO ()",
     "scalar label expected original ticks action = do",
     "  check label (original == expected && M.value (M.eval1 action) == expected)",
     "  check (label ++ \" ticks\") (cost action == ticks)",
     "  putStrLn (\"PASS: \" ++ label)"]

acceptedObserver :: String -> String -> [String]
acceptedObserver source target = observerHeader
    ["import Control.Exception (ErrorCall, displayException, evaluate, try)"]
    source target ++
    ["caught :: Int -> IO ErrorCall",
     "caught value = do",
     "  result <- try (evaluate value) :: IO (Either ErrorCall Int)",
     "  either pure (const (fail \"expected ErrorCall\")) result",
     "prefix :: Int -> Int -> IO String",
     "prefix n value = do",
     "  problem <- caught value",
     "  let text = take n (displayException problem)",
     "  _ <- evaluate (length text)",
     "  pure text",
     "failure :: String -> Int -> Integer -> M.MemoristM Int -> IO ()",
     "failure text original ticks action = do",
     "  before <- prefix (length text) original",
     "  after <- prefix (length text) (M.value (M.eval1 action))",
     "  check text (before == text && after == text && cost action == ticks)",
     "  putStrLn (\"PASS: literal \" ++ text)",
     "missing :: String -> Int -> Integer -> M.MemoristM Int -> IO ()",
     "missing label original ticks action = do",
     "  _ <- caught original",
     "  text <- prefix 16 (M.value (M.eval1 action))",
     "  check label (text == \"source undefined\" && cost action == ticks)",
     "  putStrLn (\"PASS: undefined \" ++ label)",
     "atThree :: (M.Th Int -> M.Th Bool -> M.Th Char -> M.MemoristM Int)",
     "        -> Int -> Bool -> Char -> M.MemoristM Int",
     "atThree f x y z = do",
     "  a <- M.lazy (pure x); b <- M.lazy (pure y); c <- M.lazy (pure z)",
     "  f a b c",
     "main :: IO ()", "main = do",
     "  failure \"zero\" S.zero 0 G.zeroM",
     "  failure \"one\" (S.one 0) 1 (M.fromPure1 G.oneM (0 :: Int))",
     "  failure \"two\" (S.two 0 False) 1 (M.fromPure2 G.twoM (0 :: Int) False)",
     "  failure \"three\" (S.three 0 False 'x') 1 (atThree G.threeM 0 False 'x')",
     "  failure \"over-zero\" S.overZero 0 G.overZeroM",
     "  failure \"over-two\" (S.overTwo undefined undefined) 1",
     "    (M.fromPure2 G.overTwoM (undefined :: Int) (undefined :: Bool))",
     "  failure \"infix\" (S.infixFailure undefined) 1",
     "    (M.fromPure1 G.infixFailureM (undefined :: Int))",
     "  failure \"qualified\" S.qualifiedError 0 G.qualifiedErrorM",
     "  missing \"arity-0\" S.undefinedZero 0 G.undefinedZeroM",
     "  missing \"arity-1\" (S.undefinedOne undefined) 1",
     "    (M.fromPure1 G.undefinedOneM (undefined :: Int))",
     "  missing \"arity-2\" (S.undefinedTwo undefined undefined) 1",
     "    (M.fromPure2 G.undefinedTwoM (undefined :: Int) (undefined :: Bool))",
     "  missing \"arity-3\" (S.undefinedThree undefined undefined undefined) 1",
     "    (atThree G.undefinedThreeM undefined undefined undefined)",
     "  missing \"applied\" S.appliedUndefined 0 G.appliedUndefinedM",
     "  missing \"qualified\" S.qualifiedUndefined 0 G.qualifiedUndefinedM",
     "  failure \"drop-one\" (S.dropErrorOne undefined) 1",
     "    (M.fromPure1 G.dropErrorOneM (undefined :: Int))",
     "  failure \"drop-two\" (S.dropErrorTwo undefined undefined) 1",
     "    (M.fromPure2 G.dropErrorTwoM (undefined :: Int) (undefined :: Bool))",
     "  failure \"drop-three\" (S.dropErrorThree undefined) 1",
     "    (M.fromPure1 G.dropErrorThreeM (undefined :: Int))",
     "  failure \"drop-infix\" (S.dropErrorInfix undefined) 1",
     "    (M.fromPure1 G.dropErrorInfixM (undefined :: Int))",
     "  missing \"drop-one\" (S.dropUndefinedOne undefined) 1",
     "    (M.fromPure1 G.dropUndefinedOneM (undefined :: Int))",
     "  missing \"drop-two\" (S.dropUndefinedTwo undefined) 1",
     "    (M.fromPure1 G.dropUndefinedTwoM (undefined :: Int))",
     "  missing \"drop-three\" (S.dropUndefinedThree undefined) 1",
     "    (M.fromPure1 G.dropUndefinedThreeM (undefined :: Int))",
     "  missing \"drop-infix\" (S.dropUndefinedInfix undefined) 1",
     "    (M.fromPure1 G.dropUndefinedInfixM (undefined :: Int))",
     "  scalar \"skipped error\" 17 S.skipError 1 G.skipErrorM",
     "  scalar \"skipped undefined\" 17 S.skipUndefined 1 G.skipUndefinedM",
     "  scalar \"skipped field\" 23 S.skipField 1 G.skipFieldM",
     "  scalar \"cold branch\" 31 (S.coldBranch True) 1",
     "    (M.fromPure1 G.coldBranchM True)"]

shadowSource :: String -> [String]
shadowSource name =
    ["module " ++ name ++ " where", "import Prelude hiding (error, undefined)",
     "error :: Int -> Int", "error n = n + 1",
     "undefined :: Int", "undefined = 9",
     "usesError :: Int -> Int", "usesError n = error n",
     "usesUndefined :: Int", "usesUndefined = undefined",
     "localError :: Int -> Int",
     "localError n = let error x = x * 2 in error n",
     "localUndefined :: Int -> Int",
     "localUndefined n = let undefined = n + 3 in undefined"]

shadowObserver :: String -> String -> [String]
shadowObserver source target =
    observerHeader [] source target ++
    ["main :: IO ()", "main = do",
     "  scalar \"home error\" 5 (S.usesError 4) 2",
     "    (M.fromPure1 G.usesErrorM (4 :: Int))",
     "  scalar \"home undefined\" 9 S.usesUndefined 0 G.usesUndefinedM",
     "  scalar \"local error\" 8 (S.localError 4) 2",
     "    (M.fromPure1 G.localErrorM (4 :: Int))",
     "  scalar \"local undefined\" 7 (S.localUndefined 4) 1",
     "    (M.fromPure1 G.localUndefinedM (4 :: Int))"]

signedSource :: String -> [String]
signedSource name =
    ["{-# LANGUAGE ScopedTypeVariables #-}",
     "module " ++ name ++ " where",
     "ignore :: a -> Int", "ignore _unused = 7",
     "work :: Num a => a -> a", "work arg0 = arg0 + 1",
     "caseCaptured :: forall a b. a -> b -> Int",
     "caseCaptured caseThunk0 guardThunk0 = case (caseThunk0 :: a) of",
     "  saved -> case (guardThunk0 :: b) of",
     "    stamped -> let { caseThunk0Action :: forall a b. a -> b -> Int;",
     "                     caseThunk0Action _first _second = ignore saved + ignore stamped }",
     "               in caseThunk0Action True 'q'",
     "guardCaptured :: forall a b. a -> b -> Int",
     "guardCaptured caseThunk0' guardThunk0'",
     "  | saved <- (caseThunk0' :: a), stamped <- (guardThunk0' :: b) =",
     "      let { guardThunk0Action :: forall a b. a -> b -> Int;",
     "            guardThunk0Action _first _second = ignore saved + ignore stamped }",
     "      in guardThunk0Action True 'q'",
     "caseComputed :: forall a. (Num a, Eq a) => a -> Int",
     "caseComputed x = case ((work x) :: a) of",
     "  saved -> let { inner :: forall a. a -> Int;",
     "                 inner _unused = if saved == saved then 17 else 19 } in inner True",
     "guardComputed :: forall a. (Num a, Eq a) => a -> Int",
     "guardComputed x | saved <- ((work x) :: a) =",
     "  let { inner :: forall a. a -> Int;",
     "        inner _unused = if saved == saved then 17 else 19 } in inner True",
     "nestedComputed :: forall a b. (Num a, Eq a) => a -> b -> Int",
     "nestedComputed x marker = case (work x :: a) of",
     "  saved | stamped <- (marker :: b) ->",
     "    let { inner :: forall a b. a -> b -> Int;",
     "          inner _first _second = if saved == saved then ignore stamped else 0 }",
     "    in inner True 'q'",
     "caseShared :: forall a. a -> (a, a)",
     "caseShared x = case (x :: a) of { saved -> (saved, saved) }",
     "guardShared :: forall a. a -> (a, a)",
     "guardShared x | saved <- (x :: a) = (saved, saved)",
     "caseBuilt :: Int -> (Int, Int)",
     "caseBuilt x = case (work x :: Int) of { saved -> (saved, saved) }",
     "guardBuilt :: Int -> (Int, Int)",
     "guardBuilt x | saved <- (work x :: Int) = (saved, saved)"]

signedObserver :: String -> String -> [String]
signedObserver source target = observerHeader
    ["import qualified Memorist.Data.List as L"] source target ++ directObserver ++
    ["readPair :: Bool -> M.PairT Int Int -> M.MemoristM Int",
     "readPair twice (M.PairT left right) = do",
     "  first <- M.force left",
     "  if twice then M.force right else pure first",
     "pair :: String -> (Int, Int) -> Integer -> Integer",
     "     -> M.MemoristM (M.PairT Int Int) -> IO ()",
     "pair label original entryTicks forcedTicks action = do",
     "  let M.PairT left right = M.value (M.eval1 action)",
     "  check (label ++ \" value\") (M.abstract (M.value (M.eval1 action)) == original)",
     "  check (label ++ \" shared\") (M.tname left == M.tname right)",
     "  check (label ++ \" entry\") (cost (action >> pure 0) == entryTicks)",
     "  check (label ++ \" once\") (cost (action >>= readPair False) == forcedTicks)",
     "  check (label ++ \" twice\") (cost (action >>= readPair True) == forcedTicks)",
     "  putStrLn (\"PASS: \" ++ label)",
     "reused :: (M.Th Int -> M.MemoristM (M.PairT Int Int)) -> M.MemoristM Bool",
     "reused call = do",
     "  input <- M.lazy (M.tick >> pure 9)",
     "  M.PairT left right <- call input",
     "  pure (M.tname input == M.tname left && M.tname input == M.tname right)",
     "costed :: (M.Th Int -> M.MemoristM (M.PairT Int Int))",
     "       -> M.MemoristM (M.PairT Int Int)",
     "costed call = M.lazy (M.tick >> pure 9) >>= call",
     "main :: IO ()", "main = do"] ++
    concat
        [ ["  scalar " ++ show (form ++ " captures " ++ label) ++ " 14",
           "    (S." ++ form ++ "Captured (undefined :: " ++ first ++ ") (undefined :: " ++ second ++ ")) 4",
           "    (atTwo G." ++ form ++ "CapturedM (undefined :: " ++ firstRep ++ ") (undefined :: " ++ secondRep ++ "))"]
        | form <- ["case", "guard"]
        , (label, first, second, firstRep, secondRep) <-
            [("double/maybe", "Double", "Maybe Char", "Double", "M.MaybeT Char"),
             ("float/maybe", "Float", "Maybe Bool", "Float", "M.MaybeT Bool"),
             ("char/bool", "Char", "Bool", "Char", "Bool"),
             ("pair/list", "(Int, Bool)", "[Char]", "M.PairT Int Bool", "L.ListT Char")]
        ] ++
    concat
        [ ["  scalar " ++ show (form ++ " computed " ++ ty) ++ " 17",
           "    (S." ++ form ++ "Computed (3 :: " ++ ty ++ ")) 3",
           "    (M.fromPure1 G." ++ form ++ "ComputedM (3 :: " ++ ty ++ "))"]
        | form <- ["case", "guard"], ty <- ["Double", "Float", "Integer"]
        ] ++
    ["  scalar \"nested computed captures\" 7",
     "    (S.nestedComputed (3 :: Double) (undefined :: Maybe Char)) 4",
     "    (atTwo G.nestedComputedM (3 :: Double) (undefined :: M.MaybeT Char))"] ++
    concat
        [ ["  check " ++ show (form ++ " reuses input identity") ++
            " (M.value (M.eval1 (reused G." ++ form ++ "SharedM)))",
           "  pair " ++ show (form ++ " shared force once") ++
            " (S." ++ form ++ "Shared 9) 1 2 (costed G." ++ form ++ "SharedM)",
           "  pair " ++ show (form ++ " computed force once") ++
            " (S." ++ form ++ "Built 9) 1 2 (M.fromPure1 G." ++ form ++ "BuiltM (9 :: Int))"]
        | form <- ["case", "guard"]
        ]

signedADTSource :: String -> [String]
signedADTSource name =
    ["{-# LANGUAGE ScopedTypeVariables #-}",
     "module " ++ name ++ " where",
     "data Packet a = Packet a",
     "data Token = Token Bool",
     "ignore :: a -> Int", "ignore _unused = 7",
     "packet :: a -> Packet a", "packet x = Packet x",
     "caseCaptured :: forall a b. a -> b -> Int",
     "caseCaptured x marker = case (x :: a) of",
     "  saved -> case (marker :: b) of",
     "    stamped -> let { inner :: forall a b. a -> b -> Int;",
     "                     inner _first _second = ignore saved + ignore stamped }",
     "               in inner True 'q'",
     "guardCaptured :: forall a b. a -> b -> Int",
     "guardCaptured x marker | saved <- (x :: a), stamped <- (marker :: b) =",
     "  let { inner :: forall a b. a -> b -> Int;",
     "        inner _first _second = ignore saved + ignore stamped } in inner True 'q'",
     "caseComputed :: forall a b. a -> b -> Int",
     "caseComputed x marker = case (packet x :: Packet a) of",
     "  saved -> case (marker :: b) of",
     "    stamped -> let { inner :: forall a b. a -> b -> Int;",
     "                     inner _first _second = case saved of { Packet _ -> ignore stamped + 29 } }",
     "               in inner True 'q'",
     "guardComputed :: forall a b. a -> b -> Int",
     "guardComputed x marker | saved <- (packet x :: Packet a), stamped <- (marker :: b) =",
     "  let { inner :: forall a b. a -> b -> Int;",
     "        inner _first _second = case saved of { Packet _ -> ignore stamped + 29 } }",
     "  in inner True 'q'"]

signedADTObserver :: String -> String -> [String]
signedADTObserver source target = observerHeader [] source target ++ directObserver ++
    ["main :: IO ()", "main = do"] ++
    concat
        [ ["  scalar " ++ show (form ++ " ADT captures " ++ first) ++ " 14",
           "    (S." ++ form ++ "Captured (undefined :: " ++ first ++ ") (undefined :: " ++ second ++ ")) 4",
           "    (atTwo G." ++ form ++ "CapturedM (undefined :: " ++ firstRep ++ ") (undefined :: " ++ secondRep ++ "))"]
        | form <- ["case", "guard"]
        , (first, second, firstRep, secondRep) <-
            [("S.Packet Char", "S.Token", "G.PacketT Char", "G.TokenT"),
             ("S.Token", "S.Packet Bool", "G.TokenT", "G.PacketT Bool")]
        ] ++
    concat
        [ ["  scalar " ++ show (form ++ " computed ADT " ++ ty) ++ " 36",
           "    (S." ++ form ++ "Computed (undefined :: " ++ ty ++ ") (undefined :: S.Token)) 4",
           "    (atTwo G." ++ form ++ "ComputedM (undefined :: " ++ ty ++ ") (undefined :: G.TokenT))"]
        | form <- ["case", "guard"], ty <- ["Char", "Bool"]
        ]

directObserver :: [String]
directObserver =
    ["atTwo :: (M.Th a -> M.Th b -> M.MemoristM c) -> a -> b -> M.MemoristM c",
     "atTwo call x y = do",
     "  left <- M.lazy (pure x); right <- M.lazy (pure y)",
     "  call left right"]
