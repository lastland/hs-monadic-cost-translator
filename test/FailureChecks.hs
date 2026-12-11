-- | Public failure boundaries and source-entry costs, not exception-rendering costs.
module FailureChecks (checkFailures) where

import Control.Monad (forM_, unless, when)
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
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

checkFailures :: IO ()
checkFailures = do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary "failure-checks-"
    putStrLn ("Failure fixtures and logs: " ++ root)
    forM_ [("Plain", []),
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
    putStrLn
        "PASS: failures / 15 message boundaries, callable boundary, \
        \2 construction checks, 22 behavioral controls per literal mode at -O0/-O2"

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
        case result of
            Right () -> fail (label ++ ": unsupported failure was accepted")
            Left problem -> unless (any (atSite site) (lines problem)) $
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
