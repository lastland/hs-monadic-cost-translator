module GrammarPropertyRunner (runProperties, runRejectionMatrix) where

import Control.Exception (IOException, catch, displayException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Cost.Translate (translateFile)
import Data.Char (isDigit)
import Data.IORef (newIORef, atomicModifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf, stripPrefix)
import GeneratedModules (writeModule)
import GrammarPropertyCaller (caller)
import GrammarPropertyScalars (scalarSource)
import GrammarPropertySyntax
import ReferenceFailure
    ( FatalSetupFailure, ExternalDiagnostic(..), checkProcessCrash, externalFailure, fatalSetupFailure )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeFileName)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.QuickCheck hiding (label)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

-- Ready to call from the test suite with a fresh artifact directory and its
-- existing compiler/package environment.
runProperties :: FilePath -> Policy -> Int -> Int -> Int -> Int -> IO Bool
runProperties root policy seed count depth shrinks = do
    unless (count > 0 && depth >= 0 && shrinks >= 0) (fail "invalid replay bounds")
    case policy of
        RejectValues forms diagnostic ->
            unless (not (null forms) && not (null diagnostic)) (fail "empty rejection policy")
        CoreOnly -> pure ()
    putStrLn ("REPLAY seed=" ++ show seed ++ " size=" ++ show depth ++ " cases=" ++
        show count ++ " maxShrinks=" ++ show shrinks ++ " policy=" ++ show policy)
    counter <- newIORef (0 :: Int)
    -- QuickCheck catches property exceptions; rethrow fatal setup outside it.
    fatal <- newIORef Nothing
    let recordFatal problem = do
            writeIORef fatal (Just (problem :: FatalSetupFailure))
            throwIO problem
    result <- quickCheckWithResult stdArgs
        { replay = Just (mkQCGen seed, depth), maxSuccess = count
        , maxSize = depth, maxShrinks = shrinks, chatty = True
        } $ forAllShrinkShow (genSpec policy depth) shrinkSpec (program False) $ \spec ->
            tabulate "observed grammar choices" (features spec) $ ioProperty $ do
                readIORef fatal >>= mapM_ throwIO
                index <- atomicModifyIORef' counter (\n -> (n + 1, n))
                let dir = root </> ("case-" ++ show index)
                outcome <- try (checkSpec dir policy spec `catch` recordFatal) :: IO (Either IOException ())
                pure $ case outcome of
                    Right () -> property True
                    Left err -> counterexample
                        ("seed=" ++ show seed ++ " artifacts=" ++ dir ++ "\n" ++
                         displayException err ++ "\nALPHA SOURCE:\n" ++ program True spec) False
    readIORef fatal >>= mapM_ throwIO
    pure (isSuccess result)

-- The diagnostic gate is a complete category/placement matrix, rather than a
-- lucky random sample, and requires the exact source-located rejection.
runRejectionMatrix :: FilePath -> String -> Int -> IO ()
runRejectionMatrix root diagnostic seed = do
    when (null diagnostic) (fail "empty rejection diagnostic")
    results <- forM [(form, place) | form <- [minBound .. maxBound], place <- [InLet, InWhere]] $
        \(form, place) -> do
            let policy = RejectValues [form] diagnostic
                spec = (unGen (genSpec policy 1) (mkQCGen seed) 1) { placement = place }
                dir = root </> (show form ++ "-" ++ show place)
            outcome <- try (checkSpec dir policy spec) :: IO (Either IOException ())
            case outcome of
                Right () -> putStrLn ("PASS rejection " ++ show (form, place)) >> pure True
                Left err -> do
                    putStrLn ("FAIL rejection seed=" ++ show seed ++ " " ++ show (form, place) ++
                        "\n" ++ displayException err ++ "\n" ++ program False spec ++
                        "\nALPHA SOURCE:\n" ++ program True spec)
                    pure False
    unless (and results) (fail "Option 4A rejection matrix failed; see retained cases")

checkSpec :: FilePath -> Policy -> Spec -> IO ()
checkSpec dir policy spec = do
    createDirectoryIfMissing True dir
    putStrLn ("CHECK " ++ takeFileName dir ++ " " ++ show (features spec))
    writeFile (dir </> "spec.log") (show spec ++ "\n")
    -- Retain both sources even if the first translation fails.
    forM_ [False, True] $ \alpha -> do
        _ <- writeModule dir (moduleName (names alpha spec)) (program alpha spec)
        pure ()
    forM_ [False, True] $ \alpha -> do
        let ns = names alpha spec
            pureFile = dir </> moduleName ns ++ ".hs"
            target = dir </> generatedModule ns ++ ".hs"
        run dir "pure-fno-code" (compilerArgs dir ++ ["-fno-code", pureFile])
        appendFile (dir </> "commands.log") ("translateFile " ++ show pureFile ++ " " ++
            show target ++ "\n")
        result <- bounded ("translateFile " ++ pureFile ++ " " ++ target) (translateFile pureFile target)
        appendFile (dir </> "commands.log") (show result ++ "\n")
        case result of
            Left diagnostic -> do
                logExists <- doesFileExist (target ++ ".log")
                compilerLog <- if logExists then readFile (target ++ ".log") else pure ""
                let detail = diagnostic ++ "\n" ++ compilerLog
                    context = "Full diagnostic: " ++ target ++ ".log"
                case policy of
                    RejectValues _ expected -> do
                        published <- doesFileExist target
                        unless (sourceDiagnostic pureFile expected diagnostic && not published &&
                                not (any (`isInfixOf` detail)
                                    ["generated-code type error", "Failed candidate:", "setup error:"])) $
                            externalFailure TranslationDiagnostic ("wrong rejection; " ++ context) detail
                    CoreOnly -> externalFailure TranslationDiagnostic ("translation; " ++ context) detail
            Right () -> case policy of
                RejectValues{} -> fail "expected source-located rejection, translation succeeded"
                CoreOnly -> pure ()
    case policy of
        RejectValues{} -> pure ()
        CoreOnly -> do
            observations <- forM [(alpha, optimization) | alpha <- [False, True], optimization <- ["-O0", "-O2"]] $
                \(alpha, optimization) -> do
                    let leaf = (if alpha then "alpha" else "original") ++ optimization
                        build = dir </> leaf
                        binary = build </> "client"
                    createDirectoryIfMissing True build
                    mainFile <- writeModule build "Client" (caller alpha spec)
                    let args = compilerArgs build ++ ["-i" ++ dir, "-package", "MemoristANT",
                            "-package", "QuickCheck", optimization, mainFile]
                    run build "client-fno-code" (args ++ ["-fno-code"])
                    run build "client-build" (args ++ ["-dynamic", "-o", binary])
                    appendFile (build </> "commands.log") ("$ " ++ binary ++ "\n")
                    (status, out, err) <- bounded ("client " ++ binary) (readProcessWithExitCode binary [] "")
                    appendFile (build </> "commands.log") (show status ++ "\n" ++ out ++ err ++ "\n")
                    writeFile (build </> "observations.log") out
                    checkProcessCrash status (out ++ err)
                    unless (status == ExitSuccess) $
                        externalFailure ComparisonDiagnostic ("client " ++ binary ++ ": " ++ show status) (out ++ err)
                    putStrLn ("RUNTIME " ++ leaf ++ " observations=" ++ show (length (lines out)))
                    pure out
            case observations of
                expected:rest -> do
                    unless (all (== expected) rest) $
                        fail "alpha-renaming or -O0/-O2 changed values, ticks or the identity equivalence relation"
                    putStr expected
                [] -> fail "no runtime observations"

program :: Bool -> Spec -> String
program alpha spec = source alpha spec ++ case localValue spec of
    Nothing -> scalarSource alpha spec
    Just _ -> ""

sourceDiagnostic :: FilePath -> String -> String -> Bool
sourceDiagnostic file expected diagnostic = any located (lines diagnostic)
  where
    located line = case stripPrefix ("unsupported source: " ++ file ++ ":") line of
        Just location -> case span isDigit location of
            (row, ':':column) | not (null row) -> case span isDigit column of
                (first, suffix) | not (null first) -> case suffix of
                    '-':range -> case span isDigit range of
                        (lastColumn, message) -> not (null lastColumn) && message == ": " ++ expected
                    message -> message == ": " ++ expected
                _ -> False
            _ -> False
        Nothing -> False

compilerArgs :: FilePath -> [String]
compilerArgs dir = ["-v0", "-fforce-recomp", "-hide-all-packages", "-package", "base",
    "-i", "-i" ++ dir, "-outputdir", dir]

run :: FilePath -> String -> [String] -> IO ()
run dir label args = do
    appendFile (dir </> "commands.log") ("$ ghc " ++ unwords args ++ "\n")
    (status, out, err) <- bounded (label ++ " in " ++ dir) (readProcessWithExitCode "ghc" args "")
    appendFile (dir </> "commands.log") (show status ++ "\n" ++ out ++ err ++ "\n")
    checkProcessCrash status (out ++ err)
    unless (status == ExitSuccess) $
        externalFailure CompilationDiagnostic (label ++ " in " ++ dir ++ ": " ++ show status) (out ++ err)

bounded :: String -> IO a -> IO a
bounded label action = timeout (120 * 1000000) action >>= maybe (fatalSetupFailure (label ++ " timed out")) pure
