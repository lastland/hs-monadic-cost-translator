module BuiltinHarness
    ( checks, workspace, publish, compile, requireCompile, observe, surface
    , provider, observerHeader
    ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless)
import Cost.Translate (translateFile)
import Data.Char (isAlphaNum)
import GeneratedModules (writeModule)
import GHC qualified as H
import GHC.Driver.Backend (noBackend)
import GHC.Paths (libdir)
import GHC.Types.Name (getOccString)
import ReferenceFailure
    ( ExternalDiagnostic(..), checkProcessCrash, externalFailure, fatalSetupFailure )
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName, takeFileName)
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

checks :: String -> [(String, IO ())] -> IO ()
checks group actions = do
    results <- forM actions $ \(label, action) -> do
        result <- try action :: IO (Either IOException ())
        case result of
            Right () -> putStrLn ("PASS: " ++ group ++ " / " ++ label) >> pure True
            Left problem -> putStrLn ("FAIL: " ++ group ++ " / " ++ label ++ ": " ++ show problem) >> pure False
    unless (and results) (fail (group ++ " checks failed"))

workspace :: String -> (FilePath -> String -> IO ()) -> IO ()
workspace label action = do
    root <- getTemporaryDirectory >>= \tmp -> createTempDirectory tmp ("builtins-" ++ label ++ "-")
    putStrLn ("Builtin fixtures and logs: " ++ root)
    action root (filter isAlphaNum (takeFileName root))

publish :: FilePath -> String -> [String] -> [String] -> IO FilePath
publish root name pragmas body = do
    source <- writeModule root name (unlines (pragmas ++ ["module " ++ name ++ " where"] ++ body))
    let output = root </> ("Output" ++ name ++ ".hs")
    bounded "builtin translation" (translateFile source output) >>=
        either (externalFailure TranslationDiagnostic name) pure
    pure output

compile :: FilePath -> FilePath -> Maybe Int -> IO (ExitCode, String)
compile root file optimization = do
    let target = root </> maybe "check" (("O" ++) . show) optimization
        flags = maybe ["-fno-code"] (\level -> ["-dynamic", "-O" ++ show level, "-o", target </> "observe"]) optimization
        args = ["--make", "-v0", "-fforce-recomp", "-Wall", "-Werror",
                "-Wno-name-shadowing", "-i", "-i" ++ root,
                "-package", "MemoristANT", "-package", "QuickCheck", "-outputdir", target] ++ flags ++ [file]
    createDirectoryIfMissing True target
    (status, out, err) <- bounded "builtin compilation" (readProcessWithExitCode "ghc" args "")
    appendFile (root </> "compile.log") (unlines [unwords ("ghc":args), show status, out, err])
    checkProcessCrash status (out ++ err)
    pure (status, out ++ err)

requireCompile :: FilePath -> FilePath -> IO ()
requireCompile root file = do
    (status, detail) <- compile root file Nothing
    unless (status == ExitSuccess) $
        externalFailure CompilationDiagnostic "builtin compilation failed" detail

observe :: FilePath -> String -> IO ()
observe root contents = do
    file <- writeModule root "Observe" contents
    forM_ [0, 2] $ \level -> do
        (compiled, detail) <- compile root file (Just level)
        unless (compiled == ExitSuccess) $
            externalFailure CompilationDiagnostic "builtin observer compilation failed" detail
        (status, out, err) <- bounded "builtin observer" $
            readProcessWithExitCode (root </> ("O" ++ show level) </> "observe") [] ""
        appendFile (root </> "observe.log") (unlines [show level, show status, out, err])
        checkProcessCrash status (out ++ err)
        unless (status == ExitSuccess) $
            externalFailure ComparisonDiagnostic "builtin observer failed" (out ++ err)

bounded :: String -> IO a -> IO a
bounded label action = do
    result <- timeout (120 * 1000000) action
    maybe (fatalSetupFailure (label ++ " timed out")) pure result

surface :: FilePath -> FilePath -> IO ([String], [String])
surface root file = H.runGhc (Just libdir) $ do
    flags <- H.getSessionDynFlags
    _ <- H.setSessionDynFlags flags { H.backend = noBackend, H.ghcLink = H.NoLink, H.importPaths = [root] }
    target <- H.guessTarget file Nothing Nothing
    H.setTargets [target]
    status <- H.load H.LoadAllTargets
    case status of
        H.Failed -> fail "cannot inspect published module"
        H.Succeeded -> pure ()
    summary <- H.getModSummary (H.mkModuleName (takeBaseName file))
    parsed <- H.parseModule summary
    info <- H.getModuleInfo (H.ms_mod summary)
    names <- maybe (fail "missing published module info") (pure . map getOccString . H.modInfoExports) info
    pure (names, [H.moduleNameString (H.unLoc (H.ideclName (H.unLoc declaration)))
                 | declaration <- H.hsmodImports (H.unLoc (H.pm_parsed_source parsed))])

provider :: [String] -> String
provider imports = unlines $
    ["{-# LANGUAGE TypeFamilies #-}", "{-# OPTIONS_GHC -Wno-orphans #-}", "module Provider where",
     "import qualified Memorist.Memorist as M"]
    ++ ["import " ++ name ++ " ()" | name <- imports]
    ++ ["instance M.Repr Char where", "  type Rep Char = Char", "  reprM = pure", "  abstract = id",
        "instance M.Demand Char where", "  type Dem Char = Char", "  fullDemand = id",
        "instance M.LBoundDemand Char where", "  minDemand = id",
        "instance M.DemandArb Char where", "  arbDemandFrom = pure",
        "explicitProvider :: M.MemoristM Char", "explicitProvider = M.reprM 'x'"]

observerHeader :: [String]
observerHeader =
    ["module Main (main) where", "import Control.Monad (unless)",
     "import qualified Memorist.Memorist as M",
     "check :: (Eq a, Show a, M.Demand a) => String -> a -> Integer -> M.MemoristM a -> IO ()",
     "check label expected ticks action = do",
     "  let result = M.eval1 action",
     "      actual = M.value result",
     "      cost = M.toInteger (M.calcCost result (M.fullDemand actual))",
     "  unless (actual == expected && cost == ticks) (fail (label ++ show (actual, expected, cost, ticks)))"]
