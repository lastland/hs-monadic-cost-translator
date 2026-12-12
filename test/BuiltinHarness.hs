module BuiltinHarness
    ( checks, workspace, publish, compile, requireCompile, observe, surface
    , provider, observerHeader
    ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless)
import Data.Char (isAlphaNum)
import GeneratedModules (writeModule)
import GHC qualified as H
import GHC.Driver.Backend (noBackend)
import GHC.Paths (libdir)
import GHC.Types.Name (getOccString)
import ObserverHarness (forOptimizations, runObserver, writeObserverSupport)
import ObserverHarness qualified as Observer
import ReferenceFailure
    ( ExternalDiagnostic(..), translatePublic, checkProcessCrash, externalFailure
    , readLoggedProcess, requireProcessSuccess )
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName, takeFileName)
import System.IO.Temp (createTempDirectory)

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
    translatePublic "builtin translation" source output >>=
        either (externalFailure TranslationDiagnostic name) pure
    pure output

compile :: FilePath -> FilePath -> IO (ExitCode, String)
compile root file = do
    let target = root </> "check"
    createDirectoryIfMissing True target
    compileArguments root (compilerArgs root target ++ ["-fno-code", file])

compilerArgs :: FilePath -> FilePath -> [String]
compilerArgs root target =
    ["--make", "-v0", "-fforce-recomp", "-Wall", "-Werror",
     "-Wno-name-shadowing", "-i", "-i" ++ root,
     "-package", "MemoristANT", "-package", "QuickCheck", "-outputdir", target]

compileArguments :: FilePath -> [String] -> IO (ExitCode, String)
compileArguments root args = do
    (status, out, err) <- readLoggedProcess ("builtin compilation in " ++ root)
        (root </> "compile.log") "ghc" args
    checkProcessCrash status (out ++ "\n" ++ err)
    pure (status, out ++ err)

requireCompile :: FilePath -> FilePath -> IO ()
requireCompile root file = do
    (status, detail) <- compile root file
    unless (status == ExitSuccess) $
        externalFailure CompilationDiagnostic "builtin compilation failed" detail

observe :: FilePath -> String -> IO ()
observe root contents = do
    writeObserverSupport root
    file <- writeModule root "Observe" contents
    _ <- forOptimizations $ \optimization -> do
        let target = root </> drop 1 optimization
            executable = target </> "observe"
            run CompilationDiagnostic _ args = do
                (compiled, detail) <- compileArguments root args
                unless (compiled == ExitSuccess) $
                    externalFailure CompilationDiagnostic "builtin observer compilation failed" detail
                pure ""
            run origin program args = do
                appendFile (root </> "observe.log") (drop 2 optimization ++ "\n")
                result <- readLoggedProcess ("builtin observer in " ++ root) (root </> "observe.log")
                    program args
                requireProcessSuccess origin ("builtin observer failed in " ++ root) result
        runObserver executable (compilerArgs root target ++ ["-dynamic", optimization, file]) run
    pure ()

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

observerHeader :: [String] -> [String]
observerHeader imports = Observer.observerHeader
    (["import Control.Monad (unless)", "import ObserverSupport (valueAndCost)"] ++ imports) ++
    ["check :: (Eq a, Show a, M.Demand a) => String -> a -> Integer -> M.MemoristM a -> IO ()",
     "check label expected ticks action = do",
     "  let (actual, cost) = valueAndCost action",
     "  unless (actual == expected && cost == ticks) (fail (label ++ show (actual, expected, cost, ticks)))"]
