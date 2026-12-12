module ObserverHarness
    ( forOptimizations, runObserver, observerHeader, writeObserverSupport ) where

import Control.Monad (forM)
import GeneratedModules (writeModule)
import Paths_cost_translate (getDataFileName)
import ReferenceFailure (ExternalDiagnostic(..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)

forOptimizations :: (String -> IO a) -> IO [a]
forOptimizations = forM ["-O0", "-O2"]

-- Suites retain their compiler flags, process diagnostics and log layout.
runObserver ::
    FilePath -> [String] ->
    (ExternalDiagnostic -> FilePath -> [String] -> IO String) -> IO String
runObserver executable arguments run = do
    createDirectoryIfMissing True (takeDirectory executable)
    _ <- run CompilationDiagnostic "ghc" (arguments ++ ["-o", executable])
    run ComparisonDiagnostic executable []

observerHeader :: [String] -> [String]
observerHeader imports =
    ["module Main where", "import qualified Memorist.Memorist as M"] ++ imports

-- The subprocesses, not the test executable, depend on the external runtime.
writeObserverSupport :: FilePath -> IO ()
writeObserverSupport root = do
    source <- getDataFileName ("test" </> "ObserverSupport.hs") >>= readFile
    _ <- writeModule root "ObserverSupport" source
    pure ()
