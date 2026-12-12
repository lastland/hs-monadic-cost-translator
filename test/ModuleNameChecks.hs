-- | Preserve translation behavior when both public-seam filenames vary.
module ModuleNameChecks (checkModuleNames) where

import Control.Monad (forM_, unless, void)
import Cost.Translate (translateFile)
import Data.Char (isAlphaNum)
import GeneratedConstruction (checkGeneratedConstructionWithOrigin)
import GeneratedFunctions (checkTopLevelFunctions)
import GeneratedModules (writeModule)
import Paths_cost_translate (getDataFileName)
import ReferenceFailure (ExternalDiagnostic(..), checkProcessCrash, externalFailure)
import ReferenceRunner (ReferenceEnvironment, buildObserver, comparer, retainReferenceFailure)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName, takeDirectory, takeFileName)
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

checkModuleNames :: ReferenceEnvironment -> IO ()
checkModuleNames environment = forM_ ["identity", "source-map"] $ \label -> do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary (label ++ "-module-names-")
    putStrLn ("Module-name fixtures and logs: " ++ root)
    retainReferenceFailure root $ do
        let suffix = filter isAlphaNum (takeFileName root)
            sourceModule = "Input" ++ suffix
            outputModule = "Output" ++ suffix
            generated = root </> "generated"
            reference = root </> "reference"
            source = generated </> sourceModule ++ ".hs"
            output = generated </> outputModule ++ ".hs"
            copyRenamed = copyRenamedModules sourceModule outputModule
        forM_ [generated, reference] $ \sandbox -> do
            createDirectoryIfMissing True sandbox
            copyRenamed (label </> "Example.hs") (sandbox </> sourceModule ++ ".hs")
            copyRenamed (label </> "Case.hs") (sandbox </> "Case.hs")
        copyRenamed (label </> "Reference.hs") (reference </> outputModule ++ ".hs")
        result <- translateFile source output
        either (externalFailure TranslationDiagnostic (label ++ ": renamed-module translation failed:")) pure result
        checkTopLevelFunctions source output
        checkGeneratedConstructionWithOrigin [source] output
        actual <- buildObserver environment generated
        expected <- buildObserver environment reference
        (status, out, err) <- readProcessWithExitCode (comparer environment) [actual, expected] ""
        writeFile (root </> "comparison.log") (out ++ err)
        checkProcessCrash status (out ++ err)
        unless (status == ExitSuccess) $
            externalFailure ComparisonDiagnostic (label ++ ": renamed-module reference comparison failed") (out ++ err)
        putStr out
        putStrLn ("PASS: module-names / " ++ sourceModule ++ " -> " ++ outputModule ++
            " / compiled publication and independent value/cost reference")

-- Only fixture headers/imports change. The generated publication is compiled as
-- written by translateFile; the reference bodies and caller probes stay independent.
copyRenamedModules :: String -> String -> FilePath -> FilePath -> IO ()
copyRenamedModules sourceModule outputModule fixture destination = do
    source <- getDataFileName ("test" </> "cases" </> fixture)
    contents <- readFile source
    void (writeModule (takeDirectory destination) (takeBaseName destination)
        (unlines (map rename (lines contents))))
  where
    rename line = case words line of
        "module":name:rest -> unwords ("module":moduleName name:rest)
        "import":"qualified":name:rest -> unwords ("import":"qualified":moduleName name:rest)
        "import":name:rest -> unwords ("import":moduleName name:rest)
        _ -> line
    moduleName "Example" = sourceModule
    moduleName "Generated" = outputModule
    moduleName name = name
