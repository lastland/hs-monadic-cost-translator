module Cost.Translate.Driver
    ( translateFile
    , generatedName
    ) where

import Control.Exception
    ( SomeAsyncException
    , SomeException
    , displayException
    , fromException
    , throwIO
    , try
    )
import Cost.Translate.Diagnostic (renderDiagnostic)
import Cost.Translate.Frontend (generate)
import Cost.Translate.Names (generatedName)
import Data.List (isInfixOf, isPrefixOf)
import GHC.Settings.Config (cProjectVersion)
import System.Directory (renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName, takeDirectory, (</>))
import System.IO.Temp (withTempDirectory)
import System.Process (readProcessWithExitCode)

translateFile :: FilePath -> FilePath -> IO (Either String ())
translateFile source output = do
    result <- try (generate source (takeBaseName output))
    case result of
        Left (e :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise -> failure ("source error: " ++ displayException e)
        Right (Left diagnostic, logText) ->
            failure (logText ++ renderDiagnostic diagnostic)
        Right (Right code, logText) -> do
            writeFile logPath logText
            withTempDirectory (takeDirectory output) ".cost-translate-" $
                publishCandidate source output code
    where
        logPath = output ++ ".log"
        failure message =
            writeFile logPath (message ++ "\n") >> pure (Left message)

publishCandidate ::
    FilePath -> FilePath -> String -> FilePath -> IO (Either String ())
publishCandidate source output code temp = do
    let candidate = temp </> takeBaseName output ++ ".hs"
    writeFile candidate code
    (status, out, err) <-
        readProcessWithExitCode
            "ghc"
            [ "-v0"
            , "-fno-code"
            , "-fforce-recomp"
            , "-i" ++ takeDirectory source
            , "-package"
            , "MemoristANT"
            , "-package"
            , "QuickCheck"
            , candidate
            ]
            ""
    let diagnostic = unlines [out, err]
    appendFile logPath diagnostic
    case status of
        ExitSuccess -> do
            renameFile candidate output
            appendFile
                logPath
                "Generated module typechecked; published output\n"
            pure (Right ())
        ExitFailure exitStatus -> do
            appendFile logPath ("Failed candidate:\n" ++ code)
            let category =
                    if exitStatus < 0 || exitStatus >= 128
                        then "setup error: generated module compiler crashed"
                        else failureCategory diagnostic
            appendFile logPath (category ++ "\n")
            pure (Left (category ++ "; see " ++ logPath))
    where
        logPath = output ++ ".log"

failureCategory :: String -> String
failureCategory diagnostic
    | isCompilerPanic diagnostic =
        "setup error: generated module compiler crashed"
    | any
        (`isInfixOf` diagnostic)
        [ "cannot satisfy -package"
        , "Could not find module"
        , "Could not load module"
        ] =
        "setup error: target modules are unavailable in GHC's environment"
    | otherwise = "generated-code type error"

isCompilerPanic :: String -> Bool
isCompilerPanic diagnostic =
    any (\line -> any (`isPrefixOf` line) headers) (lines diagnostic)
    where
        headers = ["ghc: panic!", "ghc-" ++ cProjectVersion ++ ": panic!"]
