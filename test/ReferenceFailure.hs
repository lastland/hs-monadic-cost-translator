-- | Fatal setup failures are distinct from ordinary rejected reference cases.
-- Only this adapter interprets unavoidable diagnostics from external boundaries.
module ReferenceFailure
    ( FatalSetupFailure(..), fatalSetupFailure
    , ExternalDiagnostic(..), externalFailure
    , bounded, translatePublic, translatePublicLogged
    , checkProcessCrash, sourceDiagnostic, noSetupOrCandidateFailure
    , readLoggedProcess, requireProcessSuccess
    ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless)
import Cost.Translate (translateFile)
import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import GHC.Settings.Config (cProjectVersion)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

newtype FatalSetupFailure = FatalSetupFailure String

instance Show FatalSetupFailure where
    show (FatalSetupFailure message) = "reference setup error: " ++ message

instance Exception FatalSetupFailure

fatalSetupFailure :: String -> IO a
fatalSetupFailure = throwIO . FatalSetupFailure

bounded :: String -> IO a -> IO a
bounded label action = do
    result <- timeout (120 * 1000000) action
    maybe (fatalSetupFailure (label ++ " timed out")) pure result

-- Rejection tests need the public diagnostic, but must not accept setup failures.
translatePublic :: String -> FilePath -> FilePath -> IO (Either String ())
translatePublic context source output =
    translatePublicLogged context source output (const (pure ()))

translatePublicLogged ::
    String -> FilePath -> FilePath -> (Either String () -> IO ()) -> IO (Either String ())
translatePublicLogged context source output logResult = do
    result <- bounded context (translateFile source output)
    logResult result
    case result of
        Left diagnostic | isSetup TranslationDiagnostic diagnostic ->
            externalFailure TranslationDiagnostic context diagnostic
        _ -> pure result

-- Retain the command before starting, including when the process times out.
-- Keep raw results for negative compiler checks and additional stdout artifacts.
-- Then classify them with checkProcessCrash or requireProcessSuccess.
readLoggedProcess :: String -> FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
readLoggedProcess label logPath executable arguments = do
    appendFile logPath ("$ " ++ unwords (executable : arguments) ++ "\n")
    result@(status, out, err) <- bounded label (readProcessWithExitCode executable arguments "")
    appendFile logPath (unlines [show status, out, err])
    pure result

requireProcessSuccess :: ExternalDiagnostic -> String -> (ExitCode, String, String) -> IO String
requireProcessSuccess origin context (status, out, err) = do
    -- Stdout need not end in a newline; do not hide a stderr panic header.
    let diagnostic = out ++ "\n" ++ err
    checkProcessCrash status diagnostic
    unless (status == ExitSuccess) $
        externalFailure origin (context ++ ": " ++ show status) diagnostic
    pure out

checkProcessCrash :: ExitCode -> String -> IO ()
checkProcessCrash (ExitFailure code) output
    | code < 0 || code >= 128 || isCompilerPanic output =
        fatalSetupFailure ("process crashed (" ++ show code ++ ")\n" ++ output)
checkProcessCrash _ _ = pure ()

isCompilerPanic :: String -> Bool
isCompilerPanic diagnostic =
    any (\line -> any (`isPrefixOf` line) headers) (lines diagnostic)
  where
    headers = ["ghc: panic!", "ghc-" ++ cProjectVersion ++ ": panic!"]

data ExternalDiagnostic = TranslationDiagnostic | CompilationDiagnostic | ComparisonDiagnostic

externalFailure :: ExternalDiagnostic -> String -> String -> IO a
externalFailure origin context diagnostic =
    if isSetup origin diagnostic then fatalSetupFailure message else fail message
  where
    message = context ++ "\n" ++ diagnostic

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

noSetupOrCandidateFailure :: String -> Bool
noSetupOrCandidateFailure diagnostic =
    not (any (`isInfixOf` diagnostic)
        ["setup error:", "generated-code type error", "Failed candidate:"])

isSetup :: ExternalDiagnostic -> String -> Bool
isSetup TranslationDiagnostic diagnostic =
    "setup error:" `isPrefixOf` diagnostic ||
    isSetup CompilationDiagnostic diagnostic ||
    ("source error:" `isPrefixOf` diagnostic &&
     any (`isInfixOf` diagnostic)
        ["unknown symbol", "undefined symbol", "Symbol not found", "dlopen", "panic!"])
isSetup CompilationDiagnostic diagnostic =
    isCompilerPanic diagnostic ||
    any (`isInfixOf` diagnostic)
        ["cannot satisfy -package", "can't find a package database"]
isSetup ComparisonDiagnostic diagnostic = any protocolFailure (lines diagnostic)
  where
    protocolFailure line =
        let body = dropWhile isSpace (drop 1 (dropWhile (/= ':') line))
        in "user error (observer timed out or returned an invalid response" `isPrefixOf` body ||
           (("fd:" `isPrefixOf` body || "hPut" `isPrefixOf` body) &&
            any (`isInfixOf` body) ["hGetLine: end of file", "resource vanished (Broken pipe)"])
