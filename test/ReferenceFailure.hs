-- | Fatal setup failures are distinct from ordinary rejected reference cases.
-- Only this adapter interprets unavoidable diagnostics from external boundaries.
module ReferenceFailure
    ( FatalSetupFailure(..), fatalSetupFailure
    , ExternalDiagnostic(..), externalFailure
    , bounded, checkProcessCrash, sourceDiagnostic
    ) where

import Control.Exception (Exception, throwIO)
import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import GHC.Settings.Config (cProjectVersion)
import System.Exit (ExitCode(..))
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
