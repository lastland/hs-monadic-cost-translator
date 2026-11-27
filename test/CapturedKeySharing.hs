-- Captured-key publications must pass the complete construction gate before
-- caller compilation and local sharing comparisons at O0/O2.
module CapturedKeySharing (checkCapturedKeySharing) where

import ConstructionAst (collectAst, pretty)
import Control.Monad (forM_, unless, when)
import Cost.Translate (translateFile)
import Data.List (isInfixOf)
import Data.Maybe (mapMaybe)
import GeneratedConstruction (checkGeneratedConstruction)
import GeneratedFunctions (checkTopLevelFunctions, parseHaskellModule)
import GeneratedSyntax (arguments, expressionVariable, patternVariable, valueBinding)
import GHC
import Paths_cost_translate (getDataFileName)
import ReferenceRunner (ReferenceEnvironment, comparer)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

checkCapturedKeySharing :: ReferenceEnvironment -> IO ()
checkCapturedKeySharing environment = do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary "captured-key-"
    putStrLn ("Captured key artifacts: " ++ root)
    support <- getDataFileName "test/reference"
    forM_ ["inferred-key-captured", "captured-producer-demand"] $ \label ->
        checkFixture environment support (root </> label) label
    forM_ ["Overlap.hs", "TwoKeys.hs", "Ambiguous.hs"] $ \fixture ->
        checkControl (root </> fixture) fixture
    putStrLn "PASS: captured-key-sharing / complete construction passed before O0/O2 caller compilation; local native sharing and controls unchanged"

checkFixture :: ReferenceEnvironment -> FilePath -> FilePath -> String -> IO ()
checkFixture environment support root label = do
    fixtures <- getDataFileName ("test/cases" </> label)
    let actual = root </> "actual"
        reference = root </> "reference"
        output = actual </> "Generated.hs"
    forM_ [actual, reference] $ \sandbox -> do
        createDirectoryIfMissing True sandbox
        forM_ ["Example.hs", "Case.hs"] $ \file ->
            copyFile (fixtures </> file) (sandbox </> file)
    translateFile (actual </> "Example.hs") output >>= either fail pure
    checkTopLevelFunctions (actual </> "Example.hs") output
    owners <- ownerBindings output
    let expressions = concatMap collectAst owners :: [HsExpr GhcPs]
        calls = [pretty (unLoc name) | HsVar _ name <- expressions]
    unless (case owners of [owner] -> singleProjectedProducer owner; _ -> False) $
        fail "captured producer must be invoked once at one lazy root"
    when (any (`elem` calls) ["sharedAt", "sharedAtBy", "M.eval", "M.value"]) $
        fail "captured producer must use the inferred native root and structural views, not the legacy evaluator"
    checkGeneratedConstruction output
    writeFile (root </> "whole-publication-passed.log") "Complete construction check passed.\n"
    copyFile (fixtures </> "Reference.hs") (reference </> "Generated.hs")
    forM_ ["-O0", "-O2"] $ \optimization -> do
        observed <- build support actual "Observe" ("observe" ++ optimization) ["MemoristANT", "QuickCheck"] optimization
        expected <- build support reference "Observe" ("observe" ++ optimization) ["MemoristANT", "QuickCheck"] optimization
        (status, out, err) <- readProcessWithExitCode (comparer environment) [observed, expected] ""
        writeFile (root </> ("comparison" ++ optimization ++ ".log")) (out ++ err)
        unless (status == ExitSuccess) (fail (out ++ err))

-- Trace the two views consumed by the fixture, ignoring mapThunk calls that
-- convert fields inside a view. Both arguments must reach the same allocation.
singleProjectedProducer :: HsBind GhcPs -> Bool
singleProjectedProducer owner = case traverse (root [] False) inputs of
    Just (first@(_, producer) : rest) -> all (== first) rest && length (filter (== producer) referenced) == 1
    _ -> False
  where
    inputs = concat [[left, right] | expr <- collectAst owner,
                     Just [_, left, right] <- [arguments "selectM" expr]]
    referenced = [unLoc name | HsVar _ name <- collectAst owner :: [HsExpr GhcPs]]
    aliases = mapMaybe valueBinding (collectAst owner)
    allocations = [(slot, action) | L _ (BindStmt _ pat rhs) <- collectAst owner :: [ExprLStmt GhcPs],
                   Just slot <- [patternVariable pat], Just [action] <- [arguments "M.lazy" rhs]]
    root seen mapped expr
        | Just [_, input] <- arguments "mapThunk" expr = root seen True input
        | Just n <- expressionVariable expr, n `notElem` seen =
            case ([rhs | (alias, rhs) <- aliases, alias == n], [a | (slot, a) <- allocations, slot == n]) of
                ([rhs], []) -> root (n : seen) mapped rhs
                ([], [a]) | mapped -> (n,) <$> expressionVariable a
                _ -> Nothing
        | otherwise = Nothing

checkControl :: FilePath -> FilePath -> IO ()
checkControl sandbox fixture = do
    specimen <- getDataFileName ("test/captured-key-controls" </> fixture)
    createDirectoryIfMissing True sandbox
    copyFile specimen (sandbox </> "Example.hs")
    let generated = sandbox </> "Generated.hs"
    result <- translateFile (sandbox </> "Example.hs") generated
    if fixture == "Ambiguous.hs" then do
        published <- doesFileExist generated
        unless (not published && either ("cannot locate constrained type parameter" `isInfixOf`) (const False) result) $
            fail "a genuinely ambiguous dictionary must retain its diagnostic and not publish"
    else do
        either fail pure result
        bindings <- ownerBindings generated
        let refs = [pretty (unLoc name) | b <- bindings, HsVar _ name <- collectAst b :: [HsExpr GhcPs]]
        unless (any (`elem` refs) ["sharedAt", "sharedAtBy"]) $
            fail (fixture ++ ": multiple keys must retain their existing fallback")

ownerBindings :: FilePath -> IO [HsBind GhcPs]
ownerBindings output = do
    ast <- parseHaskellModule output
    pure [b | L _ (ValD _ b@(FunBind _ name _)) <- hsmodDecls ast,
              pretty (unLoc name) == "viewsM"]

build :: FilePath -> FilePath -> String -> String -> [String] -> String -> IO FilePath
build support sandbox entry filename packages optimization = do
    let output = sandbox </> filename
        objects = sandbox </> (filename ++ "-objects")
    createDirectoryIfMissing True objects
    (status, out, err) <- readProcessWithExitCode "ghc"
        (["-v0", "-dynamic", optimization, "-Werror=unused-imports", "-i", "-i" ++ sandbox, "-i" ++ support,
          "-outputdir", objects, "-main-is", entry ++ ".main", support </> (entry ++ ".hs"), "-o", output] ++
         concatMap (\package -> ["-package", package]) packages) ""
    writeFile (output ++ ".compile.log") (out ++ err)
    unless (status == ExitSuccess) (fail (out ++ err))
    pure output
