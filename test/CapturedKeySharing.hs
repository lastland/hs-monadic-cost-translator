-- Captured-key publications must pass the complete construction gate before
-- caller compilation and local sharing comparisons at O0/O2.
module CapturedKeySharing (checkCapturedKeySharing) where

import ConstructionAst (collectAst, pretty)
import Control.Monad (forM_, unless, when)
import Cost.Translate (translateFile)
import Data.List (isInfixOf)
import Data.Maybe (mapMaybe)
import GeneratedConstruction (checkGeneratedConstruction)
import GeneratedFunctions (checkTopLevelFunctions)
import GeneratedSyntax (Binding, arguments, expressionVariable, generatedBindings, patternVariable, valueBinding)
import GHC (ExprLStmt, GhcPs, HsExpr(..), StmtLR(..), unLoc)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (GenLocated(..))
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
    getDataFileName "test/captured-key-controls/ActionAliases.hs" >>= checkActionAliases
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
    owner <- generatedBindings output >>= ($ "viewsM")
    let calls = map pretty (references owner)
    unless (singleProjectedProducer owner) $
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
singleProjectedProducer :: Binding -> Bool
singleProjectedProducer owner = case traverse (root [] False) inputs of
    Just (first@(_, producer) : rest) -> all (== first) rest && usedOnce producer
    _ -> False
  where
    inputs = concat [[left, right] | expr <- collectAst owner,
                     Just [_, left, right] <- [arguments "selectM" expr]]
    aliases = mapMaybe valueBinding (collectAst owner)
    definitions n = [rhs | (alias, rhs) <- aliases, alias == n]
    allocations = [(slot, action) | L _ (BindStmt _ pat rhs) <- collectAst owner :: [ExprLStmt GhcPs],
                   Just slot <- [patternVariable pat], Just [action] <- [arguments "M.lazy" rhs]]
    origin seen n
        | n `elem` seen = Nothing
        | otherwise = case definitions n of
            [rhs] | Just next <- expressionVariable rhs -> origin (n : seen) next
            [_] -> Just n
            [] -> Just n
            _ -> Nothing
    -- Each alias contributes one reference in its definition. Exactly one
    -- other use of the producer or any alias may remain: the actual suspension.
    -- Count expression references, so inline applicative allocations count too.
    usedOnce producer =
        let family = producer : [alias | (alias, _) <- aliases, alias /= producer,
                                 origin [] alias == Just producer]
        in length (filter (`elem` family) (references owner)) == length family
    root seen mapped expr
        | Just [_, input] <- arguments "mapThunk" expr = root seen True input
        | Just n <- expressionVariable expr, n `notElem` seen =
            case (definitions n, [a | (slot, a) <- allocations, slot == n]) of
                ([rhs], []) -> root (n : seen) mapped rhs
                ([], [a]) | mapped -> (n,) <$> (expressionVariable a >>= origin [])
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
        owner <- generatedBindings generated >>= ($ "viewsM")
        let refs = map pretty (references owner)
        unless (any (`elem` refs) ["sharedAt", "sharedAtBy"]) $
            fail (fixture ++ ": multiple keys must retain their existing fallback")

references :: Binding -> [RdrName]
references owner = [unLoc name | HsVar _ name <- collectAst owner :: [HsExpr GhcPs]]

checkActionAliases :: FilePath -> IO ()
checkActionAliases file = do
    select <- generatedBindings file
    forM_ [("oneAllocation", True), ("extraAllocation", False), ("distinctViews", False),
           ("applicativeDuplicate", False)] $ \(target, expected) -> do
        actual <- singleProjectedProducer <$> select target
        unless (actual == expected) (fail ("captured-key sharing alias control: " ++ target))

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
