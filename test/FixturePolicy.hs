-- | Keep handwritten runner inputs in checked-in fixtures, not source strings.
-- This is a bounded coding-policy check, not IO analysis or a security sandbox:
-- it checks the path-taking names below (including qualified references), without
-- resolving imports or types. Shadowed writer names are checked conservatively.
-- Opening APIs count as writers even in ReadMode. Stream output is not checked.
-- Only saturated ordinary applications and literal log leaves are supported;
-- aliases, partial applications and other writer call shapes fail closed.
-- GeneratedModules has one exact source-write shape for parameterized tests.
module FixturePolicy (checkFixturePolicy) where

import Control.Monad (forM_, unless)
import Data.Data (Data, cast, gmapQ)
import Data.List (isInfixOf)
import GHC (DynFlags, GhcPs, HsExpr(..), HsLit(..), LHsExpr, getLocA, getSessionDynFlags, runGhc, unLoc)
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.Bag (bagToList)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Ppr (showSDoc)
import GHC.Paths (libdir)
import qualified GHC.Parser as Parser
import GHC.Parser.Lexer (ParseResult(POk, PFailed), getPsErrorMessages, initParserState, unP)
import GHC.Types.Error (errMsgSpan, getMessages, isEmptyMessages)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated(..), mkRealSrcLoc)
import GHC.Utils.Outputable (ppr)
import Paths_cost_translate (getDataFileName)
import System.FilePath (takeExtension)

checkFixturePolicy :: IO ()
checkFixturePolicy = do
    flags <- runGhc (Just libdir) getSessionDynFlags
    expectPolicy flags "test/cases/fixture-policy-source-write/Example.hs"
        [["Example.hs:5:", "writeFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-log-write/Example.hs" []
    expectPolicy flags "test/cases/fixture-policy-alias/Example.hs"
        [["Example.hs:5:", "writeFile", "saturated"]]
    expectPolicy flags "test/cases/fixture-policy-multiline-log/Example.hs" []
    expectPolicy flags "test/cases/fixture-policy-append/Example.hs"
        [["Example.hs:5:", "appendFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-open/Example.hs"
        [["Example.hs:6:", "openFile", "destination"]
        ,["Example.hs:7:", "withFile", "destination"]
        ,["Example.hs:8:", "openBinaryFile", "destination"]
        ,["Example.hs:9:", "withBinaryFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-probe-name/OutputAstProbe.hs"
        [["OutputAstProbe.hs:3:", "writeFile", "destination"]]
    expectPolicy flags "test/OutputAstProbe.hs" []
    expectPolicy flags "test/cases/fixture-policy-dynamic-path/Example.hs"
        [["Example.hs:3:", "writeFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-partial/Example.hs"
        [["Example.hs:5:", "writeFile", "saturated"]
        ,["Example.hs:6:", "appendFile", "saturated"]
        ,["Example.hs:7:", "openFile", "saturated"]
        ,["Example.hs:8:", "withFile", "saturated"]]
    expectPolicy flags "test/cases/fixture-policy-qualified-source/Example.hs"
        [["Example.hs:(7,", "writeFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-harmless/Example.hs" []
    expectPolicy flags "test/cases/fixture-policy-open-log/Example.hs" []
    expectPolicy flags "test/cases/fixture-policy-nested-writer/Example.hs"
        [["Example.hs:5:", "writeFile", "destination"]]
    expectPolicy flags "test/cases/fixture-policy-parse-error/Example.hs"
        [["Example.hs:", "fixture policy", "cannot parse"]]
    checkGeneratedWrites flags
    forM_ ["test/Main.hs", "test/HygieneChecks.hs", "test/GeneratedModules.hs",
           "test/ModuleNameChecks.hs",
            "test/BuiltinChecks.hs", "test/BuiltinHarness.hs", "test/BuiltinCharChecks.hs",
            "test/ObserverHarness.hs", "test/ObserverSupport.hs",
           "test/FailureChecks.hs", "test/LocalValueChecks.hs",
           "test/local-value-controls/Source.hs", "test/local-value-controls/Client.hs",
           "test/GrammarProperties.hs", "test/GrammarPropertyRunner.hs",
           "test/GrammarPropertySyntax.hs", "test/GrammarPropertyScalars.hs",
           "test/GrammarPropertyCaller.hs"] $ \file -> do
        problems <- checkFile flags file
        unless (null problems) (fail (unlines problems))
    putStrLn "PASS: fixture-policy / parsed runner writes, exact generated-module writer, static regressions, explicit AST-probe exemption"

checkGeneratedWrites :: DynFlags -> IO ()
checkGeneratedWrites flags = do
    source <- getDataFileName authorized >>= readFile
    expectSource flags authorized source []
    expectSource flags "test/cases/fixture-policy-generated-name/GeneratedModules.hs"
        source [["writeFile", "destination"]]
    forM_
        [("writeFile (root </> leaf <.> \"hs\") text", [])
        ,("writeFile (root </> \"run.log\") text", [])
        ,("writeFile (root </> leaf <.> \"txt\") text", [["destination"]])
        ,("writeFile destination text", [["destination"]])
        ,("writeFile (root </> \"Fixed.hs\") text", [["destination"]])
        ,("writeFile (root </> (leaf ++ \".hs\")) text", [["destination"]])
        ,("appendFile (root </> leaf <.> \"hs\") text", [["destination"]])
        ,("openFile (root </> leaf <.> \"hs\") mode", [["destination"]])
        ,("withFile (root </> leaf <.> \"hs\") mode action", [["destination"]])
        ,("openBinaryFile (root </> leaf <.> \"hs\") mode", [["destination"]])
        ,("withBinaryFile (root </> leaf <.> \"hs\") mode action", [["destination"]])
        ,("writeFile", [["saturated"]])
        ,("writeFile (root </> leaf <.> \"hs\")", [["saturated"]])
        ,("let bad = writeFile in bad destination text", [["saturated"]])
        ,("writeFile (root </> \"ok.log\") (writeFile destination text)", [["destination"]])
        ,("writeFile (root </> leaf <.> \"hs\") (appendFile destination text)", [["destination"]])
        ] $ \(expression, problems) ->
            expectSource flags authorized
                ("module Probe where\nprobe root leaf text destination mode action = " ++ expression) problems
    expectSource flags authorized "module Probe where\nprobe =" [["cannot parse"]]
  where
    authorized = "test/GeneratedModules.hs"

expectSource :: DynFlags -> FilePath -> String -> [[String]] -> IO ()
expectSource flags file source expected =
    expectProblems file expected (checkSource flags file source)

expectPolicy :: DynFlags -> FilePath -> [[String]] -> IO ()
expectPolicy flags file expected = do
    problems <- checkFile flags file
    expectProblems file expected problems

expectProblems :: FilePath -> [[String]] -> [String] -> IO ()
expectProblems file expected problems = do
    let matches = length problems == length expected &&
            and (zipWith (\fragments problem -> all (`isInfixOf` problem) fragments) expected problems)
    unless matches $
        fail (file ++ ": expected " ++ show expected ++ ", got " ++ show problems)

checkFile :: DynFlags -> FilePath -> IO [String]
checkFile flags file = do
    path <- getDataFileName file
    source <- readFile path
    pure (checkSource flags file source)

checkSource :: DynFlags -> FilePath -> String -> [String]
checkSource flags file source = case unP Parser.parseModule state of
    PFailed failed -> parseProblem failed
    POk parsedState _ | not (isEmptyMessages (getPsErrorMessages parsedState)) -> parseProblem parsedState
    -- This one probe tests AST emission itself; it must write generated Haskell.
    -- A matching basename elsewhere is deliberately not an exemption.
    POk _ _ | file == "test/OutputAstProbe.hs" -> []
    POk _ parsed -> checkExpressions flags file parsed
  where
    state = initParserState (initParserOpts flags) (stringToStringBuffer source)
        (mkRealSrcLoc (mkFastString file) 1 1)
    parseProblem failed =
        let location = case bagToList (getMessages (getPsErrorMessages failed)) of
                problem:_ -> showSDoc flags (ppr (errMsgSpan problem))
                [] -> file ++ ":1"
        in [location ++ ": fixture policy: cannot parse Haskell input"]

checkExpressions :: Data a => DynFlags -> FilePath -> a -> [String]
checkExpressions flags file value = case cast value :: Maybe (LHsExpr GhcPs) of
    Just expression -> case spine expression of
        (function, arguments) | Just writer <- variable function,
            Just arity <- lookup writer writerArities ->
            let at reason = showSDoc flags (ppr (getLocA expression)) ++
                    ": fixture policy: " ++ writer ++ " " ++ reason ++ "; copy source modules and drivers from test/cases"
                problems = case arguments of
                    destination:_ | length arguments == arity ->
                        [at "destination must be a literal .log path or root </> a literal .log filename"
                        | not (logPath destination || generatedSourcePath file writer destination)]
                    _ -> [at "must be a saturated direct call; writer aliases and partial applications are unsupported"]
            in problems ++ concatMap (checkExpressions flags file) arguments
        _ -> concat (gmapQ (checkExpressions flags file) (unLoc expression))
    Nothing -> concat (gmapQ (checkExpressions flags file) value)

writerArities :: [(String, Int)]
writerArities =
    [("writeFile", 2), ("appendFile", 2), ("openFile", 2), ("withFile", 3)
    ,("openBinaryFile", 2), ("withBinaryFile", 3)]

spine :: LHsExpr GhcPs -> (LHsExpr GhcPs, [LHsExpr GhcPs])
spine = go []
  where
    go arguments (L _ (HsApp _ function argument)) = go (argument:arguments) function
    go arguments (L _ (HsPar _ expression)) = go arguments expression
    go arguments expression = (expression, arguments)

variable :: LHsExpr GhcPs -> Maybe String
variable (L _ (HsVar _ name)) = Just (occNameString (rdrNameOcc (unLoc name)))
variable _ = Nothing

logPath :: LHsExpr GhcPs -> Bool
logPath (L _ (HsPar _ expression)) = logPath expression
logPath (L _ (OpApp _ _ operator leaf)) | variable operator == Just "</>" = logLiteral leaf
logPath expression = logLiteral expression

logLiteral :: LHsExpr GhcPs -> Bool
logLiteral (L _ (HsPar _ expression)) = logLiteral expression
logLiteral (L _ (HsLit _ (HsString _ path))) = takeExtension (unpackFS path) == ".log"
logLiteral _ = False

generatedSourcePath :: FilePath -> String -> LHsExpr GhcPs -> Bool
generatedSourcePath file writer destination =
    file == "test/GeneratedModules.hs" && writer == "writeFile" && extension destination
  where
    extension (L _ (HsPar _ expression)) = extension expression
    extension (L _ (OpApp _ directory operator leaf)) =
        variable operator == Just "<.>" && literalHs leaf && rooted directory
    extension _ = False
    literalHs (L _ (HsPar _ expression)) = literalHs expression
    literalHs (L _ (HsLit _ (HsString _ text))) = unpackFS text == "hs"
    literalHs _ = False
    rooted (L _ (HsPar _ expression)) = rooted expression
    rooted (L _ (OpApp _ root operator leaf)) =
        variable operator == Just "</>" && isVariable root && isVariable leaf
    rooted _ = False
    isVariable expression = case variable expression of
        Just _ -> True
        Nothing -> False
