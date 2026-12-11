module LocalValueChecks (checkLocalValues) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless, when)
import Cost.Translate (translateFile)
import Data.Char (isAlphaNum)
import Data.List (intercalate, isInfixOf)
import GeneratedModules (writeModule)
import Paths_cost_translate (getDataFileName)
import ReferenceFailure
    ( ExternalDiagnostic(..), bounded, checkProcessCrash, externalFailure, sourceDiagnostic )
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), (<.>), takeDirectory, takeFileName)
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

checkLocalValues :: IO ()
checkLocalValues = do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary "cost-local-values-"
    checkCases root rejections

checkCases :: FilePath -> [Rejection] -> IO ()
checkCases root cases = do
    putStrLn ("Local-value fixtures and logs: " ++ root)
    sources <- forM cases $ \specimen -> do
        sandbox <- createTempDirectory root "rejection-"
        let token = filter isAlphaNum (takeFileName sandbox)
            sourceName = "Input" ++ token
        source <- writeModule sandbox sourceName (rejectionSource specimen sourceName)
        pure (specimen, source)
    let pureDirectory = root </> "pure"
    createDirectoryIfMissing True pureDirectory
    _ <- runProcess CompilationDiagnostic pureDirectory "pure rejection sources" "ghc"
        (compilerArgs pureDirectory ++ ["-w", "-fno-code"] ++ map snd sources)
    putStrLn ("PASS: local-values / all " ++ show (length sources) ++
        " rejection sources pass pure GHC checking before translation")
    checkPositive root
    forM_ sources (uncurry checkRejected)
    putStrLn ("PASS: local-values / " ++ show (length cases) ++
        " rejection sources / absent and existing outputs / monomorphic values and sharing at O0 and O2")

data Category = Category
    { categoryName :: String
    , signature :: String
    , rhs :: String
    , use :: String
    , kindExtension :: String
    , declarations :: [String]
    }

data Placement
    = UsedLet | UnusedLet | InWhere | NestedLet
    | FunctionGuard | CaseGuard | NestedWhere | DeadBranch
    deriving (Enum, Bounded, Show)

data Rejection = Rejection
    { rejectionName :: String
    , rejectionSource :: String -> String
    , rejectionMessage :: String
    , rejectionLogs :: [String]
    }

localValueDiagnostic :: String
localValueDiagnostic = "polymorphic or constrained local value bindings are unsupported"

lambdaDiagnostic :: String
lambdaDiagnostic = "function alias or computed function result has no validated calling convention"

categories :: [Category]
categories =
    [ category "NumDouble" "forall a. Num a => a" "1 + 2" "(shared :: Double) > 0"
    , category "FractionalFloat" "forall a. Fractional a => a" "1 / 2" "(shared :: Float) > 0"
    , category "OrdBool" "forall a. Ord a => Maybe a" "Nothing"
        "case (shared :: Maybe Bool) of { Nothing -> True; Just x -> x >= False }"
    , category "EqChar" "forall a. Eq a => Maybe a" "Nothing"
        "case (shared :: Maybe Char) of { Nothing -> True; Just x -> x == 'q' }"
    , category "List" "forall a. [a]" "[]"
        "case (shared :: [Double]) of { [] -> True; x : _ -> x > 0 }"
    , category "Maybe" "forall a. Maybe a" "Nothing"
        "case (shared :: Maybe Float) of { Nothing -> True; Just x -> x > 0 }"
    , category "Pair" "forall a b. (Maybe a, [b])" "(Nothing, [])"
        "case (shared :: (Maybe Bool, [Char])) of { (_, []) -> True; _ -> False }"
    , (category "UserADT" "forall a. Envelope a" "Vacant"
        "case (shared :: Envelope Char) of { Vacant -> True; Occupied x -> x == 'q' }")
        { declarations = ["data Envelope a = Vacant | Occupied a"] }
    , category "Vacuous" "forall a. Maybe Int" "Nothing"
        "case shared of { Nothing -> True; Just x -> x > 0 }"
    , (category "InferredKind" "forall a. Int" "work 2" "shared > 0")
        { kindExtension = "PolyKinds" }
    , category "PredicatesOnlyNumDouble" "Num Double => Double" "1 + 2" "shared > 0"
    , category "PredicatesOnlyFractionalFloat" "Fractional Float => Float" "1 / 2" "shared > 0"
    , category "PredicatesOnlyOrdBool" "Ord Bool => Bool" "True >= False" "shared"
    , category "PredicatesOnlyEqChar" "Eq Char => Bool" "'q' == 'r'" "shared"
    ]
  where
    category label ty expression condition =
        Category label ty expression condition "NoPolyKinds" []

rejections :: [Rejection]
rejections =
    [ Rejection (categoryName form ++ "-" ++ show place ++ "-arity" ++ show arity)
        (matrixSource form place arity) localValueDiagnostic
        [".work arity 1", ".entry arity " ++ show arity, "local.shared arity 0",
         ".work: supplied 1 / arity 1; saturated call"]
    | form <- categories, place <- [minBound .. maxBound]
    , let arity = fromEnum place `mod` 4
    ] ++ inferredRejections ++ lambdaRejections ++ declarationRejections

matrixSource :: Category -> Placement -> Int -> String -> String
matrixSource form place arity name = unlines $
    [ "{-# LANGUAGE ScopedTypeVariables, FlexibleContexts, " ++ kindExtension form ++ " #-}"
    , "module " ++ name ++ " where"
    ] ++ declarations form ++
    [ "work :: Int -> Int", "work n = n + n + 1"
    , "entry :: " ++ intercalate " -> " (replicate (arity + 1) "Int")
    , definition
    ]
  where
    arguments = ["n" ++ show index | index <- [0 .. arity - 1]]
    lhs = unwords ("entry" : arguments)
    result = "work (" ++ intercalate " + " (arguments ++ ["1"]) ++ ")"
    local = "shared :: " ++ signature form ++ "; shared = " ++ rhs form
    consumed = "if (" ++ use form ++ ") then " ++ result ++ " else (" ++ result ++ " + 1)"
    definition = case place of
        UsedLet -> lhs ++ " = let { " ++ local ++ " } in " ++ consumed
        UnusedLet -> lhs ++ " = let { " ++ local ++ " } in " ++ result
        InWhere -> lhs ++ " = " ++ result ++ " where { " ++ local ++ " }"
        NestedLet -> lhs ++ " = let { wrapper :: Int; wrapper = let { " ++
            local ++ " } in " ++ result ++ " } in wrapper"
        FunctionGuard -> lhs ++ " | let { " ++ local ++ " }, " ++ result ++
            " >= 0 = " ++ result ++ " | otherwise = 0"
        CaseGuard -> lhs ++ " = case " ++ result ++
            " of { value | let { " ++ local ++ " }, value >= 0 -> value; _ -> 0 }"
        NestedWhere -> lhs ++ " = local (" ++ result ++
            ") where { local :: Int -> Int; local value = value where { " ++ local ++ " } }"
        DeadBranch -> lhs ++ " = if True then " ++ result ++
            " else let { " ++ local ++ " } in " ++ result

inferredRejections :: [Rejection]
inferredRejections =
    [ specimen "top-identity-shadow" []
        ["shared :: [a]", "shared = []", "entry :: Int -> Int",
         "entry n = let { shared :: [a]; shared = [] } in n"]
    , specimen "inferred-list-one-concrete-use" [] ["entry :: Int -> Int",
        "entry n = let shared = [] in case (shared :: [Int]) of { [] -> n; x : _ -> x }"]
    , specimen "inferred-maybe" [] ["entry :: Int -> Int",
        "entry n = let shared = Nothing in n"]
    , specimen "inferred-pair" [] ["entry :: Int -> Int",
        "entry n = let shared = (Nothing, []) in n"]
    , specimen "inferred-adt" [] ["data Envelope a = Vacant | Occupied a",
        "entry :: Int -> Int", "entry n = let shared = Vacant in n"]
    , specimen "inferred-bottom" [] ["entry :: Int -> Int",
        "entry n = let unused = error \"unused\" in if True || undefined then n else n"]
    ]
  where
    specimen label pragmas body = Rejection label
        (\name -> unlines (pragmas ++ ["module " ++ name ++ " where"] ++ body))
        localValueDiagnostic [".entry arity 1"]

lambdaRejections :: [Rejection]
lambdaRejections =
    [ specimen "unused-monomorphic-lambda"
        "entry n = let dead = (\\x -> x) () in n"
    , specimen "unused-monomorphic-payload-lambda"
        "entry n = let { shared :: Maybe Int; shared = Just (let bad = (\\x -> x) n in n) } in n"
    ]
  where
    specimen label body = Rejection label
        (\name -> unlines ["module " ++ name ++ " where", "entry :: Int -> Int", body])
        lambdaDiagnostic
        [".entry arity 1", "computed/composed application: validate remaining arity"]

declarationRejections :: [Rejection]
declarationRejections =
    [ specimen "default-before-polymorphic-local" "unsupported declaration"
        "default (Double)"
        "entry n = let shared = [] in work n"
    , specimen "deriving-before-constrained-local" "source deriving clauses are unsupported"
        "data Payload = Payload Float deriving Eq"
        "entry n = work n where { shared :: Fractional Float => Float; shared = 1 / 2 }"
    , specimen "polymorphic-local-before-newtype" localValueDiagnostic
        "newtype Wrapper = Wrapper Int"
        "entry n = let shared = Nothing in work n"
    ]
  where
    specimen label expected declaration definition = Rejection label
        (\name -> unlines
            ["{-# LANGUAGE FlexibleContexts #-}", "module " ++ name ++ " where",
             declaration, "work :: Int -> Int", "work n = n + n + 1",
             "entry :: Int -> Int", definition])
        expected
        [".work arity 1", ".entry arity 1", "local.shared arity 0",
         ".work: supplied 1 / arity 1; saturated call"]

checkRejected :: Rejection -> FilePath -> IO ()
checkRejected specimen source = do
    let sandbox = takeDirectory source
        token = filter isAlphaNum (takeFileName sandbox)
        outputName = "Output" ++ token
        sentinel = "existing output must remain byte-for-byte unchanged\n"
    forM_ [False, True] $ \existing -> do
        let directory = sandbox </> if existing then "existing" else "absent"
            output = directory </> outputName <.> "hs"
        createDirectoryIfMissing True directory
        when existing $ do
            _ <- writeModule directory outputName sentinel
            pure ()
        result <- bounded "translateFile" (translateFile source output)
        appendFile (sandbox </> "translation.log")
            (unlines [rejectionName specimen, show existing, show result])
        present <- doesFileExist output
        intact <- if existing && present then (== sentinel) <$> readContents output
            else pure (not existing && not present)
        logText <- readContents (output ++ ".log")
        case result of
            Left diagnostic
                | sourceDiagnostic source (rejectionMessage specimen) diagnostic
                , sourceDiagnostic source (rejectionMessage specimen) logText
                , all (`isInfixOf` logText)
                    ("GHC parsed, renamed and typechecked source; lazy A-normalization before optimization"
                     : rejectionLogs specimen)
                , not (any (`isInfixOf` (diagnostic ++ logText))
                    ["generated-code type error", "Failed candidate:", "setup error:"])
                , intact -> pure ()
                | otherwise -> externalFailure TranslationDiagnostic
                    (rejectionName specimen ++ ": wrong diagnostic/log/publication in " ++ sandbox)
                    (diagnostic ++ "\nTranslation log:\n" ++ logText)
            Right () -> fail (rejectionName specimen ++
                ": expected source-located rejection, but translateFile succeeded; artifacts: " ++ sandbox)
    putStrLn ("PASS: local-values / rejection / " ++ rejectionName specimen)

checkPositive :: FilePath -> IO ()
checkPositive root = do
    sandbox <- createTempDirectory root "positive-"
    let token = filter isAlphaNum (takeFileName sandbox)
        origin = "Origin" ++ token
        target = "Target" ++ token
        output = sandbox </> target <.> "hs"
    sourceTemplate <- fixture "Source.hs" >>= readContents
    sourceText <- replaceLine "module LocalValueOrigin where" ("module " ++ origin ++ " where") sourceTemplate
    source <- writeModule sandbox origin sourceText
    _ <- runProcess CompilationDiagnostic sandbox "positive pure source" "ghc"
        (compilerArgs sandbox ++ ["-w", "-fno-code", source])
    result <- bounded "positive translateFile" (translateFile source output)
    either (externalFailure TranslationDiagnostic ("positive translation in " ++ sandbox)) pure result
    clientTemplate <- fixture "Client.hs" >>= readContents
    clientOrigin <- replaceLine "import qualified LocalValueOrigin as P"
        ("import qualified " ++ origin ++ " as P") clientTemplate
    clientText <- replaceLine "import qualified LocalValueTarget as G"
        ("import qualified " ++ target ++ " as G") clientOrigin
    client <- writeModule sandbox "Client" clientText
    observations <- forM ["-O0", "-O2"] $ \optimization -> do
        let directory = sandbox </> optimization
            executable = directory </> "observe"
        createDirectoryIfMissing True directory
        _ <- runProcess CompilationDiagnostic directory "positive client compilation" "ghc"
            (compilerArgs directory ++ ["-i" ++ sandbox, "-package", "MemoristANT",
             "-package", "QuickCheck", "-w", optimization, "-dynamic", client, "-o", executable])
        runProcess ComparisonDiagnostic directory "positive client" executable []
    case observations of
        [first, second]
            | first == second, "PASS local-value laws" `isInfixOf` first -> pure ()
        _ -> fail ("O0/O2 changed local-value observations; artifacts: " ++ sandbox)
    putStrLn "PASS: local-values / monomorphic values, entry ticks, repeated force and uniform-allocation identities at O0 and O2"
  where
    fixture name = getDataFileName ("test" </> "local-value-controls" </> name)

replaceLine :: String -> String -> String -> IO String
replaceLine old new contents = do
    unless (length (filter (== old) (lines contents)) == 1) $
        fail ("positive fixture must contain exactly one line: " ++ old)
    pure (unlines [if line == old then new else line | line <- lines contents])

compilerArgs :: FilePath -> [String]
compilerArgs directory =
    ["--make", "-v0", "-fforce-recomp", "-fdiagnostics-color=never",
     "-hide-all-packages", "-package", "base", "-i", "-i" ++ directory,
     "-outputdir", directory]

runProcess :: ExternalDiagnostic -> FilePath -> String -> FilePath -> [String] -> IO String
runProcess category directory label executable arguments = do
    (status, out, err) <- bounded label (readProcessWithExitCode executable arguments "")
    let detail = out ++ err
    appendFile (directory </> "process.log")
        (unlines [unwords (executable : arguments), show status, out, err])
    checkProcessCrash status detail
    unless (status == ExitSuccess) $
        externalFailure category (label ++ " in " ++ directory) detail
    pure out

readContents :: FilePath -> IO String
readContents path = do
    contents <- readFile path
    _ <- evaluate (length contents)
    pure contents
