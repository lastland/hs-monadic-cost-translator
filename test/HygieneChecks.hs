module HygieneChecks (checkNameHygiene) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import Cost.Translate (generatedName, translateFile)
import Data.Char (isAlpha, isAlphaNum, isUpper)
import Data.List (isPrefixOf, nub, stripPrefix)
import Data.Maybe (isNothing)
import GeneratedModules (writeModule)
import GHC qualified as H
import GHC.Driver.Backend (noBackend)
import GHC.Paths (libdir)
import GHC.Types.Name (Name, mkInternalName, nameOccName)
import GHC.Types.Name.Occurrence (NameSpace, mkOccName, tcName, dataName, varName)
import GHC.Types.Name.Occurrence qualified as Occ
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Types.Unique (mkUniqueGrimily)
import ReferenceFailure
    ( ExternalDiagnostic(..), bounded, externalFailure
    , readLoggedProcess, requireProcessSuccess )
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>), takeFileName, takeDirectory, takeBaseName)
import System.IO.Temp (createTempDirectory)

checkNameHygiene :: IO ()
checkNameHygiene = do
    root <- getTemporaryDirectory
    results <- forM groups $ \(label, action) -> do
        result <- try (action root) :: IO (Either IOException ())
        case result of
            Right () -> putStrLn ("PASS: name-hygiene / " ++ label) >> pure True
            Left exception -> putStrLn ("FAIL: name-hygiene / " ++ label ++ ": " ++ show exception) >> pure False
    unless (and results) (fail "name hygiene checks failed")
  where
    groups =
        [ ("prelude", preludeNames)
        , ("contract", namingContract)
        , ("support", supportNames)
        , ("runtime", runtimeNames)
        , ("runtime-collisions", runtimeCollisions)
        , ("locals", localNames)
        , ("symbols", symbolNames)
        , ("selectors", selectorNames)
        , ("alpha", alphaNames)
        , ("captures", templateCaptures)
        , ("sharing", sharingNames)
        ]

sourceName :: NameSpace -> Int -> String -> Name
sourceName namespace unique occurrence =
    mkInternalName (mkUniqueGrimily (fromIntegral unique)) (mkOccName namespace occurrence) noSrcSpan

translated :: NameSpace -> String -> String -> String
translated namespace suffix = generatedName suffix . sourceName namespace 1

namingContract :: FilePath -> IO ()
namingContract _ = do
    forM_ [varName, tcName, dataName] $ \namespace -> do
        let occurrences = ["plain", "Plain", "Foldable", "Foldable'", "FoldableT'",
                "FoldableRepresentation", "operatorM_43", "ConstructorT_58_43",
                "+", "++", ":+", ":++", "work#"]
            output = [generatedName suffix (sourceName namespace 1 name)
                     | suffix <- ["M", "T", "D"], name <- occurrences]
            renamed = [generatedName suffix (sourceName namespace 77 name)
                      | suffix <- ["M", "T", "D"], name <- occurrences]
        unless (output == renamed && length output == length (nub output)) $
            fail "public names must be stable and injective within an output namespace"
    forM_ [tcName, dataName] $ \namespace ->
        forM_ ["Scalar", "GeneratedDemand", "List", "Pair", "RepOf", "DemOf"] $ \name ->
            unless (translated namespace "T" name == name ++ "T") $
                fail ("noncolliding ordinary name changed: " ++ name)
    unless (translated dataName "T" "Foldable" == "FoldableT"
        && translated tcName "T" "Foldable" /= translated dataName "T" "Foldable") $
        fail "support class reservations must not rename an unrelated constructor"

preludeNames :: FilePath -> IO ()
preludeNames root = forM_ [["L", "G"], ["L'", "G'"]] $ \names ->
    specimen root "prelude" $ \source output ->
        ( unlines $
            [ "{-# LANGUAGE DataKinds, KindSignatures #-}"
            , "module " ++ source ++ " where", "import qualified Prelude as P"]
            ++ concatMap datatype names
            ++ [ "map :: P.Int -> P.Int", "map x = x P.+ 7"
               , "data Ranked (o :: P.Ordering) = Ranked P.Int"
               , "ranking :: Ranked 'P.LT -> P.Int"
               , "ranking (Ranked x) = x"
               ]
        , unlines $
            observerHeader source output
            ++ ["main :: IO ()", "main = do"]
            ++ ["  scalar \"map\" (S.map 5) (G." ++ translated varName "M" "map"
                ++ " =<< M.lazy (pure 5)) 1"]
            ++ concatMap (uncurry datatypeObservation) (zip [3 :: Int ..] names)
            ++ ["  scalar \"qualified hidden constructor\" 23 (do"
                , "    field <- M.lazy (pure 23)"
                , "    payload <- M.lazy (pure (G." ++ translated dataName "T" "Ranked"
                    ++ " field :: G." ++ translated tcName "T" "Ranked" ++ " 'LT))"
                , "    G." ++ translated varName "M" "ranking" ++ " payload) 1"]
        )
  where
    datatype name = ["data " ++ name ++ " = " ++ name ++ " P.Int"]

datatypeObservation :: Int -> String -> [String]
datatypeObservation value name =
    [ "  let program" ++ show value ++ " :: M.MemoristM G." ++ translated tcName "T" name
    , "      program" ++ show value ++ " = do"
    , "        field <- M.lazy (pure (" ++ show value ++ " :: Int))"
    , "        pure (G." ++ translated dataName "T" name ++ " field :: G."
        ++ translated tcName "T" name ++ ")"
    , "      result" ++ show value ++ " = M.eval1 program" ++ show value
    , "  case M.abstract (M.value result" ++ show value ++ ") of"
    , "    " ++ sourceCon ++ " actual -> unless (actual == " ++ show value
        ++ ") (fail \"datatype representation changed its field\")"
    , "  unless (M.toInteger (M.calcCost result" ++ show value
        ++ " (M.fullDemand (M.value result" ++ show value ++ "))) == 0)"
    , "    (fail \"datatype representation introduced ticks\")"
    ]
  where
    sourceCon = case name of
        ':' : _ -> "(S." ++ name ++ ")"
        _ -> "S." ++ name

observerHeader :: String -> String -> [String]
observerHeader source output =
    [ "{-# LANGUAGE DataKinds #-}"
    , "module Main where"
    , "import Control.Monad (unless)"
    , "import qualified " ++ source ++ " as S"
    , "import qualified " ++ output ++ " as G"
    , "import qualified Memorist.Memorist as M"
    , "scalar :: String -> Int -> M.MemoristM Int -> Integer -> IO ()"
    , "scalar label expected program ticks = do"
    , "  let result = M.eval1 program"
    , "      actual = M.value result"
    , "      cost = M.toInteger (M.calcCost result (M.fullDemand actual))"
    , "  unless (actual == expected && cost == ticks)"
    , "    (fail (label ++ show (actual, expected, cost, ticks)))"
    ]

specimen :: FilePath -> String -> (String -> String -> (String, String)) -> IO ()
specimen root label contents = do
    sandbox <- createTempDirectory root ("hygiene-" ++ label ++ "-")
    let suffix = filter isAlphaNum (takeFileName sandbox)
        sourceModule = "Input" ++ suffix
        outputModule = "Output" ++ suffix
        outputPath = sandbox </> outputModule ++ ".hs"
        executable = sandbox </> "observe"
        (input, observation) = contents sourceModule outputModule
    putStrLn ("Hygiene fixtures and logs: " ++ sandbox)
    sourcePath <- writeModule sandbox sourceModule input
    result <- bounded ("hygiene translation in " ++ sandbox) (translateFile sourcePath outputPath)
    either (externalFailure TranslationDiagnostic ("translation failed in " ++ sandbox)) pure result
    observer <- writeModule sandbox "Observe" observation
    runProcess CompilationDiagnostic sandbox "compile" "ghc"
        ["--make", "-v0", "-fno-write-interface", "-i" ++ sandbox,
         "-odir", sandbox, "-hidir", sandbox, "-package", "MemoristANT",
         "-package", "QuickCheck", observer, "-o", executable]
    runProcess ComparisonDiagnostic sandbox "observe" executable []
    when (label == "prelude") (checkPreludeImports outputPath)

-- This checks the import contract only; each publication is compiled and observed first.
checkPreludeImports :: FilePath -> IO ()
checkPreludeImports file = do
    imports <- H.runGhc (Just libdir) $ do
        flags <- H.getSessionDynFlags
        _ <- H.setSessionDynFlags flags { H.importPaths = [takeDirectory file] }
        target <- H.guessTarget file Nothing Nothing
        H.setTargets [target]
        _ <- H.depanal [] False
        summary <- H.getModSummary (H.mkModuleName (takeBaseName file))
        parsed <- H.parseModule summary
        pure (map H.unLoc (H.hsmodImports (H.unLoc (H.pm_parsed_source parsed))))
    let prelude = [i | i <- imports,
            H.moduleNameString (H.unLoc (H.ideclName i)) == "Prelude"]
        qualified = [i | i <- prelude, H.ideclQualified i /= H.NotQualified]
    unless (length prelude == 2 && length qualified == 1
        && all (isNothing . H.ideclImportList) qualified) $
        fail "publication must retain exactly one unrestricted qualified Prelude import"

exportsOf :: Maybe FilePath -> [String] -> IO [Occ.OccName]
exportsOf source modules = H.runGhc (Just libdir) $ do
    flags <- H.getSessionDynFlags
    _ <- H.setSessionDynFlags flags
        { H.backend = noBackend, H.ghcLink = H.NoLink
        , H.importPaths = maybe [] (pure . takeDirectory) source }
    forM_ source $ \file -> do
        target <- H.guessTarget file Nothing Nothing
        H.setTargets [target]
        status <- H.load H.LoadAllTargets
        case status of
            H.Succeeded -> pure ()
            H.Failed -> fail "cannot inspect published exports"
    fmap (nub . concat) $ forM modules $ \name -> do
        m <- H.findModule (H.mkModuleName name) Nothing
        info <- H.getModuleInfo m
        maybe (fail ("no module info: " ++ name))
            (pure . map (selectorNamespace . nameOccName) . H.modInfoExports) info

selectorNamespace :: Occ.OccName -> Occ.OccName
selectorNamespace name
    | Occ.isFieldOcc name = Occ.setOccNameSpace varName name
    | otherwise = name

supportInventory :: FilePath -> IO [Occ.OccName]
supportInventory root = do
    sandbox <- createTempDirectory root "hygiene-inventory-"
    let token = filter isAlphaNum (takeFileName sandbox)
        sourceModule = "Origin" ++ token
        outputModule = "Target" ++ token
        output = sandbox </> outputModule ++ ".hs"
    source <- writeModule sandbox sourceModule (unlines
        ([ "{-# LANGUAGE ScopedTypeVariables #-}"
         , "module " ++ sourceModule ++ " where"
         , "data HygieneAnchor = HygieneAnchor Int"
         ] ++ inventoryConstraints ++ inventorySharing))
    bounded ("hygiene inventory translation in " ++ sandbox) (translateFile source output) >>=
        either (externalFailure TranslationDiagnostic ("inventory translation in " ++ sandbox)) pure
    exports <- exportsOf (Just output) [outputModule]
    let support = filter (not . anchor . Occ.occNameString) exports
        anchor name = any (`isPrefixOf` name)
            ["HygieneAnchor", "genHygieneAnchor", "shrinkHygieneAnchor", "hygiene"]
    writeFile (sandbox </> "support-names.log") (unlines (map Occ.occNameString support))
    putStrLn ("Support declarations observed: " ++ show (length support))
    pure support

inventoryConstraints :: [String]
inventoryConstraints =
    [ "hygieneFold :: Foldable t => t Int -> t Int"
    , "hygieneFold x = x"
    , "hygienePlus :: Num a => a -> a -> a"
    , "hygienePlus x y = x + y"
    , "hygieneCompare :: Ord a => a -> a -> Bool"
    , "hygieneCompare x y = x <= y"
    , "hygieneRight :: Foldable t => t Int -> Int"
    , "hygieneRight xs = foldr hygienePlus 0 xs"
    , "hygieneLeft :: Foldable t => t Int -> Int"
    , "hygieneLeft xs = foldl hygienePlus 0 xs"
    , "hygieneSingle :: Int -> [Int]"
    , "hygieneSingle x = [x]"
    , "hygieneConcat :: Foldable t => t Int -> [Int]"
    , "hygieneConcat xs = concatMap hygieneSingle xs"
    ]

inventorySharing :: [String]
inventorySharing =
    [ "hygieneSelect :: k -> ((k, Int), (t, [Bool])) -> ((k, Int), (t, [Bool])) -> (Int, Int)"
    , "hygieneSelect _ ((_,x),_) ((_,y),_) = (x,y)"
    , "hygieneViews :: forall a t. Integral a => a -> t -> Int -> (Int, Int)"
    , "hygieneViews seed id count ="
    , "  let helper key ="
    , "        let shared :: ((a, Int), (t, [Bool]))"
    , "            shared = ((15 `quot` 3, count), (id, []))"
    , "        in hygieneSelect key shared shared"
    , "  in helper seed"
    , "hygieneNativeSelect :: k -> ((k, Int), (t, [Bool])) -> ((k, Int), (t, [Bool])) -> (Int, Int)"
    , "hygieneNativeSelect _ ((_,x),_) ((_,y),_) = (x,y)"
    , "hygieneNativeViews :: forall a t. Integral a => a -> t -> Int -> (Int, Int)"
    , "hygieneNativeViews seed id count ="
    , "  let go :: forall z. z -> (Int,Int)"
    , "      go _ ="
    , "        let shared :: ((a,Int),(t,[Bool]))"
    , "            shared = ((15 `quot` 3,count),(id,[]))"
    , "        in hygieneNativeSelect seed shared shared"
    , "  in if count == 0 then go True else go 'c'"
    ]

supportNames :: FilePath -> IO ()
supportNames root = do
    names <- supportInventory root
    forM_ names $ \name -> forM_ (collisionSources name) $ \(namespace, suffix, source) -> do
        let actual = mkOccName namespace (translated namespace suffix source)
        when (actual `elem` names) $
            fail ("generated public name collides with support: " ++ Occ.occNameString name)
    sourceSymbols root "support" (map Occ.occNameString names)
    let witnesses = nub ([source | name <- names, (_, _, source) <- collisionSources name]
            ++ concatMap helperSources names)
    putStrLn ("Actual suffix collision witnesses: " ++ show witnesses)
    sourceSymbols root "support-collision" witnesses

helperSources :: Occ.OccName -> [String]
helperSources name =
    [ source
    | prefix <- ["gen", "shrink"]
    , Just rest <- [stripPrefix prefix (Occ.occNameString name)]
    , Just middle <- [stripPrefix (reverse "Demand") (reverse rest)]
    , let source = reverse middle
    , c : cs <- [source], isUpper c, all identifierChar cs
    ]

collisionSources :: Occ.OccName -> [(NameSpace, String, String)]
collisionSources name =
    [ (namespace, suffix, reverse rest)
    | suffix <- if Occ.isVarOcc name then ["M"] else ["T", "D"]
    , Just rest <- [stripPrefix (reverse suffix) (reverse (Occ.occNameString name))]
    , not (null rest), all identifierChar rest
    , let namespace = Occ.occNameSpace name
    ]

identifierChar :: Char -> Bool
identifierChar c = isAlphaNum c || c `elem` "_'"

runtimeNames :: FilePath -> IO ()
runtimeNames root = do
    names <- exportsOf Nothing
        ["Memorist.Memorist", "Memorist.Data.List", "Memorist.Example.List"]
    putStrLn ("Runtime export occurrences observed: " ++ show (length names))
    sourceSymbols root "runtime" (map Occ.occNameString names)

runtimeCollisions :: FilePath -> IO ()
runtimeCollisions root = do
    names <- exportsOf Nothing
        ["Memorist.Memorist", "Memorist.Data.List", "Memorist.Example.List"]
    sourceSymbols root "runtime-collision"
        (nub [name | symbol <- names, (_, _, name) <- collisionSources symbol])

sourceSymbols :: FilePath -> String -> [String] -> IO ()
sourceSymbols root label originals = do
    unless (all valid originals) $
        fail ("catalogue contains untested source syntax: " ++ show (filter (not . valid) originals))
    putStrLn (label ++ ": " ++ show (length names) ++ " source spellings, including primes")
    forM_ (chunks 16 names) $ \batch -> specimen root label $ \source output ->
        ( unlines (["module " ++ source ++ " where", "import qualified Prelude as P"]
            ++ concatMap declaration batch)
        , unlines (observerHeader source output
            ++ ["main :: IO ()", "main = do"]
            ++ concat [observe index name | (index, name) <- zip [1 :: Int ..] batch])
        )
  where
    names = nub [variant | name <- originals, variant <- [name, name ++ "'"]]
    valid (c:cs) = isAlpha c && all identifierChar cs
    valid [] = False
    declaration name
        | c : _ <- name, isUpper c =
            [ "data " ++ name ++ " = " ++ name ++ " P.Int"
            , unpack name ++ " :: " ++ name ++ " -> P.Int"
            , unpack name ++ " (" ++ name ++ " x) = x"
            , pack name ++ " :: P.Int -> " ++ name
            , pack name ++ " x = " ++ name ++ " x"
            ]
        | otherwise = [name ++ " :: P.Int -> P.Int", name ++ " x = x P.+ 7"]
    observe index name
        | c : _ <- name, isUpper c = datatypeObservation index name
            ++ ["  scalar \"datatype source construction\" " ++ show index ++ " (do"
                , "    x <- M.lazy (pure " ++ show index ++ ")"
                , "    box <- M.lazy (G." ++ translated varName "M" (pack name) ++ " x)"
                , "    G." ++ translated varName "M" (unpack name) ++ " box) 2"]
        | otherwise = ["  scalar " ++ show name ++ " (S." ++ name ++ " 5)"
            ++ " (G." ++ translated varName "M" name ++ " =<< M.lazy (pure 5)) 1"]
    pack = ("hygienePack" ++)
    unpack = ("hygieneUnpack" ++)

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks size xs = first : chunks size rest
  where
    (first, rest) = splitAt size xs

localNames :: FilePath -> IO ()
localNames root = do
    support <- supportInventory root
    let names = nub (["pure", "condition", "condition'", "condition''", "negate", "id",
            "error", "operand", "guardResult", "matched", "arg0", "field0", "lhs", "rhs",
            "a", "b", "f", "ta", "tb", "tf", "tx"]
            ++ [Occ.occNameString n | n <- support, Occ.isVarOcc n])
    specimen root "locals" $ \source output ->
        ( unlines (["module " ++ source ++ " where", "import qualified Prelude as P"]
            ++ concat [declaration i name | (i, name) <- zip [0 :: Int ..] names])
        , unlines (observerHeader source output ++ ["main :: IO ()", "main = do"]
            ++ [ "  scalar " ++ show (show (fn i, value)) ++ " (S." ++ fn i ++ " (" ++ show value
                ++ ")) (G." ++ translated varName "M" (fn i)
                ++ " =<< M.lazy (pure (" ++ show value ++ "))) 1"
               | i <- [0 .. length names - 1], value <- [5 :: Int, -3]]
            ++ ["  scalar \"support reference under source binder\" 12 (G."
                ++ translated varName "M" (foldFn i) ++ " =<< M.lazy (pure 5)) 2"
                | i <- [0 .. length names - 1]])
        )
  where
    fn i = "inspect" ++ show i
    foldFn i = "foldUnder" ++ show i
    declaration i name =
        [fn i ++ " :: P.Int -> P.Int"
        , fn i ++ " " ++ name ++ " = if " ++ name ++ " P.> 0 then "
            ++ name ++ " P.+ 7 else -" ++ name
        , foldFn i ++ " :: P.Int -> P.Int"
        , foldFn i ++ " " ++ name ++ " = P.foldr (P.+) " ++ name ++ " (P.Just 7)"
        ]

symbolNames :: FilePath -> IO ()
symbolNames root = specimen root "symbols" $ \source output ->
    ( unlines
        [ "{-# LANGUAGE TypeOperators, MagicHash #-}"
        , "module " ++ source ++ " where"
        , "import qualified Prelude as P"
        , "(+++) :: P.Int -> P.Int -> P.Int"
        , "x +++ y = x P.+ y"
        , "operatorM_43_43_43 :: P.Int -> P.Int"
        , "operatorM_43_43_43 x = x P.+ 9"
        , "data (:+:) = (:+:) P.Int"
        , "data ConstructorT_58_43_58 = ConstructorT_58_43_58 P.Int"
        , "data Operator_58_43_58 = Operator_58_43_58 P.Int"
        , "data Symbol = Symbol P.Int"
        , "data Symbol' = Symbol' P.Int"
        , "work# :: P.Int -> P.Int"
        , "work# x = x P.+ 11"
        , "observe :: P.Int -> P.Int"
        , "observe x = x +++ operatorM_43_43_43 x"
        ]
    , unlines (observerHeader source output ++
        ["main :: IO ()", "main = do"
        , "  scalar \"symbol\" (S.observe 4)"
            ++ " (G." ++ translated varName "M" "observe" ++ " =<< M.lazy (pure 4)) 3"
        , "  scalar \"hash name\" 15"
            ++ " (G." ++ translated varName "M" "work#" ++ " =<< M.lazy (pure 4)) 1"]
        ++ concatMap (uncurry datatypeObservation)
            (zip [1..] [":+:", "ConstructorT_58_43_58", "Operator_58_43_58", "Symbol", "Symbol'"]))
    )

selectorNames :: FilePath -> IO ()
selectorNames root = do
    names <- supportInventory root
    let fields = nub (["map", "pure"] ++ [source | name <- names,
            (namespace, _, source) <- collisionSources name, namespace == varName])
    specimen root "selectors" $ \source output ->
        ( unlines (["module " ++ source ++ " where", "import qualified Prelude as P"]
            ++ concat
                [ ["data " ++ record i ++ " = " ++ record i ++ " { " ++ name ++ " :: P.Int }"]
                | (i, name) <- zip [0 :: Int ..] fields])
        , unlines (observerHeader source output ++ ["main :: IO ()", "main = do"]
            ++ concat
                [ ["  scalar " ++ show name ++ " " ++ show (i + 11) ++ " (do"
                  , "    x <- M.lazy (pure " ++ show (i + 11) ++ ")"
                  , "    r <- M.lazy (pure (G." ++ translated dataName "T" (record i) ++ " x))"
                  , "    G." ++ translated varName "M" name ++ " r) 1"]
                | (i, name) <- zip [0 :: Int ..] fields])
        )
    specimen root "selector-namespaces" $ \source output ->
        ( unlines ["module " ++ source ++ " where", "import qualified Prelude as P"
            , "data Foldable = Foldable { map :: P.Int, pure :: P.Int }"
            , "data Foldable' = Foldable' { map' :: P.Int }"
            , "observe :: P.Int -> P.Int"
            , "observe x = map (Foldable x 9) P.+ map' (Foldable' x)"
            ]
        , unlines (observerHeader source output ++
            ["main :: IO ()", "main = do"
            , "  scalar \"selectors\" (S.observe 4)"
                ++ " (G." ++ translated varName "M" "observe" ++ " =<< M.lazy (pure 4)) 3"])
        )
  where
    record i = "FieldSample" ++ show i

alphaNames :: FilePath -> IO ()
alphaNames root = forM_ [101, 709, 3181 :: Int] $ \seed -> do
    let token = show ((seed * 1664525 + 1013904223) `mod` 2147483647)
        fn = "compute" ++ token
        typ = "Parcel" ++ token
        local = "condition" ++ replicate (seed `mod` 3) '\''
    specimen root ("alpha-" ++ token) $ \source output ->
        ( unlines ["module " ++ source ++ " where", "import qualified Prelude as P"
            , "data " ++ typ ++ " = " ++ typ ++ " P.Int"
            , fn ++ " :: P.Int -> P.Int"
            , fn ++ " " ++ local ++ " = let step y = y P.+ 2; saved = step " ++ local ++ " in"
            , "  if saved P.> 0 then saved P.+ saved else -saved"
            ]
        , unlines (observerHeader source output ++ ["main :: IO ()", "main = do"]
            ++ [ "  scalar \"alpha independent value/cost\" " ++ show (answer value)
                 ++ " (G." ++ translated varName "M" fn
                 ++ " =<< M.lazy (pure (" ++ show value ++ "))) 2"
               | value <- [-8, 0, 6 :: Int]]
            ++ datatypeObservation seed typ)
        )
  where
    answer x = if x + 2 > 0 then 2 * (x + 2) else negate (x + 2)

templateCaptures :: FilePath -> IO ()
templateCaptures root = specimen root "captures" $ \source output ->
    ( unlines
        ["module " ++ source ++ " where"
        , "import qualified Prelude as P"
        , "positive :: P.Int -> P.Bool"
        , "positive x = x P.> 0"
        , "branch :: P.Int -> P.Int -> P.Int -> P.Int"
        , "branch condition condition' condition'' ="
        , "  if positive condition then"
        , "    if positive condition' then condition'' else condition"
        , "  else condition'"
        , "danger :: P.Int -> P.Int"
        , "danger error = if positive error then P.error \"intentional\" else error"
        , "matching :: P.Int -> P.Int"
        , "matching negate = case negate of { -1 -> 17; operand -> -operand }"
        ]
    , unlines (observerHeader source output ++
        ["main :: IO ()", "main = do"
        , "  scalar \"nested template\" 19 (do"
        , "    x <- M.lazy (pure 1); y <- M.lazy (pure 2); z <- M.lazy (pure 19)"
        , "    G." ++ translated varName "M" "branch" ++ " x y z) 3"
        , "  scalar \"else template\" 2 (do"
        , "    x <- M.lazy (pure (-1)); y <- M.lazy (pure 2); z <- M.lazy (pure 19)"
        , "    G." ++ translated varName "M" "branch" ++ " x y z) 2"
        , "  scalar \"error capture\" (-5) (G." ++ translated varName "M" "danger"
            ++ " =<< M.lazy (pure (-5))) 2"
        , "  scalar \"negative pattern\" 17 (G." ++ translated varName "M" "matching"
            ++ " =<< M.lazy (pure (-1))) 1"
        , "  scalar \"negate capture\" (-4) (G." ++ translated varName "M" "matching"
            ++ " =<< M.lazy (pure 4)) 1"])
    )

sharingNames :: FilePath -> IO ()
sharingNames root = specimen root "sharing" $ \source output ->
    ( unlines (["{-# LANGUAGE ScopedTypeVariables #-}", "module " ++ source ++ " where"]
        ++ inventorySharing)
    , unlines (observerHeader source output ++ ["main :: IO ()", "main = do"]
        ++ concat
            [ [ "  scalar " ++ show name ++ " " ++ show (2 * value) ++ " (do"
              , "    a <- M.lazy (pure (4 :: Int))"
              , "    b <- M.lazy (pure True)"
              , "    n <- M.lazy (pure " ++ show value ++ ")"
              , "    pair <- G." ++ translated varName "M" name ++ " a b n"
              , "    case pair of M.PairT x y -> (+) <$> M.force x <*> M.force y) 3"
              ]
            | name <- ["hygieneViews", "hygieneNativeViews"], value <- [0, 6 :: Int]])
    )

runProcess :: ExternalDiagnostic -> FilePath -> String -> FilePath -> [String] -> IO ()
runProcess origin sandbox label program arguments = do
    result <- readLoggedProcess context (sandbox </> (label ++ ".log")) program arguments
    _ <- requireProcessSuccess origin context result
    pure ()
  where
    context = label ++ " in " ++ sandbox
