module GrammarPropertyCaller (caller) where

import Data.Char (chr)
import Data.List (intercalate)
import GrammarPropertyScalars (scalarCases)
import GrammarPropertySyntax

-- Each client imports one pure/generated pair. In particular, two generated
-- Char-support orphan instances never have to coexist in the same executable.
-- The runner compares this client's complete observations across alpha and -O.
caller :: Bool -> Spec -> String
caller alpha spec = unlines $
    ["{-# LANGUAGE FlexibleContexts, TypeFamilies #-}"
    ,"module Main where"
    ,"import Control.Exception (SomeException, evaluate, try)"
    ,"import Control.Monad (forM_, unless)"
    ,"import qualified Memorist.Memorist as M"
    ,"import qualified " ++ moduleName ns ++ " as P"
    ,"import qualified " ++ generatedModule ns ++ " as G"
    ,"ticks :: M.Demand a => M.MemoristM a -> Integer"
    ,"ticks action = let r = M.eval1 action in M.toInteger (M.calcCost r (M.fullDemand (M.value r)))"
    ,"assert :: String -> Bool -> IO ()"
    ,"assert label ok = unless ok (fail label)"
    ,"bottoms :: IO () -> IO ()"
    ,"bottoms action = do"
    ,"  result <- try action :: IO (Either SomeException ())"
    ,"  case result of { Left _ -> pure (); Right () -> fail \"forcing skipped field must expose bottom\" }"
    ] ++ observers ++
    ["checkCore :: IO ()"
    ,"checkCore = forM_ " ++ show (samples spec) ++ " $ \\n -> do"
    ,"  let actual = " ++ action1 "entry"
    ,"      expected = P." ++ fun "entry" ++ " n"
    ,"      g = " ++ action1 "shared"
    ,"      once = ticks (g >>= forceFields False)"
    ,"      twice = ticks (g >>= forceFields True)"
    ,"      base = ticks (g >> pure (0 :: Int))"
    ,"      ids = identities (M.value (M.eval1 g))"
    ,"      poisoned = " ++ action1 "poison"
    ,"      skipped = skipFields poisoned"
    ,"  assert \"abstract/value equivalence\" (M.abstract (M.value (M.eval1 actual)) == expected)"
    ,"  assert \"shared fields retain identity\" (take 1 ids == [True])"
    ,"  assert \"second shared force adds zero ticks\" (twice == once)"
    ,"  assert \"nonvacuous charged shared RHS\" (once > base)"
    ,"  assert \"shared ADT value equivalence\" (fieldsPure (M.abstract (M.value (M.eval1 g))) =="
    ,"    fieldsPure (P." ++ fun "shared" ++ " n))"
    ,"  _ <- evaluate (snd skipped)"
    ,"  assert \"Skip value\" (fst skipped == skipPure (P." ++ fun "poison" ++ " n))"
    ,"  bottoms (evaluate (M.value (M.eval1 (poisoned >>= bottomFieldValue))) >> pure ())"
    ,"  putStrLn (\"PASS core input=\" ++ show n ++ \" value=\" ++ show expected ++"
    ,"    \" ticks=\" ++ show (ticks actual) ++ \" sharing=\" ++ show (base, once, twice) ++"
    ,"    \" full=\" ++ show (ticks g) ++ \" identities=\" ++ show ids ++ \" skip=\" ++ show skipped)"
    ] ++ concatMap scalarCheck scalarCases ++
    ["main :: IO ()", "main = do", "  checkCore"] ++
    ["  check" ++ label | (label, _, _) <- scalarCases]
  where
    ns = names alpha spec
    fun = binding ns
    sh = shape spec
    vars = take (fields sh) ["a", "b", "c"]
    typ prefix suffix = unwords ((prefix ++ "." ++ typeName ns ++ suffix) :
        replicate (variables sh) "t")
    patternFor prefix con = unwords ((prefix ++ "." ++ con) : vars)
    action1 name = "(M.lazy (pure n) >>= G." ++ fun name ++ "M)"
    action2 name = "(do { x <- M.lazy (pure left); y <- M.lazy (pure right); G." ++ fun name ++ "M x y })"
    cons = take (constructors sh) (constructorNames ns)
    kept = [v | (index, v) <- zip [0..] vars, index /= bottomField spec]
    list values = "[" ++ intercalate ", " values ++ "]"
    observers =
        ["forceFields :: Bool -> " ++ typ "G" "T" ++ " -> M.MemoristM t"] ++
        ["forceFields again (" ++ patternFor "G" (con ++ "T") ++
            ") = do { first <- M.force a; if again then M.force b else pure first }"
        | con <- cons] ++
        ["identities :: " ++ typ "G" "T" ++ " -> [Bool]"] ++
        ["identities (" ++ patternFor "G" (con ++ "T") ++ ") = " ++
            list ["M.tname " ++ a ++ " == M.tname " ++ b
                | (i, a) <- zip [0 :: Int ..] vars, b <- drop (i + 1) vars]
        | con <- cons] ++
        ["bottomFieldValue :: " ++ typ "G" "T" ++ " -> M.MemoristM t"] ++
        ["bottomFieldValue (" ++ patternFor "G" (con ++ "T") ++ ") = M.force " ++
            vars !! bottomField spec | con <- cons] ++
        ["skipFields :: M.Demand t => M.MemoristM (" ++ typ "G" "T" ++ ") -> ([t], Integer)"
        ,"skipFields computation = let r = M.eval1 computation in"
        ,"  (case M.value r of { " ++ intercalate "; "
            [patternFor "G" (con ++ "T") ++ " -> " ++ list ["M.tval " ++ v | v <- kept]
            | con <- cons] ++ " },"
        ,"   M.toInteger (M.calcCost r (case M.value r of { " ++
            intercalate "; " [patternFor "G" (con ++ "T") ++ " -> " ++
                unwords (("G." ++ con ++ "D") :
                    [if index == bottomField spec then "M.Skip" else "(M.fullDemand " ++ v ++ ")"
                    | (index, v) <- zip [0..] vars]) | con <- cons] ++ " })))"
        ,"fieldsPure :: " ++ typ "P" "" ++ " -> [t]"] ++
        ["fieldsPure (" ++ patternFor "P" con ++ ") = " ++ list vars | con <- cons] ++
        ["skipPure :: " ++ typ "P" "" ++ " -> [t]"] ++
        ["skipPure (" ++ patternFor "P" con ++ ") = " ++ list kept | con <- cons]
    scalarCheck (label, ty, _) =
        ["check" ++ label ++ " :: IO ()"
        ,"check" ++ label ++ " = forM_ (" ++ inputs ty ++ " :: [(" ++ ty ++ ", " ++ ty ++ ")]) $ \\(left, right) -> do"
        ,"  let action = " ++ action2 ("shared" ++ label)
        ,"      expected = fieldsPure (P." ++ fun ("shared" ++ label) ++ " left right)"
        ,"      actual = fieldsPure (M.abstract (M.value (M.eval1 action)))"
        ,"      base = ticks (action >> pure (0 :: Int))"
        ,"      once = ticks (action >>= forceFields False)"
        ,"      twice = ticks (action >>= forceFields True)"
        ,"      ids = identities (M.value (M.eval1 action))"
        ,"      poisoned = " ++ action2 ("poison" ++ label)
        ,"      skipped = skipFields poisoned"
        ,"  assert " ++ show (label ++ " pure/abstract scalar values") ++ " (actual == expected)"
        ,"  assert " ++ show (label ++ " shared identity") ++ " (take 1 ids == [True])"
        -- Two named entries construct the ADT. Forcing the local enters the
        -- named worker once; scalar primitives add no entry ticks.
        ,"  assert " ++ show (label ++ " entry ticks") ++ " (base == 2 && once == 3)"
        ,"  assert " ++ show (label ++ " second force costs zero") ++ " (twice == once)"
        ,"  assert " ++ show (label ++ " full demand enters distinct workers once") ++
            " (ticks action == " ++ show (fields sh + 1) ++ ")"
        ,"  _ <- evaluate (snd skipped)"
        ,"  assert " ++ show (label ++ " Skip value") ++
            " (fst skipped == skipPure (P." ++ fun ("poison" ++ label) ++ " left right))"
        ,"  assert " ++ show (label ++ " partial demand enters one shared worker") ++ " (snd skipped == 3)"
        ,"  bottoms (evaluate (M.value (M.eval1 (poisoned >>= bottomFieldValue))) >> pure ())"
        ,"  putStrLn (" ++ show ("PASS scalar=" ++ label ++ " input=") ++ " ++ show (left, right) ++"
        ,"    \" value=\" ++ show expected ++ \" sharing=\" ++ show (base, once, twice) ++"
        ,"    \" full=\" ++ show (ticks action) ++ \" identities=\" ++ show ids ++ \" skip=\" ++ show skipped)"
        ]
    inputs ty = case ty of
        "Char" -> show [(character n, character (n + hi)) | n <- samples spec]
        "Bool" -> show [(even n, even (n + hi)) | n <- samples spec]
        "Double" -> fractions
        "Float" -> fractions
        _ -> show [(n, n + hi) | n <- samples spec]
      where
        (_, hi) = constants spec
        character n = chr (if n == 0 then 955 else 97 + abs n `mod` 20)
        fractions = "[" ++ intercalate ", "
            ["(" ++ show n ++ " / 2, " ++ show (n + hi) ++ " / 2)" | n <- samples spec] ++ "]"
