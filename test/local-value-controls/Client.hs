{-# LANGUAGE FlexibleContexts, TypeFamilies #-}
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified LocalValueOrigin as P
import qualified LocalValueTarget as G
import qualified Memorist.Memorist as M

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

ticks :: M.Demand a => M.MemoristM a -> Integer
ticks action =
    let result = M.eval1 action
    in M.toInteger (M.calcCost result (M.fullDemand (M.value result)))

forcePair :: Bool -> M.PairT a a -> M.MemoristM a
forcePair twice (M.PairT left right) = do
    first <- M.force left
    if twice then M.force right else pure first

sameName :: M.PairT a a -> Bool
sameName (M.PairT left right) = M.tname left == M.tname right

-- This is the specified uniform local allocation rule, not a translator snapshot.
aliasReference :: Int -> M.MemoristM (M.PairT Int Int)
aliasReference input = do
    M.tick
    saved <- M.lazy (M.tick >> pure (2 * input + 3))
    alias <- M.lazy (M.force saved)
    pure (M.PairT saved alias)

pair ::
    (M.Repr a, M.Rep a ~ a, M.Demand a, Eq a, Show a) =>
    Bool -> String -> (a, a) -> (Integer, Integer) ->
    M.MemoristM (M.PairT a a) -> IO ()
pair expectedIdentity label expected (entryTicks, forcedTicks) action = do
    let actual = M.abstract (M.value (M.eval1 action))
        base = ticks (action >> pure (0 :: Int))
        once = ticks (action >>= forcePair False)
        twice = ticks (action >>= forcePair True)
        identity = sameName (M.value (M.eval1 action))
        context = label ++ ": " ++ show (actual, base, once, twice, identity)
    assert (context ++ ": pure/abstract value") (actual == expected)
    assert (context ++ ": entry and first-force ticks")
        (base == entryTicks && once == forcedTicks && ticks action == forcedTicks)
    assert (context ++ ": second force adds zero ticks") (twice == once)
    assert (context ++ ": uniform local-allocation identity") (identity == expectedIdentity)
    print (label, actual, base, once, twice, identity)

scalar :: String -> Int -> Integer -> M.MemoristM Int -> IO ()
scalar label expected expectedTicks action = do
    let actual = M.value (M.eval1 action)
        cost = ticks action
    assert (label ++ ": value/ticks") (actual == expected && cost == expectedTicks)
    print (label, actual, cost)

bottom :: String -> Int -> IO ()
bottom label value = do
    outcome <- try (evaluate value) :: IO (Either SomeException Int)
    case outcome of
        Left _ -> putStrLn (label ++ ": bottom")
        Right actual -> fail (label ++ ": expected bottom, got " ++ show actual)

main :: IO ()
main = do
    -- Zero-arity top-level values have no function-entry tick.
    pair True "owner arity 0" P.namedZero (0, 1) G.namedZeroM
    forM_ [-4, 0, 7] $ \input -> do
        let run :: (M.Th Int -> M.MemoristM a) -> M.MemoristM a
            run function = M.lazy (pure input) >>= function
            two function = do
                left <- M.lazy (pure input)
                right <- M.lazy (pure (input + 2))
                function left right
            three function = do
                first <- M.lazy (pure input)
                second <- M.lazy (pure (input + 2))
                third <- M.lazy (pure (input - 1))
                function first second third
            aliasIdentity = sameName (M.value (M.eval1 (aliasReference input)))
        scalar "monomorphic outer-scoped error" (P.monoBottom input) 1 (run G.monoBottomM)
        scalar "monomorphic undefined" (P.monoUndefined input) 1 (run G.monoUndefinedM)
        pair True "captured Num Int" (P.capturedNum input) (1, 2) (run G.capturedNumM)
        pair aliasIdentity "value alias" (P.aliasPair input) (1, 2) (run G.aliasPairM)
        pair True "arbitrary calls and case" (P.arbitraryCallCase input) (1, 4)
            (run G.arbitraryCallCaseM)
        pair True "strict local" (P.strictPair input) (2, 2) (run G.strictPairM)
        pair True "polymorphic and constrained named functions" (P.namedPair input) (1, 4)
            (run G.namedPairM)
        pair True "owner/named arity 2" (P.namedTwo input (input + 2)) (1, 3)
            (two G.namedTwoM)
        pair True "owner/named arity 3" (P.namedThree input (input + 2) (input - 1)) (1, 3)
            (three G.namedThreeM)
        pair True "shadowed scoped type locals" (P.scopedNamed input) (2, 3)
            (run G.scopedNamedM)
    forM_ [-1.25, 0, 3.5] $ \input -> do
        pair True "captured Num Double" (P.capturedNum input) (1, 2)
            (M.lazy (pure (input :: Double)) >>= G.capturedNumM)
        pair True "captured Num Float" (P.capturedNum (realToFrac input :: Float)) (1, 2)
            (M.lazy (pure (realToFrac input :: Float)) >>= G.capturedNumM)
    let emptyAction :: M.MemoristM (M.Rep [Int])
        emptyAction = G.topEmptyM
        maybeAction :: M.MemoristM (M.Rep (Maybe Double))
        maybeAction = G.topMaybeM
        numericAction :: M.MemoristM Double
        numericAction = G.topNumericM
        fractionalAction :: M.MemoristM Float
        fractionalAction = G.topFractionalM
        empty = M.abstract (M.value (M.eval1 emptyAction)) :: [Int]
        optional = M.abstract (M.value (M.eval1 maybeAction)) :: Maybe Double
        numeric = M.value (M.eval1 numericAction) :: Double
        fractional = M.value (M.eval1 fractionalAction) :: Float
    assert "generalized top-level values"
        (empty == P.topEmpty && optional == P.topMaybe &&
         numeric == P.topNumeric && fractional == P.topFractional)
    assert "constructor/primitive top-level actions add no entry ticks"
        (ticks emptyAction == 0 && ticks maybeAction == 0 &&
         ticks numericAction == 0 && ticks fractionalAction == 0)
    print ("top actions", empty, optional, numeric, fractional)
    bottom "strict pure local" (P.strictBottom 1)
    bottom "strict translated local" (M.value (M.eval1 (M.lazy (pure 1) >>= G.strictBottomM)))
    putStrLn "PASS local-value laws"
