module Case (probes) where

import Control.Monad (replicateM_, (>=>))
import qualified Example as Source
import Generated (NestedT(..), PacketT(..), branchM, deepM, sampleM, shallowM)
import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import ReferenceSupport

probes :: [Probe]
probes =
    [ scalarSource "sample/value-and-cost" (const Source.sample) (const sampleM)
    -- From zero: value 7, one entry tick, and zero-cost uses at [0], [0,0],
    -- [0,0,0], [0,0,0,0] for the argument, More child, End field and head.
    -- The next caller name is [1]. Compare the entire run, including the set.
    , snapshot "sample/full-run" (const (M.runM sampleM M.nzero))
    , snapshot "sample/full-run-from-nested-name"
        (const (M.runM sampleM (M.nnext (M.nshift (M.fromInt 17)))))
    , scalarSource "branch/second-cell-skips-failure" sourceSecond selected
    , snapshot "branch/selected-sibling-paths" (\s -> M.runM (selected s) M.nzero)
    , failure "branch/first-cell-demands-failure" (branchItems >=> forceHead)
    ] ++ concatMap nestChecks
        [("shallow", Source.shallow, shallowM), ("deep", Source.deep, deepM)]

type Builder = M.Th Int -> M.MemoristM (NestedT (L.ListT Int))

nestChecks :: (String, Int -> Source.Nested [Int], Builder) -> [Probe]
nestChecks (label, source, make) =
    [ scalarSource (label ++ "/both-heads") (sum . unwrap . source . number) $ \s -> do
        (_, heads) <- fields s
        sum <$> mapM M.force heads
    , snapshot (label ++ "/forwarded-head-names") $ \s ->
        M.runM (names <$> fields s) M.nzero
    ]
  where
    fields s = do
        x <- costed (width s + 1) (number s)
        heads <- make x >>= unwrapHeads
        pure (x, heads)
    names (x, heads) = (M.tname x, map M.tname heads)
    unwrap (Source.More child) = unwrap child
    unwrap (Source.End xs) = xs

unwrapHeads :: NestedT (L.ListT Int) -> M.MemoristM [M.Th Int]
unwrapHeads (MoreT child) = M.force child >>= unwrapHeads
unwrapHeads (EndT items) = M.force items >>= heads
  where
    heads L.NilT = pure []
    heads (L.ConsT x xs) = (x :) <$> (M.force xs >>= heads)

costed :: Int -> Int -> M.MemoristM (M.Th Int)
costed ticks x = M.lazy (replicateM_ ticks M.tick >> pure x)

option :: Sample -> Maybe Int
option s = if leftDemand s then Just (other s) else Nothing

sourceSecond :: Sample -> Int
sourceSecond s = case snd (Source.contents (Source.branch (option s) (number s))) of
    _ : x : _ -> x
    _ -> error "expected a second cell"

-- The option and outer argument take caller names 0 and 1. The payload of
-- the record is its second allocation [3]; the list in that pair is [1,3],
-- and its tail is [1,1,3]. Their unselected siblings must be absent from usage.
branchItems :: Sample -> M.MemoristM (L.ListT Int)
branchItems s = do
    choice <- M.lazy $ do
        M.tick
        case option s of
            Just x -> M.JustT <$> costed (width s + 1) x
            Nothing -> pure M.NothingT
    outer <- costed (width s + 2) (number s)
    PacketT _ pair <- branchM choice outer
    M.PairT _ items <- M.force pair
    M.force items

selected :: Sample -> M.MemoristM Int
selected s = do
    items <- branchItems s
    case items of
        L.ConsT _ tailThunk -> M.force tailThunk >>= forceHead
        L.NilT -> error "expected a nonempty list"

forceHead :: L.ListT Int -> M.MemoristM Int
forceHead (L.ConsT x _) = M.force x
forceHead L.NilT = error "expected a head"
