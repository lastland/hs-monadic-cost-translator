module Case (probes) where

import Control.Monad (replicateM_, (>=>))
import qualified Example as Source
import Generated
    ( NestedT(..), PacketT(..), alternatingShortM, alternatingLongM, branchM, computedFieldM, deepM, functionalFieldM, longListM
    , mixedM, negateShortM, negateLongM, queueFieldM, scalarShortM, scalarLongM, sampleM, scopedFieldM
    , selectorFieldM, signedSelectorFieldM, shallowM, siblingArgumentsM, unstampedM
    )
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
    , snapshot "mixed/fresh-stamp-and-forwarded-contents" $ \s ->
        M.runM (do
            x <- costed (width s + 1) (number s)
            PacketT stamp contents <- mixedM x
            a <- M.force stamp
            b <- M.force contents
            pure (a, b, M.tname stamp, M.tname contents)) M.nzero
    , snapshot "missing-field/skip" $ \s -> M.runM (do
        PacketT missing contents <- unstamped s
        value <- M.force contents
        pure (value, M.tname missing, M.tname contents)) M.nzero
    , failure "missing-field/demand" $ \s -> do
        PacketT missing _ <- unstamped s
        M.force missing
    , scalarSource "branch/second-cell-skips-failure" sourceSecond selected
    , snapshot "branch/selected-sibling-paths" (\s -> M.runM (selected s) M.nzero)
    , failure "branch/first-cell-demands-failure" (branchItems >=> forceHead)
    , demanded "computed-field/shared-input-cost" (\_ p -> M.abstract p :: (Int, (Int, Int)))
        (const M.fullDemand) computed
    , snapshot "computed-field/tag-and-sum-paths" (\s -> M.runM (computed s) M.nzero)
    , snapshot "queue-field/first-only" (\s -> M.runM (queueResult True s) M.nzero)
    , snapshot "queue-field/checked-rear" (\s -> M.runM (queueResult False s) M.nzero)
    , snapshot "selector-field/full-run" $ \s -> M.runM (do
        optionValue <- costed (width s + 1) (number s) >>= selectorFieldM
        case optionValue of
            M.JustT field -> if leftDemand s then Just <$> M.force field else pure Nothing
            M.NothingT -> error "expected selector field") M.nzero
    , scalarSource "sibling-arguments/both-heads"
        (\s -> Source.siblingArguments (number s) (other s)) siblings
    , snapshot "sibling-arguments/first-tail-only" (\s -> M.runM (siblings s) M.nzero)
    , demanded "scoped-field/both-elements-skip-input"
        (\_ v -> M.abstract v :: Maybe (Maybe [Maybe Int])) (const M.fullDemand)
        (\s -> costed (width s + 1) (error "scoped input demanded") >>= scopedFieldM)
    , scalarSource "functional-field/force-or-apply"
        (\s -> if leftDemand s then head (Source.functionalField [number s]) else 0) functional
    , snapshot "functional-field/application-paths" (\s -> M.runM (functional s) M.nzero)
    ] ++ [ snapshot label (\s -> M.runM (costed (width s + 1) (number s) >>= make) M.nzero)
         | (label, make) <-
             [ ("alternating-short/full-run", alternatingShortM), ("alternating-long/full-run", alternatingLongM)
             , ("negate-short/full-run", negateShortM), ("negate-long/full-run", negateLongM)
             , ("scalar-short/full-run", scalarShortM), ("scalar-long/full-run", scalarLongM) ]
         ] ++ signedSelectorChecks ++ concatMap nestChecks
        [ ("shallow", Source.shallow, shallowM), ("deep", Source.deep, deepM)
        , ("long-list", Source.longList, longListM) ]

type Builder = M.Th Int -> M.MemoristM (NestedT (L.ListT Int))

signedSelectorChecks :: [Probe]
signedSelectorChecks =
    [ scalarSource "signed-selector-field/full" (sourceField . number) $ \s ->
        costed (width s + 1) (number s) >>= signedSelectorFieldM >>= selectedField
    , demanded "signed-selector-field/minimal" (const isPresent) (const M.minDemand) badPacket
    , demanded "signed-selector-field/skip" (\_ _ -> ()) (\_ _ -> M.Skip)
        (M.lazy . badPacket)
    , failure "signed-selector-field/demanded-bad-input/source" $ \_ ->
        pure (sourceField (error "signed selector input demanded"))
    , failure "signed-selector-field/demanded-bad-input" (badPacket >=> selectedField)
    ]
  where
    sourceField x = case Source.signedSelectorField x of
        Just value -> value
        Nothing -> error "expected signed selector field"
    badPacket s =
        costed (width s + 1) (error "signed selector input demanded") >>= signedSelectorFieldM
    isPresent (M.JustT _) = True
    isPresent M.NothingT = False
    selectedField (M.JustT field) = M.force field
    selectedField M.NothingT = error "expected signed selector field"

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

computed :: Sample -> M.MemoristM (M.PairT Int (M.PairT Int Int))
computed s = costed (width s + 1) (number s) >>= computedFieldM

queueResult :: Bool -> Sample -> M.MemoristM Int
queueResult first s = do
    x <- costed 1 (number s)
    front <- costed 2 (error "check demanded front")
    rear <- costed 3 (other s)
    optionValue <- queueFieldM x front rear
    case optionValue of
        M.JustT pair -> do
            M.PairT left right <- M.force pair
            M.force (if first then left else right)
        M.NothingT -> error "expected queue result"

unstamped :: Sample -> M.MemoristM (PacketT Int)
unstamped s = costed (width s + 1) (number s) >>= unstampedM

siblings :: Sample -> M.MemoristM Int
siblings s = do
    x <- costed (width s + 1) (number s)
    y <- costed (width s + 2) (other s)
    siblingArgumentsM x y

-- The source strictly binds the closure even when no list element is read.
-- Only applying it may enter bump or demand the callback argument.
functional :: Sample -> M.MemoristM Int
functional s = do
    let value = if leftDemand s then number s else error "callback ran early"
    items <- M.fromPure1 functionalFieldM [value]
    if leftDemand s then forceHead items else pure 0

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
