module Generated
    ( NestedT(..), PacketT(..), sampleM, shallowM, deepM, longListM, branchM
    , mixedM, unstampedM, computedFieldM, siblingArgumentsM, scopedFieldM, alternatingShortM, alternatingLongM, functionalFieldM
    , negateShortM, negateLongM, queueFieldM, scalarShortM, scalarLongM, selectorFieldM, signedSelectorFieldM
    ) where

import qualified Memorist.Data.List as L
import qualified Memorist.Example.List as ML
import qualified Memorist.Memorist as M

data NestedT a = EndT (M.Th a) | MoreT (M.Th (NestedT a))
data PacketT a = PacketT (M.Th Int) (M.Th a)

-- Each More suspends its child; End suspends the payload. Only entry to a
-- source function costs a tick, not traversing this description of its value.
nest :: Int -> M.MemoristM a -> M.MemoristM (NestedT a)
nest 0 payload = EndT <$> M.lazy payload
nest levels payload = MoreT <$> M.lazy (nest (levels - 1) payload)

readNestedM :: M.Th (NestedT (L.ListT Int)) -> M.MemoristM Int
readNestedM input = M.tick >> M.force input >>= openMore
  where
    openMore (MoreT child) = M.force child >>= openEnd
    openMore _ = mismatch
    openEnd (EndT items) = M.force items >>= first
    openEnd _ = mismatch
    first (L.ConsT x _) = M.force x
    first L.NilT = mismatch
    mismatch = error "expected More (End (x : _))"

sampleM :: M.MemoristM Int
sampleM = M.lazy (nest 1 (M.reprM ([7, 8, 9] :: [Int]))) >>= readNestedM

-- A list of existing thunks allocates only tails, even for repeated heads.
spine :: [M.Th a] -> M.MemoristM (L.ListT a)
spine [] = pure L.NilT
spine (x : xs) = L.ConsT x <$> M.lazy (spine xs)

shallowM, deepM, longListM :: M.Th Int -> M.MemoristM (NestedT (L.ListT Int))
shallowM x = M.tick >> nest 1 (spine [x, x])
deepM x = M.tick >> nest 5 (spine [x, x])
longListM x = M.tick >> nest 1 (spine (replicate 6 x))

mixedM :: M.Th Int -> M.MemoristM (PacketT Int)
mixedM x = do
    M.tick
    stamp <- M.lazy (pure 7)
    pure (PacketT stamp x)

selectorFieldM, signedSelectorFieldM :: M.Th Int -> M.MemoristM (M.MaybeT Int)
selectorFieldM x = do
    M.tick
    M.JustT <$> M.lazy (do
        packet <- M.lazy (pure (PacketT x x))
        M.tick
        PacketT stamp _ <- M.force packet
        M.force stamp)

-- A concrete result annotation changes neither demand nor source entry ticks.
signedSelectorFieldM = selectorFieldM

unstampedM :: M.Th Int -> M.MemoristM (PacketT Int)
unstampedM x = do
    M.tick
    missing <- M.lazy (pure (error "source missing record field"))
    pure (PacketT missing x)

branchM :: M.Th (M.MaybeT a) -> M.Th a -> M.MemoristM (PacketT (M.PairT Int (L.ListT a)))
branchM option outer = do
    M.tick
    choice <- M.force option
    case choice of
        M.JustT inner -> packet 12 11 inner [inner, inner]
        M.NothingT -> packet 13 14 outer [outer]
  where
    -- Allocation follows the record's declared fields, then each constructor's
    -- left-to-right fields. Forcing the list tail must not enter its bad head.
    packet tag left selected rest = do
        stamp <- M.lazy (pure tag)
        contents <- M.lazy $ do
            first <- M.lazy (pure left)
            items <- M.lazy $ do
                headThunk <- M.lazy (badM selected)
                tailThunk <- M.lazy (spine rest)
                pure (L.ConsT headThunk tailThunk)
            pure (M.PairT first items)
        pure (PacketT stamp contents)
    badM _ = M.tick >> pure (error "demanded first cell")

computedFieldM :: Num a => M.Th a -> M.MemoristM (M.PairT a (M.PairT Int a))
computedFieldM x = do
    M.tick
    incremented <- M.lazy $ do
        one <- M.lazy (pure 1)
        (+) <$> M.force x <*> M.force one
    -- The closed literal argument belongs to the caller; the sum argument
    -- belongs to the delayed call to tagged. Forcing that field pays its entry.
    tag <- M.lazy (pure 7)
    labelled <- M.lazy $ do
        doubled <- M.lazy ((+) <$> M.force x <*> M.force x)
        M.tick
        pure (M.PairT tag doubled)
    pure (M.PairT incremented labelled)

queueFieldM :: M.Th Int -> M.Th Int -> M.Th Int -> M.MemoristM (M.MaybeT (M.PairT Int Int))
queueFieldM x front rear = do
    M.tick
    M.JustT <$> M.lazy (M.PairT x <$> M.lazy checked)
  where
    checked = do
        batch <- M.lazy (pure (front, rear))
        M.tick -- check
        M.force batch >>= M.force . snd

siblingArgumentsM :: M.Th Int -> M.Th Int -> M.MemoristM Int
siblingArgumentsM x y = do
    M.tick
    first <- M.lazy (spine [x])
    second <- M.lazy (spine [y])
    M.tick -- readSiblings checks the end of its first list only.
    (a, end) <- cell <$> M.force first
    suffix <- M.force end
    case suffix of
        L.NilT -> do
            (b, _) <- cell <$> M.force second
            (-) <$> M.force a <*> M.force b
        L.ConsT _ _ -> error "expected a singleton"
  where
    cell (L.ConsT h t) = (h, t)
    cell L.NilT = error "expected a nonempty list"

scopedFieldM :: M.Th p -> M.MemoristM (M.MaybeT (M.MaybeT (L.ListT (M.MaybeT Int))))
scopedFieldM _ = M.tick >> M.tick >> (M.JustT <$> M.lazy inner)
  where
    inner = M.JustT <$> M.lazy
        (L.ConsT <$> M.lazy (M.tick >> pure M.NothingT) <*> M.lazy (M.reprM [Nothing :: Maybe Int]))

alternatingShortM, alternatingLongM :: M.Th Int -> M.MemoristM Int
alternatingShortM = alternating 2
alternatingLongM = alternating 5

alternating :: Int -> M.Th Int -> M.MemoristM Int
alternating layers x = M.tick >> go layers
  where
    go n = do
        box <- M.lazy (if n == 1 then pure (M.JustT x) else M.JustT <$> M.lazy (go (n - 1)))
        M.tick -- peel
        value <- M.force box
        case value of
            M.JustT field -> M.force field
            M.NothingT -> pure 0

negateShortM, negateLongM, scalarShortM, scalarLongM :: M.Th Int -> M.MemoristM Int
negateShortM = headsWith (fmap negate) 1
negateLongM = headsWith (fmap negate) 2
scalarShortM = headsWith addOne 1
scalarLongM = headsWith addOne 2

-- Negation reads its argument directly. The strict (+) reads the closed 1
-- directly, but suspends and forces the computed right operand.
addOne :: M.MemoristM Int -> M.MemoristM Int
addOne action = do
    operand <- M.lazy action
    (1 +) <$> M.force operand

headsWith :: (M.MemoristM Int -> M.MemoristM Int) -> Int -> M.Th Int -> M.MemoristM Int
headsWith wrap layers x = M.tick >> go layers
  where
    go n = do
        xs <- M.lazy $ do
            h <- if n == 0 then pure x else M.lazy (wrap (go (n - 1)))
            spine [h]
        -- On a singleton firstItem has the same entry tick and forces as head.
        ML.headM xs

functionalFieldM :: M.Th (L.ListT Int) -> M.MemoristM (L.ListT Int)
functionalFieldM xs = do
    M.tick
    box <- M.lazy (M.JustT <$> M.lazy (pure composed))
    value <- M.force box
    case value of
        M.JustT f -> do
            ready <- M.lazy (M.force f)
            callback <- M.force ready
            callback `seq` ML.mapMM ready xs
        M.NothingT -> error "expected a function"
  where
    composed x = M.lazy (bump x) >>= bump
    bump x = M.tick >> ((+ 1) <$> M.force x)
