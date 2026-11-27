module Generated (NestedT(..), PacketT(..), sampleM, shallowM, deepM, branchM) where

import qualified Memorist.Data.List as L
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

shallowM, deepM :: M.Th Int -> M.MemoristM (NestedT (L.ListT Int))
shallowM x = M.tick >> nest 1 (spine [x, x])
deepM x = M.tick >> nest 5 (spine [x, x])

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
