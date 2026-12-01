module ActionAliases where

import qualified Memorist.Memorist as M

mapThunk :: (a -> b) -> M.Th a -> M.Th b
mapThunk f (M.Th n x a) = M.Th n (f x) a

selectM :: k -> M.Th a -> M.Th b -> M.MemoristM (M.PairT a b)
selectM _ x y = pure (M.PairT x y)

producer :: M.MemoristM Int
producer = M.tick >> pure 7

oneAllocation, extraAllocation, distinctViews :: k -> M.MemoristM (M.PairT Int Int)
oneAllocation key = do
    let alias = producer
    root <- M.lazy alias
    let sameRoot = root
    selectM key (mapThunk id root) (mapThunk id sameRoot)

extraAllocation key = do
    let alias = producer
        anotherAlias = alias
    root <- M.lazy anotherAlias
    _ <- M.lazy producer
    selectM key (mapThunk id root) (mapThunk id root)

distinctViews key = do
    root <- M.lazy producer
    other <- M.lazy (pure 7)
    let alias = other
    selectM key (mapThunk id root) (mapThunk id alias)

-- This duplicate is an inline operand, not the RHS of a bind statement.
applicativeDuplicate :: k -> M.MemoristM (M.PairT Int Int)
applicativeDuplicate key = do
    let alias = producer
    root <- M.lazy alias
    _ <- M.PairT root <$> M.lazy alias
    selectM key (mapThunk id root) (mapThunk id root)
