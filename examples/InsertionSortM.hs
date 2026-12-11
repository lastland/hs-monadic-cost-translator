{-# LANGUAGE
    TypeFamilies,
    FlexibleInstances,
    FlexibleContexts,
    UndecidableInstances,
    RankNTypes,
    KindSignatures,
    NoMonoLocalBinds #-}
-- Runtime-owned types require local instances; generic dictionaries retain intentional constraints.
{-# OPTIONS_GHC -Wno-orphans -Wno-simplifiable-class-constraints #-}

module InsertionSortM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Common: scalar support ====

class Scalar a

instance Scalar Int

instance Scalar Integer

instance Scalar Bool

instance Scalar Float

instance Scalar Double

instance Scalar Char

instance Scalar ()

-- ==== Module-specific: translated bindings from InsertionSort ====

insertM ::
  forall (a :: Type).
  (Ord a, Scalar a) =>
  M.Th a -> M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
insertM x ys
  = do (M.tick :: M.MemoristM ())
       matched <- M.force ys
       (case matched of
          L.NilT -> L.ConsT x <$> M.lazy (Prelude.pure L.NilT)
          L.ConsT y rest
            -> do xValue <- M.force x
                  yValue <- M.force y
                  if xValue <= yValue then
                      Prelude.pure (L.ConsT x ys)
                  else
                      L.ConsT y <$> M.lazy (insertM x rest))

insertionSortM ::
  forall (a :: Type).
  (Ord a, Scalar a) => M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
insertionSortM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure L.NilT
          L.ConsT x xs
            -> do arg1 <- M.lazy (insertionSortM xs)
                  insertM x arg1)
