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

module MergeSortM where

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

-- ==== Module-specific: translated bindings from MergeSort ====

mergeM ::
  forall (a :: Type).
  (Ord a, Scalar a) =>
  M.Th (L.ListT a) -> M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
mergeM xs ys
  = do (M.tick :: M.MemoristM ())
       matched <- M.force xs
       (case matched of
          L.NilT -> M.force ys
          _ -> do matched' <- M.force ys
                  (case matched' of
                     L.NilT -> M.force xs
                     _ -> do matched'' <- M.force xs
                             (case matched'' of
                                L.ConsT x xt
                                  -> do matched''' <- M.force ys
                                        (case matched''' of
                                           L.ConsT y yt
                                             -> do xValue <- M.force x
                                                   yValue <- M.force y
                                                   if xValue <= yValue then
                                                       L.ConsT x <$> M.lazy (mergeM xt ys)
                                                   else
                                                       L.ConsT y <$> M.lazy (mergeM xs yt)
                                           _ -> Prelude.error "source pattern match failure")
                                _ -> Prelude.error "source pattern match failure")))

mergePairsM ::
  forall (a :: Type).
  (Ord a, Scalar a) =>
  M.Th (L.ListT (L.ListT a)) -> M.MemoristM (L.ListT (L.ListT a))
mergePairsM arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0 = M.force arg0
       matched <- M.force arg0
       (case matched of
          L.ConsT xs field1
            -> do matched' <- M.force field1
                  (case matched' of
                     L.ConsT ys rest
                       -> (L.ConsT <$> M.lazy (mergeM xs ys))
                            <*> M.lazy (mergePairsM rest)
                     _ -> nextEquation0)
          _ -> nextEquation0)

mergeAllM ::
  forall (a :: Type).
  (Ord a, Scalar a) =>
  M.Th (L.ListT (L.ListT a)) -> M.MemoristM (L.ListT a)
mergeAllM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure L.NilT
          L.ConsT xs field1
            -> do matched'' <- M.force field1
                  (case matched'' of
                     L.NilT -> M.force xs
                     _ -> do arg0' <- M.lazy (mergePairsM arg0)
                             mergeAllM arg0'))

splitM ::
  forall (a :: Type).
  M.Th (L.ListT a) -> M.MemoristM (L.ListT (L.ListT a))
splitM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure L.NilT
          L.ConsT x xs
            -> (L.ConsT
                  <$> M.lazy (L.ConsT x <$> M.lazy (Prelude.pure L.NilT)))
                 <*> M.lazy (splitM xs))

mergeSortM ::
  forall (a :: Type).
  (Ord a, Scalar a) => M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
mergeSortM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (splitM xs)
       mergeAllM arg0
