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

module ListsM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Example.List as ML
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Common: foldable support ====

class FoldableT t where
  foldrT ::
    M.Th (M.Th a -> M.Th b -> M.MemoristM b)
    -> M.Th b -> M.Th (t a) -> M.MemoristM b
  foldlT ::
    M.Th (M.Th b -> M.Th a -> M.MemoristM b)
    -> M.Th b -> M.Th (t a) -> M.MemoristM b
  concatMapT ::
    M.Th (M.Th a -> M.MemoristM (L.ListT b))
    -> M.Th (t a) -> M.MemoristM (L.ListT b)
  concatMapT tf txs
    = do M.tick
         callback <- M.lazy
                       (Prelude.pure
                          (\ x rest
                             -> do f <- M.force tf
                                   ys <- M.lazy (f x)
                                   ML.appendM ys rest))
         nil <- M.lazy (Prelude.pure L.NilT)
         foldrT callback nil txs

instance FoldableT L.ListT where
  foldrT = ML.foldrM
  foldlT = ML.foldlM
  concatMapT = ML.concatMapM

instance FoldableT M.MaybeT where
  foldrT tf z txs
    = do M.tick
         xs <- M.force txs
         (case xs of
            M.NothingT -> M.force z
            M.JustT x
              -> do f <- M.force tf
                    f x z)
  foldlT tf z txs
    = do M.tick
         xs <- M.force txs
         (case xs of
            M.NothingT -> M.force z
            M.JustT x
              -> do f <- M.force tf
                    f z x)

instance FoldableT (M.PairT c) where
  foldrT tf z txs
    = do M.tick
         xs <- M.force txs
         (case xs of
            M.PairT _ x
              -> do f <- M.force tf
                    f x z)
  foldlT tf z txs
    = do M.tick
         xs <- M.force txs
         (case xs of
            M.PairT _ x
              -> do f <- M.force tf
                    f z x)

-- ==== Module-specific: translated bindings from Lists ====

singletonM :: forall (a :: Type). M.Th a -> M.MemoristM (L.ListT a)
singletonM x
  = do (M.tick :: M.MemoristM ())
       L.ConsT x <$> M.lazy (Prelude.pure L.NilT)

concatMapSingletonM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
concatMapSingletonM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure singletonM)
       concatMapT arg0 xs

reverseAccM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
reverseAccM xs
  = do (M.tick :: M.MemoristM ())
       let rev arg0 acc
             = do (M.tick :: M.MemoristM ())
                  matched <- M.force arg0
                  (case matched of
                     L.NilT -> M.force acc
                     L.ConsT y ys
                       -> do arg3 <- M.lazy (Prelude.pure (L.ConsT y acc))
                             rev ys arg3)
       arg1 <- M.lazy (Prelude.pure L.NilT)
       rev xs arg1

appendM ::
  forall (a :: Type).
  M.Th (L.ListT a) -> M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
appendM arg0 ys
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> M.force ys
          L.ConsT x xs -> L.ConsT x <$> M.lazy (appendM xs ys))

reverseNaiveM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
reverseNaiveM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure L.NilT
          L.ConsT x xs
            -> do arg0' <- M.lazy (reverseNaiveM xs)
                  arg1 <- M.lazy (L.ConsT x <$> M.lazy (Prelude.pure L.NilT))
                  appendM arg0' arg1)

concatRightM ::
  forall (a :: Type).
  M.Th (L.ListT (L.ListT a)) -> M.MemoristM (L.ListT a)
concatRightM xss
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure appendM)
       arg1 <- M.lazy (Prelude.pure L.NilT)
       foldrT arg0 arg1 xss

concatOfMapSingletonM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
concatOfMapSingletonM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (do arg1 <- M.lazy (Prelude.pure singletonM)
                     ML.mapMM arg1 xs)
       concatRightM arg0

concatLeftM ::
  forall (a :: Type).
  M.Th (L.ListT (L.ListT a)) -> M.MemoristM (L.ListT a)
concatLeftM xss
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure appendM)
       arg1 <- M.lazy (Prelude.pure L.NilT)
       foldlT arg0 arg1 xss

takeM ::
  forall (a :: Type).
  M.Th Int -> M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
takeM n arg0
  = do (M.tick :: M.MemoristM ())
       nValue <- M.force (n :: M.Th Int)
       if nValue <= (0 :: Int) then
           Prelude.pure L.NilT
       else
           do matched <- M.force arg0
              (case matched of
                 L.NilT -> Prelude.pure L.NilT
                 L.ConsT x xs
                   -> L.ConsT x
                        <$>
                          (do arg4 <- M.lazy (Prelude.pure (nValue - (1 :: Int)))
                              M.lazy (takeM arg4 xs)))

repeatM :: forall (a :: Type). M.Th a -> M.MemoristM (L.ListT a)
repeatM x
  = do (M.tick :: M.MemoristM ())
       L.ConsT x <$> M.lazy (repeatM x)

replicateM ::
  forall (a :: Type). M.Th Int -> M.Th a -> M.MemoristM (L.ListT a)
replicateM n x
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy (repeatM x)
       takeM (n :: M.Th Int) arg1

secondM :: forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM a
secondM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.ConsT _ field0
            -> do matched' <- M.force field0
                  (case matched' of
                     L.ConsT x _ -> M.force x
                     _ -> Prelude.error "source pattern match failure")
          _ -> Prelude.error "source pattern match failure")

streamM ::
  forall (t :: Type). Num t => M.Th t -> M.MemoristM (L.ListT t)
streamM n
  = do (M.tick :: M.MemoristM ())
       (let
          compute0
            = do arg2 <- M.lazy
                           (do arg4 <- M.lazy (Prelude.pure 1)
                               nValue <- M.force n
                               rhs <- M.force arg4
                               Prelude.pure (nValue + rhs))
                 streamM arg2
        in L.ConsT n <$> M.lazy compute0)

observeM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
observeM n
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (streamM n)
       secondM arg0

restM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
restM n
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (do arg1 <- M.lazy (streamM n)
                     ML.tailM arg1)
       ML.headM arg0

alwaysM :: forall (p :: Type). M.Th p -> M.MemoristM Bool
alwaysM x
  = do (M.tick :: M.MemoristM ())
       (Prelude.pure True :: M.MemoristM Bool)

filteredM :: forall (a :: Type). M.Th a -> M.MemoristM a
filteredM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (do arg1 <- M.lazy (Prelude.pure alwaysM)
                     arg2 <- M.lazy
                               (L.ConsT x
                                  <$> M.lazy (Prelude.pure (Prelude.error "source undefined")))
                     ML.filterM arg1 arg2)
       ML.headM arg0

addM ::
  forall (a :: Type). Num a => M.Th a -> M.Th a -> M.MemoristM a
addM x y
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force x
       yValue <- M.force y
       Prelude.pure (xValue + yValue)

foldedM ::
  forall (t :: Type -> Type) (b :: Type).
  (FoldableT t, Num b) => M.Th (t b) -> M.MemoristM b
foldedM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure addM)
       arg1 <- M.lazy (Prelude.pure 0)
       foldrT arg0 arg1 xs

summedFromLeftM ::
  forall (a :: Type). Num a => M.Th a -> M.MemoristM a
summedFromLeftM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure addM)
       arg1 <- M.lazy (Prelude.pure 0)
       arg2 <- M.lazy
                 (L.ConsT x <$> M.lazy (L.ConsT x <$> M.lazy (Prelude.pure L.NilT)))
       foldlT arg0 arg1 arg2

zippedM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
zippedM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (do arg1 <- M.lazy (Prelude.pure addM)
                     arg2 <- M.lazy
                               (L.ConsT x
                                  <$> M.lazy (Prelude.pure (Prelude.error "source undefined")))
                     arg3 <- M.lazy
                               (L.ConsT x
                                  <$> M.lazy (Prelude.pure (Prelude.error "source undefined")))
                     ML.zipWithM arg1 arg2 arg3)
       ML.headM arg0

bumpM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
bumpM x
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy (Prelude.pure 1)
       xValue <- M.force x
       rhs <- M.force arg1
       Prelude.pure (xValue + rhs)

mappedM ::
  forall (b :: Type).
  Num b => M.Th (L.ListT b) -> M.MemoristM (L.ListT b)
mappedM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure bumpM)
       ML.mapMM arg0 xs

mapBumpUnfusedM ::
  forall (a :: Type).
  Num a => M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
mapBumpUnfusedM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (Prelude.pure bumpM)
       arg1 <- M.lazy
                 (do arg2 <- M.lazy (Prelude.pure bumpM)
                     ML.mapMM arg2 xs)
       ML.mapMM arg0 arg1

mapBumpFusedM ::
  forall (a :: Type).
  Num a => M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
mapBumpFusedM xs
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (Prelude.pure
                    (\ partial
                       -> do partial' <- M.lazy (bumpM partial)
                             bumpM partial'))
       ML.mapMM arg0 xs
