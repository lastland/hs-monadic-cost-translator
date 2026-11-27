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

module NewtonRaphsonM where

import Prelude

import qualified Memorist.Data.List as L
import qualified Memorist.Example.List as ML
import qualified Memorist.Memorist as M
import qualified Test.QuickCheck as QC

-- ==== Common: sharing and scalar support ====

class Scalar a

instance Scalar Int

instance Scalar Integer

instance Scalar Bool

instance Scalar Float

instance Scalar Double

instance Scalar Char

instance Scalar ()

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
                       (pure
                          (\ x rest
                             -> do f <- M.force tf
                                   ys <- M.lazy (f x)
                                   ML.appendM ys rest))
         nil <- M.lazy (pure L.NilT)
         foldrT callback nil txs

instance FoldableT L.ListT where
  foldrT = ML.foldrM
  foldlT = ML.foldlM
  concatMapT = ML.concatMapM

instance FoldableT M.MaybeT where
  foldrT tf z txs
    = do M.tick
         xs <- M.force txs
         case xs of
           M.NothingT -> M.force z
           M.JustT x
             -> do f <- M.force tf
                   f x z
  foldlT tf z txs
    = do M.tick
         xs <- M.force txs
         case xs of
           M.NothingT -> M.force z
           M.JustT x
             -> do f <- M.force tf
                   f z x

instance FoldableT (M.PairT c) where
  foldrT tf z txs
    = do M.tick
         xs <- M.force txs
         case xs of
           M.PairT _ x
             -> do f <- M.force tf
                   f x z
  foldlT tf z txs
    = do M.tick
         xs <- M.force txs
         case xs of
           M.PairT _ x
             -> do f <- M.force tf
                   f z x

-- ==== Common: datatype conversion and demand support ====

instance M.Repr Char where
  type Rep Char = Char
  reprM = pure
  abstract c = c

instance M.Demand Char where
  type Dem Char = Char
  fullDemand c = c

instance M.LBoundDemand Char where
  minDemand c = c

instance M.DemandArb Char where
  arbDemandFrom = pure

class M.Demand a => GeneratedDemand a where
  genDemandBudget :: Int -> a -> QC.Gen (M.Dem a)
  shrinkDemandCompatible :: a -> M.Dem a -> [M.Dem a]
  shrinkDemandCompatible _ _ = []

genField ::
  GeneratedDemand a => Int -> M.Th a -> QC.Gen (M.ThD (M.Dem a))
genField n t
  = if n <= 1 then
        pure M.Skip
    else
        QC.liftArbitrary (genDemandBudget (n - 2) (M.tval t))

shrinkField ::
  GeneratedDemand a => M.Th a -> M.ThD (M.Dem a) -> [M.ThD (M.Dem a)]
shrinkField t = QC.liftShrink (shrinkDemandCompatible (M.tval t))

arbitraryField :: QC.Arbitrary a => Int -> QC.Gen (M.ThD a)
arbitraryField n
  = if n <= 1 then
        pure M.Skip
    else
        QC.liftArbitrary (QC.resize (n - 2) QC.arbitrary)

instance GeneratedDemand Int where
  genDemandBudget _ = pure

instance GeneratedDemand Integer where
  genDemandBudget _ = pure

instance GeneratedDemand Bool where
  genDemandBudget _ = pure

instance GeneratedDemand Float where
  genDemandBudget _ = pure

instance GeneratedDemand Double where
  genDemandBudget _ = pure

instance GeneratedDemand Char where
  genDemandBudget _ = pure

instance GeneratedDemand () where
  genDemandBudget _ = pure

instance GeneratedDemand a => GeneratedDemand (L.ListT a) where
  genDemandBudget _ L.NilT = pure L.NilD
  genDemandBudget n (L.ConsT h t)
    = (L.ConsD <$> genField (n `div` 2) h) <*> genField (n `div` 2) t
  shrinkDemandCompatible (L.ConsT h t) (L.ConsD dh dt)
    = [L.ConsD d dt | d <- shrinkField h dh]
        ++ [L.ConsD dh d | d <- shrinkField t dt]
  shrinkDemandCompatible _ _ = []

instance GeneratedDemand a => GeneratedDemand (M.MaybeT a) where
  genDemandBudget _ M.NothingT = pure M.NothingD
  genDemandBudget n (M.JustT t) = M.JustD <$> genField n t
  shrinkDemandCompatible (M.JustT t) (M.JustD d)
    = [M.JustD s | s <- shrinkField t d]
  shrinkDemandCompatible _ _ = []

instance (GeneratedDemand a, GeneratedDemand b) =>
         GeneratedDemand (M.PairT a b) where
  genDemandBudget n (M.PairT a b)
    = (M.PairD <$> genField (n `div` 2) a) <*> genField (n `div` 2) b
  shrinkDemandCompatible (M.PairT a b) (M.PairD da db)
    = [M.PairD d db | d <- shrinkField a da]
        ++ [M.PairD da d | d <- shrinkField b db]

-- ==== Module-specific: source datatypes and conversions from NewtonRaphson ====

-- ==== Module-specific: translated bindings from NewtonRaphson ====

initial1M :: M.Th Double -> M.MemoristM Double
initial1M n
  = do (M.tick :: M.MemoristM ())
       nValue <- M.force (n :: M.Th Double)
       pure (nValue / (2 :: Double))

withinToleranceM :: M.Th Double -> M.Th Double -> M.MemoristM Bool
withinToleranceM eps delta
  = do (M.tick :: M.MemoristM ())
       deltaValue <- M.force (delta :: M.Th Double)
       epsValue <- M.force (eps :: M.Th Double)
       if deltaValue <= epsValue then
           do arg1 <- M.lazy
                        (do arg4 <- M.lazy
                                      (do operand <- pure deltaValue
                                          pure (negate operand))
                            lhs' <- M.force arg4
                            pure (lhs' <= epsValue))
              M.force arg1
       else
           pure False

withinM ::
  M.Th Double -> M.Th (L.ListT Double) -> M.MemoristM Double
withinM eps arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0
             = pure (error "within: expected two successive approximations")
       matched' <- M.force arg0
       case matched' of
         L.ConsT a' suffix
           -> do matched'' <- M.force suffix
                 case matched'' of
                   L.ConsT b' _
                     -> do condition <- do arg1 <- M.lazy
                                                     (do aValue <- M.force (a' :: M.Th Double)
                                                         bValue <- M.force (b' :: M.Th Double)
                                                         pure (aValue - bValue))
                                           withinToleranceM (eps :: M.Th Double) arg1
                           if condition then
                               (M.force b' :: M.MemoristM Double)
                           else
                               withinM (eps :: M.Th Double) (suffix :: M.Th (L.ListT Double))
                   _ -> nextEquation0
         _ -> nextEquation0

relativeM ::
  M.Th Double -> M.Th (L.ListT Double) -> M.MemoristM Double
relativeM eps arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0
             = pure (error "relative: expected two successive approximations")
       matched' <- M.force arg0
       case matched' of
         L.ConsT a' suffix
           -> do matched'' <- M.force suffix
                 case matched'' of
                   L.ConsT b' _
                     -> do condition <- do arg1 <- M.lazy
                                                     (do aValue <- M.force (a' :: M.Th Double)
                                                         bValue <- M.force (b' :: M.Th Double)
                                                         pure ((aValue / bValue) - (1 :: Double)))
                                           withinToleranceM (eps :: M.Th Double) arg1
                           if condition then
                               (M.force b' :: M.MemoristM Double)
                           else
                               relativeM (eps :: M.Th Double) (suffix :: M.Th (L.ListT Double))
                   _ -> nextEquation0
         _ -> nextEquation0

nextM :: M.Th Double -> M.Th Double -> M.MemoristM Double
nextM n x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Double)
       nValue <- M.force (n :: M.Th Double)
       pure ((xValue + (nValue / xValue)) / (2 :: Double))

approximationsM ::
  M.Th Double -> M.Th Double -> M.MemoristM (L.ListT Double)
approximationsM n x
  = do (M.tick :: M.MemoristM ())
       let compute0
             = do arg3 <- M.lazy (nextM (n :: M.Th Double) (x :: M.Th Double))
                  approximationsM (n :: M.Th Double) arg3
       arg1 <- M.lazy compute0
       pure (L.ConsT (x :: M.Th Double) arg1)

sqrtNRM ::
  M.Th Double -> M.Th Double -> M.Th Double -> M.MemoristM Double
sqrtNRM a0 eps n
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy
                 (approximationsM (n :: M.Th Double) (a0 :: M.Th Double))
       withinM (eps :: M.Th Double) arg1

sqrtNRHalfM :: M.Th Double -> M.Th Double -> M.MemoristM Double
sqrtNRHalfM eps n
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (initial1M (n :: M.Th Double))
       sqrtNRM arg0 (eps :: M.Th Double) (n :: M.Th Double)

relativesqrtNRM ::
  M.Th Double -> M.Th Double -> M.Th Double -> M.MemoristM Double
relativesqrtNRM a0 eps n
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy
                 (approximationsM (n :: M.Th Double) (a0 :: M.Th Double))
       relativeM (eps :: M.Th Double) arg1

relativesqrtNRHalfM ::
  M.Th Double -> M.Th Double -> M.MemoristM Double
relativesqrtNRHalfM eps n
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (initial1M (n :: M.Th Double))
       relativesqrtNRM arg0 (eps :: M.Th Double) (n :: M.Th Double)
