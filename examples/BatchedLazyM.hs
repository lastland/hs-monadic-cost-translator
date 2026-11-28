{-# LANGUAGE
    RankNTypes,
    TypeFamilies,
    FlexibleInstances,
    FlexibleContexts,
    UndecidableInstances,
    UndecidableSuperClasses,
    PolyKinds,
    ConstraintKinds,
    QuantifiedConstraints,
    StandaloneKindSignatures,
    StandaloneDeriving,
    ScopedTypeVariables,
    DataKinds,
    TypeOperators,
    NoMonoLocalBinds #-}
-- Runtime-owned types require local instances; generic dictionaries retain intentional constraints.
{-# OPTIONS_GHC -Wno-orphans -Wno-simplifiable-class-constraints #-}

module BatchedLazyM where

import Data.Kind
import Data.Proxy
import Prelude

import qualified BatchedLazy as Source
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

-- ==== Module-specific: source datatypes and conversions from BatchedLazy ====

type RepOf :: forall k. k -> k
type RepOf (a :: k) = RepK k a

type RepK :: forall k -> k -> k
type family RepK k a where
  RepK Type a = M.Rep a
  RepK (Type -> Type) [] = L.ListT
  RepK (Type -> Type) Maybe = M.MaybeT
  RepK (Type -> Type -> Type) (,) = M.PairT
  RepK (Type -> Type) Source.Batched = BatchedT
  RepK k (f (a :: j)) = RepK (j -> k) f (RepK j a)
  RepK k a = a

type DemOf :: forall k. k -> k
type DemOf (a :: k) = DemK k a

type DemK :: forall k -> k -> k
type family DemK k a where
  DemK Type a = M.Dem a
  DemK (Type -> Type) L.ListT = L.ListD
  DemK (Type -> Type) M.MaybeT = M.MaybeD
  DemK (Type -> Type -> Type) M.PairT = M.PairD
  DemK (Type -> Type) BatchedT = BatchedD
  DemK k (f (a :: j)) = DemK (j -> k) f (DemK j a)
  DemK k a = a

type ReprReq :: forall k -> k -> Constraint
type family ReprReq k a where
  ReprReq Type a = M.Repr a
  ReprReq (k -> l) f = ReprF f
  ReprReq k a = ()

type ReprK :: forall k. k -> Constraint
type ReprK (a :: k) = ReprReq k a

type ReprApp :: forall k l. (k -> l) -> k -> Constraint
class (ReprK (f a), RepOf (f a) ~ RepOf f (RepOf a)) => ReprApp f a

instance (ReprK (f a), RepOf (f a) ~ RepOf f (RepOf a)) =>
         ReprApp f a

type ReprF :: forall k l. (k -> l) -> Constraint
class (forall a. ReprK a => ReprApp f a) => ReprF f

instance (forall a. ReprK a => ReprApp f a) => ReprF f

type DemandReq :: forall k -> k -> Constraint
type family DemandReq k a where
  DemandReq Type a = M.Demand a
  DemandReq (k -> l) f = DemandF f
  DemandReq k a = ()

type DemandK :: forall k. k -> Constraint
type DemandK (a :: k) = DemandReq k a

type DemandApp :: forall k l. (k -> l) -> k -> Constraint
class (DemandK (f a),
       DemOf (f a) ~ DemOf f (DemOf a)) => DemandApp f a

instance (DemandK (f a), DemOf (f a) ~ DemOf f (DemOf a)) =>
         DemandApp f a

type DemandF :: forall k l. (k -> l) -> Constraint
class (forall a. DemandK a => DemandApp f a) => DemandF f

instance (forall a. DemandK a => DemandApp f a) => DemandF f

type GeneratedReq :: forall k -> k -> Constraint
type family GeneratedReq k a where
  GeneratedReq Type a = GeneratedDemand a
  GeneratedReq (k -> l) f = GeneratedF f
  GeneratedReq k a = ()

type GeneratedK :: forall k. k -> Constraint
class (DemandK a, GeneratedReq k a) => GeneratedK (a :: k)

instance (DemandK a, GeneratedReq k a) => GeneratedK (a :: k)

type GeneratedF :: forall k l. (k -> l) -> Constraint
class (forall a. GeneratedK a => GeneratedK (f a)) => GeneratedF f

instance (forall a. GeneratedK a => GeneratedK (f a)) =>
         GeneratedF f

type ShapeReq :: (Type -> Constraint)
                 -> forall k -> k -> Constraint
type family ShapeReq c k a where
  ShapeReq c Type a = c a
  ShapeReq c (k -> l) f = ShapeF c f
  ShapeReq c k a = ()

type ShapeK :: (Type -> Constraint) -> forall k. k -> Constraint
class ShapeReq c k a => ShapeK c (a :: k)

instance ShapeReq c k a => ShapeK c (a :: k)

type ShapeF :: (Type -> Constraint)
               -> forall k l. (k -> l) -> Constraint
class (forall a. ShapeK c a => ShapeK c (f a)) => ShapeF c f

instance (forall a. ShapeK c a => ShapeK c (f a)) => ShapeF c f

withConstraint :: c => Proxy c -> (c => r) -> r
withConstraint _ body = body

data BatchedT (a :: Type)
  = BatchedT (M.Th (L.ListT a)) (M.Th (L.ListT a))

instance forall (a :: Type).
         ReprK a => M.Repr (Source.Batched a) where
  type Rep (Source.Batched a) = BatchedT (RepOf a)
  reprM (Source.Batched x1 x2)
    = (BatchedT <$> M.lazy (M.reprM x1)) <*> M.lazy (M.reprM x2)
  abstract (BatchedT x1 x2)
    = Source.Batched (M.abstract (M.tval x1)) (M.abstract (M.tval x2))

data BatchedD (a :: Type)
  = BatchedD (M.ThD (L.ListD a)) (M.ThD (L.ListD a))

deriving instance forall (a :: Type).
                  ShapeK Eq a => Eq (BatchedD a)

deriving instance forall (a :: Type).
                  ShapeK Show a => Show (BatchedD a)

instance forall (a :: Type).
         DemandK a => M.Demand (BatchedT a) where
  type Dem (BatchedT a) = BatchedD (DemOf a)
  fullDemand (BatchedT x1 x2)
    = BatchedD (M.fullDemand x1) (M.fullDemand x2)
  usage (BatchedT x1 x2) (BatchedD x1d x2d)
    = M.usage x1 x1d `M.union` (M.usage x2 x2d `M.union` M.empty)

instance forall (a :: Type).
         DemandK a => M.LBoundDemand (BatchedT a) where
  minDemand BatchedT {} = BatchedD M.Skip M.Skip

instance forall (a :: Type).
         GeneratedK a => GeneratedDemand (BatchedT a) where
  genDemandBudget n (BatchedT x1 x2)
    = (BatchedD <$> genField (n `div` 2) x1)
        <*> genField (n `div` 2) x2
  shrinkDemandCompatible (BatchedT x1 x2) (BatchedD x1d x2d)
    = [BatchedD smaller x2d | smaller <- shrinkField x1 x1d]
        ++ [BatchedD x1d smaller | smaller <- shrinkField x2 x2d]

genBatchedDemand ::
  forall (a :: Type).
  GeneratedK a => Int -> BatchedT a -> QC.Gen (BatchedD (DemOf a))
genBatchedDemand = genDemandBudget

shrinkBatchedDemand ::
  forall (a :: Type).
  GeneratedK a =>
  BatchedT a -> BatchedD (DemOf a) -> [BatchedD (DemOf a)]
shrinkBatchedDemand = shrinkDemandCompatible

instance forall (a :: Type).
         ShapeK QC.Arbitrary a => QC.Arbitrary (BatchedD a) where
  arbitrary
    = QC.sized
        (\ n
           -> (BatchedD <$> arbitraryField (n `div` 2))
                <*> arbitraryField (n `div` 2))
  shrink _ = []

instance forall (a :: Type).
         (GeneratedK a,
          ShapeK QC.Arbitrary (DemOf a),
          ShapeK Show (DemOf a)) =>
         M.DemandArb (BatchedT a) where
  arbDemandFrom x = QC.sized (`genDemandBudget` x)

instance forall (a :: Type).
         (ReprK a, DemandK (RepOf a)) => M.ReprDemand (Source.Batched a)

instance forall (a :: Type).
         (ReprK a,
          GeneratedK (RepOf a),
          ShapeK QC.Arbitrary (DemOf (RepOf a)),
          ShapeK Show (DemOf (RepOf a))) =>
         M.ReprDemandArb (Source.Batched a)

-- ==== Module-specific: translated bindings from BatchedLazy ====

potentialM ::
  forall (a :: Type). M.Th (BatchedT a) -> M.MemoristM Int
potentialM arg0
  = do (M.tick :: M.MemoristM ())
       matched' <- M.force arg0
       case matched' of
         BatchedT _ rear
           -> let
                count :: forall (b :: Type). M.Th (L.ListT b) -> M.MemoristM Int
                count arg1
                  = do (M.tick :: M.MemoristM ())
                       matched'' <- M.force arg1
                       case matched'' of
                         L.NilT -> pure (0 :: Int)
                         L.ConsT _ xs
                           -> do arg2 <- M.lazy (count xs)
                                 rhs <- M.force arg2
                                 pure ((1 :: Int) + rhs)
              in count rear

reverseRearM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
reverseRearM rear
  = do (M.tick :: M.MemoristM ())
       let rev arg0 acc
             = do (M.tick :: M.MemoristM ())
                  matched' <- M.force arg0
                  case matched' of
                    L.NilT -> M.force acc
                    L.ConsT x xs
                      -> do arg3 <- M.lazy (pure (L.ConsT x acc))
                            rev xs arg3
       arg1 <- M.lazy (pure L.NilT)
       rev rear arg1

checkM ::
  forall (a :: Type). M.Th (BatchedT a) -> M.MemoristM (BatchedT a)
checkM arg0
  = do (M.tick :: M.MemoristM ())
       matched' <- M.force arg0
       case matched' of
         BatchedT field0 rear
           -> do matched'' <- M.force field0
                 case matched'' of
                   L.NilT
                     -> do arg0' <- M.lazy (reverseRearM rear)
                           arg1 <- M.lazy (pure L.NilT)
                           pure (BatchedT arg0' arg1)
                   _ -> M.force arg0

dequeueM ::
  forall (a :: Type).
  M.Th (BatchedT a)
  -> M.MemoristM (M.MaybeT (M.PairT a (BatchedT a)))
dequeueM arg0
  = do (M.tick :: M.MemoristM ())
       matched' <- M.force arg0
       case matched' of
         BatchedT field0 rear
           -> do matched'' <- M.force field0
                 case matched'' of
                   L.NilT -> pure M.NothingT
                   L.ConsT x front
                     -> do let compute0
                                 = do arg3 <- M.lazy (pure (BatchedT front rear))
                                      checkM arg3
                               build1
                                 = do arg2 <- M.lazy compute0
                                      pure (M.PairT x arg2)
                           arg0' <- M.lazy build1
                           pure (M.JustT arg0')

enqueueM ::
  forall (a :: Type).
  M.Th (BatchedT a) -> M.Th a -> M.MemoristM (BatchedT a)
enqueueM arg0 x
  = do (M.tick :: M.MemoristM ())
       matched' <- M.force arg0
       case matched' of
         BatchedT front rear
           -> do let build0
                       = do arg2 <- M.lazy (pure (L.ConsT x rear))
                            pure (BatchedT front arg2)
                 arg0' <- M.lazy build0
                 checkM arg0'

emptyM :: forall (a :: Type). M.MemoristM (BatchedT a)
emptyM
  = do arg0 <- M.lazy (pure L.NilT)
       arg1 <- M.lazy (pure L.NilT)
       pure (BatchedT arg0 arg1)
