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

module ThunkMatchingM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from ThunkMatching ====

emptyM ::
  forall (a :: Type) (b :: Type). M.Th a -> M.MemoristM (L.ListT b)
emptyM arg0
  = do (M.tick :: M.MemoristM ())
       Prelude.pure L.NilT

sharedEmptyM :: forall (a :: Type). M.MemoristM (L.ListT a)
sharedEmptyM
  = do arg0 <- M.lazy (Prelude.pure (1 :: Int) :: M.MemoristM Int)
       emptyM arg0

polymorphicM ::
  forall (t :: Type).
  M.Th t -> M.MemoristM (M.PairT (L.ListT Int) (L.ListT Bool))
polymorphicM arg0
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action
             = do caseThunk0 <- M.lazy
                                  ((sharedEmptyM :: M.MemoristM (L.ListT Int)) ::
                                     M.MemoristM (L.ListT Int))
                  Prelude.pure caseThunk0
       caseThunk0 <- caseThunk0Action
       let caseThunk1Action
             = do caseThunk1 <- M.lazy
                                  ((sharedEmptyM :: M.MemoristM (L.ListT Bool)) ::
                                     M.MemoristM (L.ListT Bool))
                  Prelude.pure caseThunk1
       caseThunk1 <- caseThunk1Action
       Prelude.pure
         (M.PairT
            (caseThunk0 :: M.Th (L.ListT Int))
            (caseThunk1 :: M.Th (L.ListT Bool)))

badM :: forall (a :: Type). M.Th a -> M.MemoristM a
badM arg0
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (Prelude.error "unused matching subject evaluated")

ignoredCaseM :: forall (a :: Type). M.Th a -> M.MemoristM a
ignoredCaseM x
  = do (M.tick :: M.MemoristM ())
       caseThunk0 <- M.lazy (badM x)
       M.force x

ignoredGuardM :: forall (a :: Type). M.Th a -> M.MemoristM a
ignoredGuardM x
  = do (M.tick :: M.MemoristM ())
       guardThunk0 <- M.lazy (badM x)
       M.force x

suspendedFailureM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
suspendedFailureM x
  = do (M.tick :: M.MemoristM ())
       caseThunk0 <- M.lazy (badM x)
       Prelude.pure (M.PairT x caseThunk0)

sourceLetM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
sourceLetM x
  = do (M.tick :: M.MemoristM ())
       bound <- M.lazy (M.force x)
       Prelude.pure (M.PairT bound bound)

workM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
workM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force x
       xValue' <- M.force x
       Prelude.pure (xValue + xValue')

computedCaseM ::
  forall (a :: Type). Num a => M.Th a -> M.MemoristM (M.PairT a a)
computedCaseM x
  = do (M.tick :: M.MemoristM ())
       caseThunk0 <- M.lazy (workM x)
       Prelude.pure (M.PairT caseThunk0 caseThunk0)

computedGuardM ::
  forall (a :: Type). Num a => M.Th a -> M.MemoristM (M.PairT a a)
computedGuardM x
  = do (M.tick :: M.MemoristM ())
       guardThunk0 <- M.lazy (workM x)
       Prelude.pure (M.PairT guardThunk0 guardThunk0)

localM ::
  forall (a :: Type). Num a => M.Th a -> M.MemoristM (M.PairT a a)
localM x
  = do (M.tick :: M.MemoristM ())
       bound <- M.lazy (workM x)
       Prelude.pure (M.PairT bound bound)

sharedM :: forall (a :: Type). Num a => M.MemoristM a
sharedM
  = do arg0 <- M.lazy (Prelude.pure 5)
       workM arg0

sameCaseM ::
  forall (t :: Type). M.Th t -> M.MemoristM (M.PairT Int Int)
sameCaseM arg0
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action
             = do caseThunk0 <- M.lazy
                                  ((sharedM :: M.MemoristM Int) :: M.MemoristM Int)
                  Prelude.pure caseThunk0
       caseThunk0 <- caseThunk0Action
       (M.PairT
          <$> M.lazy ((sharedM :: M.MemoristM Int) :: M.MemoristM Int))
         <*> Prelude.pure (caseThunk0 :: M.Th Int)

sameGuardM ::
  forall (t :: Type). M.Th t -> M.MemoristM (M.PairT Int Int)
sameGuardM arg0
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action
             = do guardThunk0 <- M.lazy
                                   ((sharedM :: M.MemoristM Int) :: M.MemoristM Int)
                  Prelude.pure guardThunk0
       guardThunk0 <- guardThunk0Action
       (M.PairT
          <$> M.lazy ((sharedM :: M.MemoristM Int) :: M.MemoristM Int))
         <*> Prelude.pure (guardThunk0 :: M.Th Int)

differentM ::
  forall (t :: Type). M.Th t -> M.MemoristM (M.PairT Int Integer)
differentM arg0
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action
             = do guardThunk0 <- M.lazy
                                   ((sharedM :: M.MemoristM Integer) :: M.MemoristM Integer)
                  Prelude.pure guardThunk0
       guardThunk0 <- guardThunk0Action
       (M.PairT
          <$> M.lazy ((sharedM :: M.MemoristM Int) :: M.MemoristM Int))
         <*> Prelude.pure (guardThunk0 :: M.Th Integer)

guardAnnotatedM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
guardAnnotatedM x
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action = Prelude.pure (x :: M.Th a)
       guardThunk0 <- guardThunk0Action
       Prelude.pure (M.PairT x guardThunk0)

annotatedM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
annotatedM x
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action = Prelude.pure (x :: M.Th a)
       caseThunk0 <- caseThunk0Action
       Prelude.pure (M.PairT x caseThunk0)

guardAsM :: forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
guardAsM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)

guardParenthesizedM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
guardParenthesizedM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)

guardAliasM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
guardAliasM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)

asPatternM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
asPatternM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)

parenthesizedM ::
  forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
parenthesizedM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)

plainM :: forall (a :: Type). M.Th a -> M.MemoristM (M.PairT a a)
plainM x
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (M.PairT x x)
