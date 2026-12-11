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

module ScopedAnnotationsM where

import Data.Kind
import Prelude as UnqualifiedPrelude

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

-- ==== Module-specific: translated bindings from ScopedAnnotations ====

workM ::
  forall (a :: Type).
  (Num a, Eq a, Scalar a) => M.Th a -> M.MemoristM a
workM n
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy (Prelude.pure 0)
       nValue <- M.force n
       rhs <- M.force arg1
       if nValue == rhs then
           do arg3 <- M.lazy (Prelude.pure 1)
              nValue' <- M.force n
              rhs' <- M.force arg3
              Prelude.pure (nValue' + rhs')
       else
           do arg4 <- M.lazy
                        (do arg6 <- M.lazy
                                      (do nValue'' <- M.force n
                                          nValue''' <- M.force n
                                          Prelude.pure (nValue'' - nValue'''))
                            workM arg6)
              arg5 <- M.lazy (Prelude.pure 1)
              lhs <- M.force arg4
              rhs'' <- M.force arg5
              Prelude.pure (lhs + rhs'')

sharedM ::
  forall (a :: Type). (Num a, Eq a, Scalar a) => M.MemoristM a
sharedM
  = do arg0 <- M.lazy (Prelude.pure 18446744073709551616)
       workM arg0

caseFactoryM ::
  forall (a :: Type).
  (Num a, Eq a, Scalar a) => M.Th a -> M.MemoristM Int
caseFactoryM arg0
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action
             = do caseThunk0 <- M.lazy (sharedM :: M.MemoristM a)
                  Prelude.pure caseThunk0
       caseThunk0 <- caseThunk0Action
       let inner :: forall (a :: Type). M.Th a -> M.MemoristM Int
           inner arg1
             = do (M.tick :: M.MemoristM ())
                  arg1' <- M.lazy (Prelude.pure 1)
                  yValue <- M.force caseThunk0
                  rhs <- M.force arg1'
                  if yValue == rhs then
                      Prelude.pure (1 :: Int)
                  else
                      Prelude.pure (2 :: Int)
       arg2 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg2

guardFactoryM ::
  forall (a :: Type).
  (Num a, Eq a, Scalar a) => M.Th a -> M.MemoristM Int
guardFactoryM arg0
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action
             = do guardThunk0 <- M.lazy (sharedM :: M.MemoristM a)
                  Prelude.pure guardThunk0
       guardThunk0 <- guardThunk0Action
       let inner :: forall (a :: Type). M.Th a -> M.MemoristM Int
           inner arg1
             = do (M.tick :: M.MemoristM ())
                  arg1' <- M.lazy (Prelude.pure 1)
                  yValue <- M.force guardThunk0
                  rhs <- M.force arg1'
                  if yValue == rhs then
                      Prelude.pure (1 :: Int)
                  else
                      Prelude.pure (2 :: Int)
       arg2 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg2

guardFactoryRenamedM ::
  forall (a :: Type).
  (Num a, Eq a, Scalar a) => M.Th a -> M.MemoristM Int
guardFactoryRenamedM arg0
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action
             = do guardThunk0 <- M.lazy (sharedM :: M.MemoristM a)
                  Prelude.pure guardThunk0
       guardThunk0 <- guardThunk0Action
       let inner :: forall (b :: Type). M.Th b -> M.MemoristM Int
           inner arg1
             = do (M.tick :: M.MemoristM ())
                  arg1' <- M.lazy (Prelude.pure 1)
                  yValue <- M.force guardThunk0
                  rhs <- M.force arg1'
                  if yValue == rhs then
                      Prelude.pure (1 :: Int)
                  else
                      Prelude.pure (2 :: Int)
       arg2 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg2

ignoreM :: forall (t :: Type). M.Th t -> M.MemoristM Int
ignoreM arg0
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (1 :: Int)

caseParameterM :: forall (a :: Type). M.Th a -> M.MemoristM Int
caseParameterM x
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action = Prelude.pure (x :: M.Th a)
       caseThunk0 <- caseThunk0Action
       let inner :: forall (a :: Type). M.Th a -> M.MemoristM Int
           inner arg0
             = do (M.tick :: M.MemoristM ())
                  ignoreM caseThunk0
       arg1 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg1

guardParameterM :: forall (a :: Type). M.Th a -> M.MemoristM Int
guardParameterM x
  = do (M.tick :: M.MemoristM ())
       let guardThunk0Action = Prelude.pure (x :: M.Th a)
       guardThunk0 <- guardThunk0Action
       let inner :: forall (a :: Type). M.Th a -> M.MemoristM Int
           inner arg0
             = do (M.tick :: M.MemoristM ())
                  ignoreM guardThunk0
       arg1 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg1

caseParameterRenamedM ::
  forall (a :: Type). M.Th a -> M.MemoristM Int
caseParameterRenamedM x
  = do (M.tick :: M.MemoristM ())
       let caseThunk0Action = Prelude.pure (x :: M.Th a)
       caseThunk0 <- caseThunk0Action
       let inner :: forall (b :: Type). M.Th b -> M.MemoristM Int
           inner arg0
             = do (M.tick :: M.MemoristM ())
                  ignoreM caseThunk0
       arg1 <- M.lazy (Prelude.pure True :: M.MemoristM Bool)
       inner arg1
