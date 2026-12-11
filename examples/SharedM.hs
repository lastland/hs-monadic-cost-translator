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

module SharedM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Common: sharing and scalar support ====

class Scalar a

instance Scalar Int

instance Scalar Integer

instance Scalar Bool

instance Scalar Float

instance Scalar Double

instance Scalar Char

instance Scalar ()

-- ==== Module-specific: translated bindings from Shared ====

expensiveM ::
  forall (t :: Type).
  (Eq t, Scalar t, Num t) => M.Th t -> M.MemoristM t
expensiveM n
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
                            expensiveM arg6)
              arg5 <- M.lazy (Prelude.pure 1)
              lhs <- M.force arg4
              rhs'' <- M.force arg5
              Prelude.pure (lhs + rhs'')

sharedM ::
  forall (a :: Type). (Eq a, Scalar a, Num a) => M.MemoristM a
sharedM
  = do arg0 <- M.lazy (Prelude.pure 18446744073709551616)
       expensiveM arg0

asIntM :: M.Th Int -> M.MemoristM Int
asIntM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (sharedM :: M.MemoristM Int)
       sharedValue <- M.force arg0
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (sharedValue + xValue)

asIntegerM :: M.Th Integer -> M.MemoristM Integer
asIntegerM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (sharedM :: M.MemoristM Integer)
       sharedValue <- M.force arg0
       xValue <- M.force (x :: M.Th Integer)
       Prelude.pure (sharedValue + xValue)

doubleM :: forall (a :: Type). Num a => M.Th a -> M.MemoristM a
doubleM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force x
       xValue' <- M.force x
       Prelude.pure (xValue + xValue')

seedM :: M.MemoristM Int
seedM
  = do arg0 <- M.lazy (Prelude.pure (5 :: Int))
       doubleM arg0

firstM :: M.Th Int -> M.MemoristM Int
firstM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (seedM :: M.MemoristM Int)
       seedValue <- M.force arg0
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (seedValue + xValue)

secondM :: M.Th Int -> M.MemoristM Int
secondM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy (seedM :: M.MemoristM Int)
       seedValue <- M.force arg0
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (seedValue + xValue)
