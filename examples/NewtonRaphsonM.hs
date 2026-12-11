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

import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from NewtonRaphson ====

initial1M :: M.Th Double -> M.MemoristM Double
initial1M n
  = do (M.tick :: M.MemoristM ())
       nValue <- M.force (n :: M.Th Double)
       Prelude.pure (nValue / (2 :: Double))

withinToleranceM :: M.Th Double -> M.Th Double -> M.MemoristM Bool
withinToleranceM eps delta
  = do (M.tick :: M.MemoristM ())
       deltaValue <- M.force (delta :: M.Th Double)
       epsValue <- M.force (eps :: M.Th Double)
       if deltaValue <= epsValue then
           do arg1 <- M.lazy
                        (do arg4 <- M.lazy
                                      (do operand <- Prelude.pure deltaValue
                                          Prelude.pure (Prelude.negate operand))
                            lhs' <- M.force arg4
                            Prelude.pure (lhs' <= epsValue))
              M.force arg1
       else
           Prelude.pure False

withinM ::
  M.Th Double -> M.Th (L.ListT Double) -> M.MemoristM Double
withinM eps arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0
             = Prelude.pure
                 (Prelude.error "within: expected two successive approximations")
       matched <- M.force arg0
       (case matched of
          L.ConsT a suffix
            -> do matched' <- M.force suffix
                  (case matched' of
                     L.ConsT b _
                       -> do condition <- do arg1 <- M.lazy
                                                       (do aValue <- M.force (a :: M.Th Double)
                                                           bValue <- M.force (b :: M.Th Double)
                                                           Prelude.pure (aValue - bValue))
                                             withinToleranceM (eps :: M.Th Double) arg1
                             if condition then
                                 (M.force b :: M.MemoristM Double)
                             else
                                 withinM (eps :: M.Th Double) (suffix :: M.Th (L.ListT Double))
                     _ -> nextEquation0)
          _ -> nextEquation0)

relativeM ::
  M.Th Double -> M.Th (L.ListT Double) -> M.MemoristM Double
relativeM eps arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0
             = Prelude.pure
                 (Prelude.error "relative: expected two successive approximations")
       matched <- M.force arg0
       (case matched of
          L.ConsT a suffix
            -> do matched' <- M.force suffix
                  (case matched' of
                     L.ConsT b _
                       -> do condition <- do arg1 <- M.lazy
                                                       (do aValue <- M.force (a :: M.Th Double)
                                                           bValue <- M.force (b :: M.Th Double)
                                                           Prelude.pure
                                                             ((aValue / bValue) - (1 :: Double)))
                                             withinToleranceM (eps :: M.Th Double) arg1
                             if condition then
                                 (M.force b :: M.MemoristM Double)
                             else
                                 relativeM (eps :: M.Th Double) (suffix :: M.Th (L.ListT Double))
                     _ -> nextEquation0)
          _ -> nextEquation0)

nextM :: M.Th Double -> M.Th Double -> M.MemoristM Double
nextM n x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Double)
       nValue <- M.force (n :: M.Th Double)
       Prelude.pure ((xValue + (nValue / xValue)) / (2 :: Double))

approximationsM ::
  M.Th Double -> M.Th Double -> M.MemoristM (L.ListT Double)
approximationsM n x
  = do (M.tick :: M.MemoristM ())
       (let
          compute0
            = do arg3 <- M.lazy (nextM (n :: M.Th Double) (x :: M.Th Double))
                 approximationsM (n :: M.Th Double) arg3
        in L.ConsT (x :: M.Th Double) <$> M.lazy compute0)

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
