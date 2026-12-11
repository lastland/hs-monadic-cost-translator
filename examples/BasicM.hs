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

module BasicM where

import Prelude as UnqualifiedPrelude

import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from Basic ====

keepM :: M.Th Int -> M.MemoristM Int
keepM x
  = do (M.tick :: M.MemoristM ())
       (M.force x :: M.MemoristM Int)

doubleM :: M.Th Int -> M.MemoristM Int
doubleM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (xValue + xValue)

sharedM :: M.Th Int -> M.MemoristM Int
sharedM x
  = do (M.tick :: M.MemoristM ())
       yanchor <- M.lazy (doubleM x)
       let y = yanchor
       yValue <- M.force (y :: M.Th Int)
       Prelude.pure (yValue + yValue)

capturedM :: M.Th Int -> M.MemoristM Int
capturedM x
  = do (M.tick :: M.MemoristM ())
       yanchor <- M.lazy (doubleM x)
       let y = yanchor
       let add z
             = do (M.tick :: M.MemoristM ())
                  yValue <- M.force (y :: M.Th Int)
                  zValue <- M.force (z :: M.Th Int)
                  Prelude.pure (yValue + zValue)
       arg3 <- M.lazy (add (x :: M.Th Int))
       lhs <- M.force arg3
       arg4 <- M.lazy (add (x :: M.Th Int))
       rhs <- M.force arg4
       Prelude.pure (lhs + rhs)
