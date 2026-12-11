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

module TerminalDoM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from TerminalDo ====

annotatedM ::
  forall (a :: Type). M.Th Bool -> M.Th a -> M.Th a -> M.MemoristM a
annotatedM c x y
  = do (M.tick :: M.MemoristM ())
       ((do condition0 <- M.force (c :: M.Th Bool)
            if condition0 then
                (M.force x :: M.MemoristM a)
            else
                do savedanchor <- M.lazy (M.force y)
                   (let saved = savedanchor in M.force saved)) ::
          M.MemoristM a)

badM :: forall (a :: Type). M.Th a -> M.MemoristM a
badM arg0
  = do (M.tick :: M.MemoristM ())
       Prelude.pure (Prelude.error "unselected branch evaluated")

workM :: M.Th Int -> M.MemoristM Int
workM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (xValue + xValue)

chooseM ::
  forall (a :: Type). M.Th Bool -> M.Th a -> M.Th a -> M.MemoristM a
chooseM c x y
  = do (M.tick :: M.MemoristM ())
       condition0 <- M.force (c :: M.Th Bool)
       if condition0 then M.force x else M.force y

computedM :: M.Th Bool -> M.Th Int -> M.Th Int -> M.MemoristM Int
computedM c x y
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy (workM (x :: M.Th Int))
       arg2 <- M.lazy (workM (y :: M.Th Int))
       chooseM (c :: M.Th Bool) arg1 arg2

ignoredFailureM :: M.Th Bool -> M.Th Int -> M.MemoristM Int
ignoredFailureM c x
  = do (M.tick :: M.MemoristM ())
       arg1 <- M.lazy (workM (x :: M.Th Int))
       arg2 <- M.lazy (badM (x :: M.Th Int))
       chooseM (c :: M.Th Bool) arg1 arg2

localM :: M.Th Bool -> M.Th Int -> M.Th Int -> M.MemoristM Int
localM c x y
  = do (M.tick :: M.MemoristM ())
       savedanchor <- M.lazy (workM (x :: M.Th Int))
       let saved = savedanchor
       arg3 <- M.lazy (workM (y :: M.Th Int))
       chooseM (c :: M.Th Bool) (saved :: M.Th Int) arg3
