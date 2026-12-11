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

module ConstructorEquationsM where

import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from ConstructorEquations ====

guardedVariableM ::
  M.Th Bool -> M.Th (L.ListT Int) -> M.MemoristM Int
guardedVariableM flag xs
  = do (M.tick :: M.MemoristM ())
       (let
          ignoreList :: M.Th (L.ListT Int) -> M.MemoristM Int
          ignoreList arg0
            = do (M.tick :: M.MemoristM ())
                 Prelude.pure (7 :: Int) in
        let
          pick :: M.Th (L.ListT Int) -> M.MemoristM Int
          pick whole
            = do (M.tick :: M.MemoristM ())
                 condition0 <- M.force (flag :: M.Th Bool)
                 if condition0 then
                     ignoreList (whole :: M.Th (L.ListT Int))
                 else
                     do matched <- M.force whole
                        (case matched of
                           L.NilT -> Prelude.pure (0 :: Int)
                           L.ConsT y _ -> (M.force y :: M.MemoristM Int))
        in pick (xs :: M.Th (L.ListT Int)))

guardedWildcardM ::
  M.Th Bool -> M.Th (L.ListT Int) -> M.MemoristM Int
guardedWildcardM flag xs
  = do (M.tick :: M.MemoristM ())
       (let
          pick :: M.Th (L.ListT Int) -> M.MemoristM Int
          pick arg0
            = do (M.tick :: M.MemoristM ())
                 condition0 <- M.force (flag :: M.Th Bool)
                 if condition0 then
                     Prelude.pure (7 :: Int)
                 else
                     do matched <- M.force arg0
                        (case matched of
                           L.NilT -> Prelude.pure (0 :: Int)
                           L.ConsT y _ -> (M.force y :: M.MemoristM Int))
        in pick (xs :: M.Th (L.ListT Int)))

headValueM :: M.Th (L.ListT Int) -> M.MemoristM Int
headValueM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure (0 :: Int)
          L.ConsT y _ -> (M.force y :: M.MemoristM Int))

variableM :: M.Th Bool -> M.Th (L.ListT Int) -> M.MemoristM Int
variableM arg0 arg1
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg1
       (case matched of
          L.NilT -> Prelude.pure (0 :: Int)
          _ -> do condition0 <- M.force (arg0 :: M.Th Bool)
                  if condition0 then
                      headValueM (arg1 :: M.Th (L.ListT Int))
                  else
                      do matched' <- M.force arg1
                         (case matched' of
                            L.ConsT y _ -> (M.force y :: M.MemoristM Int)
                            _ -> Prelude.error "source pattern match failure"))

wildcardM :: M.Th Bool -> M.Th (L.ListT Int) -> M.MemoristM Int
wildcardM flag arg0
  = do (M.tick :: M.MemoristM ())
       condition0 <- M.force (flag :: M.Th Bool)
       if condition0 then
           Prelude.pure (7 :: Int)
       else
           do matched <- M.force arg0
              (case matched of
                 L.NilT -> Prelude.pure (0 :: Int)
                 L.ConsT y _ -> (M.force y :: M.MemoristM Int))

negativeM :: M.Th Int -> M.MemoristM Bool
negativeM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (xValue < (0 :: Int))

positiveM :: M.Th Int -> M.MemoristM Bool
positiveM x
  = do (M.tick :: M.MemoristM ())
       xValue <- M.force (x :: M.Th Int)
       Prelude.pure (xValue > (0 :: Int))

chooseM :: M.Th (L.ListT Int) -> M.MemoristM Int
chooseM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure (0 :: Int)
          L.ConsT y _
            -> do condition <- positiveM (y :: M.Th Int)
                  if condition then
                      (M.force y :: M.MemoristM Int)
                  else
                      Prelude.pure (0 :: Int))

orderedM :: M.Th Int -> M.MemoristM Int
orderedM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (L.ConsT (x :: M.Th Int)
                    <$>
                      M.lazy
                        (Prelude.pure (Prelude.error "source undefined") ::
                           M.MemoristM (L.ListT Int)))
       chooseM arg0

repeatedM :: M.Th (L.ListT Int) -> M.MemoristM Int
repeatedM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure (0 :: Int)
          L.ConsT y _
            -> do condition <- positiveM (y :: M.Th Int)
                  if condition then
                      (M.force y :: M.MemoristM Int)
                  else
                      do condition <- negativeM (y :: M.Th Int)
                         if condition then
                             do yValue <- M.force (y :: M.Th Int)
                                Prelude.pure ((0 :: Int) - yValue)
                         else
                             Prelude.pure (0 :: Int))

fallthroughM :: M.Th Int -> M.Th (L.ListT Int) -> M.MemoristM Int
fallthroughM n arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation1 = (M.force n :: M.MemoristM Int)
       matched <- M.force arg0
       (case matched of
          L.NilT
            -> do condition <- positiveM (n :: M.Th Int)
                  if condition then (M.force n :: M.MemoristM Int) else nextEquation1
          L.ConsT y _
            -> do condition <- positiveM (y :: M.Th Int)
                  if condition then
                      (M.force y :: M.MemoristM Int)
                  else
                      nextEquation1)
