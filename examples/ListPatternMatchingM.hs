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

module ListPatternMatchingM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Module-specific: translated bindings from ListPatternMatching ====

takeM ::
  forall (a :: Type).
  M.Th Int -> M.Th (L.ListT a) -> M.MemoristM (L.ListT a)
takeM n xs
  = do (M.tick :: M.MemoristM ())
       nValue <- M.force (n :: M.Th Int)
       if (0 :: Int) < nValue then
           do matched <- M.force xs
              (case matched of
                 L.NilT -> Prelude.pure L.NilT
                 L.ConsT y ys
                   -> L.ConsT y
                        <$>
                          (do arg4 <- M.lazy (Prelude.pure (nValue - (1 :: Int)))
                              M.lazy (takeM arg4 ys)))
       else
           Prelude.pure L.NilT

zip'M ::
  forall (a :: Type) (b :: Type).
  M.Th (L.ListT a)
  -> M.Th (L.ListT b) -> M.MemoristM (L.ListT (M.PairT a b))
zip'M arg0 arg1
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT
            -> do matched' <- M.force arg1
                  (case matched' of
                     L.NilT -> Prelude.pure L.NilT
                     L.ConsT _ _ -> Prelude.pure L.NilT)
          L.ConsT a as
            -> do matched''''' <- M.force arg1
                  (case matched''''' of
                     L.NilT -> Prelude.pure L.NilT
                     L.ConsT b bs
                       -> (L.ConsT <$> M.lazy (Prelude.pure (M.PairT a b)))
                            <*> M.lazy (zip'M as bs)))

zipM ::
  forall (a :: Type) (b :: Type).
  M.Th (L.ListT a)
  -> M.Th (L.ListT b) -> M.MemoristM (L.ListT (M.PairT a b))
zipM arg0 arg1
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.NilT -> Prelude.pure L.NilT
          _ -> do matched' <- M.force arg1
                  (case matched' of
                     L.NilT -> Prelude.pure L.NilT
                     _ -> do matched'' <- M.force arg0
                             (case matched'' of
                                L.ConsT a as
                                  -> do matched''' <- M.force arg1
                                        (case matched''' of
                                           L.ConsT b bs
                                             -> (L.ConsT <$> M.lazy (Prelude.pure (M.PairT a b)))
                                                  <*> M.lazy (zipM as bs)
                                           _ -> Prelude.error "source pattern match failure")
                                _ -> Prelude.error "source pattern match failure")))

maybeHead'M ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (M.MaybeT a)
maybeHead'M arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.ConsT x _ -> Prelude.pure (M.JustT x)
          L.NilT -> Prelude.pure M.NothingT)

maybeHeadM ::
  forall (a :: Type). M.Th (L.ListT a) -> M.MemoristM (M.MaybeT a)
maybeHeadM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       (case matched of
          L.ConsT x _ -> Prelude.pure (M.JustT x)
          _ -> Prelude.pure M.NothingT)
