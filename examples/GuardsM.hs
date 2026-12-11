{-# LANGUAGE
    ScopedTypeVariables,
    TypeFamilies,
    FlexibleInstances,
    FlexibleContexts,
    UndecidableInstances,
    RankNTypes,
    KindSignatures,
    NoMonoLocalBinds #-}
-- Runtime-owned types require local instances; generic dictionaries retain intentional constraints.
{-# OPTIONS_GHC -Wno-orphans -Wno-simplifiable-class-constraints #-}

module GuardsM where

import Data.Kind
import Prelude as UnqualifiedPrelude

import qualified Data.Void as Void
import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import qualified Prelude

-- ==== Common: sharing and scalar support ====

mapThunk :: (a -> b) -> M.Th a -> M.Th b
mapThunk convert (M.Th name payload annotation)
  = M.Th name (convert payload) annotation

class Scalar a

instance Scalar Int

instance Scalar Integer

instance Scalar Bool

instance Scalar Float

instance Scalar Double

instance Scalar Char

instance Scalar ()

-- ==== Module-specific: translated bindings from Guards ====

keepM :: M.Th Int -> M.MemoristM Int
keepM x
  = do (M.tick :: M.MemoristM ())
       let unusedbody :: forall (a' :: Type). M.MemoristM a'
           unusedbody = Prelude.pure (Prelude.error "unused")
       unusedanchor <- M.lazy unusedbody
       let unused = mapThunk Void.absurd unusedanchor
       xValue <- M.force (x :: M.Th Int)
       (let arg1 = Prelude.pure xValue
        in
          if xValue < (xValue + (1 :: Int)) then
              arg1
          else
              do undefinedValue <- do arg2 <- M.lazy
                                                (Prelude.pure (Prelude.error "source undefined") ::
                                                   M.MemoristM Bool)
                                      M.force arg2
                 if undefinedValue then
                     arg1
                 else
                     (M.force unused :: M.MemoristM Int))

pickM :: forall (a :: Type). Num a => M.Th Char -> M.MemoristM a
pickM c
  = do (M.tick :: M.MemoristM ())
       cValue <- M.force (c :: M.Th Char)
       if cValue == 'z' then Prelude.pure 10 else Prelude.pure 20

namedM ::
  forall (a :: Type). Num a => M.Th (L.ListT Char) -> M.MemoristM a
namedM arg0
  = do (M.tick :: M.MemoristM ())
       let nextEquation0 = Prelude.pure 4
       matched <- M.force arg0
       case matched of
         L.ConsT field0 field1
           -> do matched' <- M.force field0
                 if matched' == 'a' then
                     do matched'' <- M.force field1
                        case matched'' of
                          L.ConsT field2 field3
                            -> do matched''' <- M.force field2
                                  if matched''' == 'b' then
                                      do matched'''' <- M.force field3
                                         case matched'''' of
                                           L.NilT -> Prelude.pure 3
                                           _ -> nextEquation0
                                  else
                                      nextEquation0
                          _ -> nextEquation0
                 else
                     nextEquation0
         _ -> nextEquation0

tagM :: forall (a :: Type). Num a => M.Th Char -> M.MemoristM a
tagM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       if matched == 'a' then Prelude.pure 1 else Prelude.pure 2

observedM ::
  forall (a :: Type) (p :: Type). Num a => M.Th p -> M.MemoristM a
observedM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (do arg2 <- M.lazy
                               (do arg4 <- M.lazy (Prelude.pure 'a')
                                   tagM arg4)
                     arg3 <- M.lazy
                               (do arg5 <- M.lazy
                                             ((L.ConsT <$> M.lazy (Prelude.pure 'a'))
                                                <*>
                                                  M.lazy
                                                    ((L.ConsT <$> M.lazy (Prelude.pure 'b'))
                                                       <*> M.lazy (Prelude.pure L.NilT)))
                                   namedM arg5)
                     lhs' <- M.force arg2
                     rhs' <- M.force arg3
                     Prelude.pure (lhs' + rhs'))
       arg1 <- M.lazy
                 (do arg6 <- M.lazy (Prelude.pure 'z')
                     pickM arg6)
       lhs <- M.force arg0
       rhs <- M.force arg1
       Prelude.pure (lhs + rhs)

fallbackM ::
  forall (a :: Type).
  (Eq a, Scalar a, Num a) => M.Th a -> M.MemoristM a
fallbackM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       if matched == 0 then
           Prelude.pure (Prelude.error "source undefined")
       else
           M.force arg0

numericM ::
  forall (a :: Type).
  (Eq a, Scalar a, Num a) => M.Th a -> M.MemoristM a
numericM x
  = do (M.tick :: M.MemoristM ())
       fallbackM x

guardedM ::
  forall (a :: Type).
  (Ord a, Scalar a, Num a) => M.Th a -> M.MemoristM a
guardedM x
  = do (M.tick :: M.MemoristM ())
       caseThunk0 <- M.lazy
                       (L.ConsT x
                          <$> M.lazy (Prelude.pure (Prelude.error "source undefined")))
       let nextEquation0 = Prelude.pure (Prelude.error "source undefined")
       matched <- M.force caseThunk0
       case matched of
         L.ConsT h _
           -> do zanchor <- M.lazy
                              (do hValue <- M.force h
                                  hValue' <- M.force h
                                  Prelude.pure (hValue + hValue'))
                 let z = zanchor
                 arg5 <- M.lazy (Prelude.pure 0)
                 zValue <- M.force z
                 rhs <- M.force arg5
                 if zValue > rhs then M.force z else nextEquation0
         _ -> nextEquation0

chooseM ::
  forall (a :: Type).
  (Ord a, Scalar a, Num a) => M.Th (L.ListT a) -> M.MemoristM a
chooseM arg0
  = do (M.tick :: M.MemoristM ())
       matched <- M.force arg0
       case matched of
         L.NilT -> Prelude.pure (Prelude.error "source undefined")
         L.ConsT y _
           -> do arg1 <- M.lazy (Prelude.pure 0)
                 yValue <- M.force y
                 rhs <- M.force arg1
                 if yValue < rhs then
                     Prelude.pure (Prelude.error "source undefined")
                 else
                     M.force y

orderedM ::
  forall (a :: Type).
  (Ord a, Scalar a, Num a) => M.Th a -> M.MemoristM a
orderedM x
  = do (M.tick :: M.MemoristM ())
       arg0 <- M.lazy
                 (L.ConsT x
                    <$> M.lazy (Prelude.pure (Prelude.error "source undefined")))
       chooseM arg0
