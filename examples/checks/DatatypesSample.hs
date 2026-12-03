module Main (main) where

import Control.Monad (unless)
import DatatypesM (NestedT(..), readNestedM, sampleM)
import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M
import System.Exit (die)

expectedRun :: M.ThName -> (M.Annotated Integer, M.ThName)
expectedRun start = (M.Annotated 7 (M.Annot (M.Cost 1) usage), M.nnext start)
  where
    -- readNested forces the argument, the More child, the End field, then the list head.
    names = take 4 (iterate M.nshift start)
    usage = foldr (\n -> M.insert (M.NameCost n (M.Cost 0))) M.empty names

-- Vary one allocation in the handwritten producer at a time. All variants
-- return the same nested list and use the same consumer as sampleM.
data Layout = Original | ChildOutside | TailFirst | CopyHead deriving Show

control :: Layout -> M.MemoristM Integer
control layout = do
    root <- case layout of
        ChildOutside -> do
            child <- M.lazy end
            M.lazy (pure (MoreT child))
        _ -> M.lazy (MoreT <$> M.lazy end)
    readNestedM root
  where
    end = EndT <$> M.lazy items
    headAction = M.lazy (pure (7 :: Integer))
    tailAction = M.lazy (M.reprM ([8, 9] :: [Integer]))
    items = case layout of
        TailFirst -> do
            t <- tailAction
            h <- headAction
            pure (L.ConsT h t)
        CopyHead -> do
            h <- headAction
            t <- tailAction
            copy <- M.lazy (M.force h)
            pure (L.ConsT copy t)
        _ -> L.ConsT <$> headAction <*> tailAction

main :: IO ()
main = mapM_ check [M.nzero, M.nnext (M.nshift (M.fromInt 17))]
  where
    check start = do
        let actual = M.runM sampleM start
            expected = expectedRun start
        unless (actual == expected) $
            die ("DatatypesM.sampleM from " ++ show start ++
                  "\n  expected: " ++ show expected ++
                  "\n       got: " ++ show actual)
        unless (M.runM (control Original) start == expected) $
            die ("handwritten sample did not match the oracle from " ++ show start)
        mapM_ (reject start expected) [ChildOutside, TailFirst, CopyHead]
    reject start (wanted, next) layout = do
        let got@(result, finalName) = M.runM (control layout) start
            expectedNext = case layout of
                ChildOutside -> M.nnext next
                _ -> next
        unless (M.value result == M.value wanted && M.costAnnot result == M.costAnnot wanted
                && M.usageAnnot result /= M.usageAnnot wanted && finalName == expectedNext) $
            die (show layout ++ " from " ++ show start ++
                 ": expected value 7 and one tick with different usage paths and final name " ++
                 show expectedNext ++ ", got " ++ show got)
