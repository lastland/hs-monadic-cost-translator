module Main (main) where

import Control.Monad (unless)
import DatatypesM (sampleM)
import qualified Memorist.Memorist as M
import System.Exit (die)

expectedRun :: M.ThName -> (M.Annotated Integer, M.ThName)
expectedRun start = (M.Annotated 7 (M.Annot (M.Cost 1) usage), M.nnext start)
  where
    -- readNested forces the argument, the More child, the End field, then the list head.
    names = take 4 (iterate M.nshift start)
    usage = foldr (\n -> M.insert (M.NameCost n (M.Cost 0))) M.empty names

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
