-- Compiled with the generated observers, not linked into the test executable.
module ObserverSupport (valueAndCost, ticks, scalarCost) where

import qualified Memorist.Memorist as M

valueAndCost :: M.Demand a => M.MemoristM a -> (a, Integer)
valueAndCost action =
    let result = M.eval1 action
        actual = M.value result
    in (actual, M.toInteger (M.calcCost result (M.fullDemand actual)))

ticks :: M.Demand a => M.MemoristM a -> Integer
ticks = snd . valueAndCost

-- A failure's entry cost must not demand its bottom result.
scalarCost :: M.MemoristM Int -> Integer
scalarCost action = M.toInteger (M.calcCost (M.eval1 action) 0)
