module Unqualified where

import Memorist.Memorist (Annotated, MemoristM, eval1)

evaluate :: MemoristM Int -> Annotated Int
evaluate = eval1
