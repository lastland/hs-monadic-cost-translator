module BoundaryReferences where

import qualified Memorist.Memorist as M

evaluateReference :: M.Memorist s m => m a -> s -> M.Annotated a
evaluateReference = M.eval

evaluateInitialReference :: M.Memorist s m => m a -> M.Annotated a
evaluateInitialReference = M.eval1

extractReference :: M.Annotated a -> a
extractReference = M.value

runReference :: M.Memorist s m => m a -> s -> (M.Annotated a, s)
runReference = M.runM

baseRunnerPassed, baseProjectionPassed, annotationProjectionPassed, ancestralProjectionPassed :: ()
baseRunnerPassed = receive M.runMMBT
baseProjectionPassed = receive M.runMBT
annotationProjectionPassed = receive M.runAnnotT
ancestralProjectionPassed = receive M.runMT

receive :: a -> ()
receive _ = ()
