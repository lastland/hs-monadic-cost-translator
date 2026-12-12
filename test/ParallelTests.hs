-- | Keep the GHC sessions and environment changes of each test worker isolated.
module ParallelTests (runWithWorkers) where

import Control.Concurrent.Async (concurrently, mapConcurrently)
import Control.Exception (onException)
import Control.Monad (unless, when)
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (ExitCode(..))
import System.Process
    ( CreateProcess(create_group), interruptProcessGroupOf, proc, waitForProcess
    , withCreateProcess )

-- A failed comparison returns False after all cases have run. Let the other
-- checks finish too. Exceptions and worker failures instead cancel the run.
runWithWorkers :: FilePath -> [[String]] -> IO Bool -> IO (Bool, [String])
runWithWorkers executable workers references = do
    when (any null workers) (fail "empty test selectors would restart the full suite")
    ((passed, referenceTime), results) <-
        concurrently (timed "references" references) (mapConcurrently run workers)
    pure (passed, referenceTime : map snd results)
  where
    run selectors = timed (unwords selectors) $ do
        let command = (proc executable selectors) {create_group = True}
        status <- withCreateProcess command $ \_ _ _ child ->
            -- Include any running compilers and observers in cancellation.
            waitForProcess child `onException` interruptProcessGroupOf child
        unless (status == ExitSuccess) $
            fail ("test worker failed (" ++ show status ++ "): " ++ unwords selectors)

timed :: String -> IO a -> IO (a, String)
timed label action = do
    start <- getMonotonicTimeNSec
    result <- action
    end <- getMonotonicTimeNSec
    let seconds = (end - start) `div` 1000000000
    pure (result, "Test time: " ++ show seconds ++ "s / " ++ label)
