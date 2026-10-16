-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: M1 probe 2 — finished child with a kept ThreadId.
--
-- The child runs to completion (polled to DONE via 'threadStatus', never
-- assumed) while main keeps its ThreadId; across a major GC the finished
-- thread must still be listed exactly once (membership plus uniqueness;
-- the JVM-side canonical-holder identity is proven by the narrow leg).
--
-- PENDING (M1, wired-unproven): no native outputs are captured yet (this
-- slice cannot run the oracle GHC). The coordinator must capture O0/O1
-- outputs plus transcripts before this case gates anything.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import GHC.Conc (ThreadId, ThreadStatus (..), listThreads, threadStatus)
import System.Mem (performGC)

pollDone :: ThreadId -> IO ()
pollDone t = do
  st <- threadStatus t
  case st of
    ThreadFinished -> pure ()
    ThreadDied -> pure ()
    _ -> threadDelay 1000 >> pollDone t

main :: IO ()
main = do
  done <- newEmptyMVar
  tid <- forkIO (putMVar done ())
  takeMVar done
  pollDone tid
  performGC
  snap <- listThreads
  print (tid `elem` snap)
  print (length (filter (== tid) snap) == 1)
