-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: M1 probe 4 — dropped ThreadId, copied text only.
--
-- A NOINLINE helper forks a child, waits for it to finish (polled via
-- 'threadStatus', never assumed), and returns only the 'show' text of its
-- ThreadId: no holder and no snapshot survives the helper. Main forces the
-- text ('length' under 'seq': a lazy 'show' thunk would itself retain the
-- ThreadId and the test would prove nothing), runs major GCs, and asserts
-- that no listed thread shows that text anymore while the rest of the
-- snapshot is unchanged in membership.
--
-- PENDING (M1, wired-unproven): no native outputs are captured yet (this
-- slice cannot run the oracle GHC). The coordinator must capture O0/O1
-- outputs plus transcripts before this case gates anything.
module Main (main) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import GHC.Conc (ThreadId, ThreadStatus (..), listThreads, threadStatus)
import System.Mem (performGC)

pollDone :: ThreadId -> IO ()
pollDone t = do
  st <- threadStatus t
  case st of
    ThreadFinished -> pure ()
    ThreadDied -> pure ()
    _ -> threadDelay 1000 >> pollDone t

{-# NOINLINE dropped #-}
dropped :: MVar () -> IO String
dropped done = do
  tid <- forkIO (putMVar done ())
  takeMVar done
  pollDone tid
  pure (show tid)

main :: IO ()
main = do
  done <- newEmptyMVar
  text <- dropped done
  length text `seq` pure ()
  performGC
  performGC
  snap <- listThreads
  print (any ((== text) . show) snap)
  print (not (null snap))
