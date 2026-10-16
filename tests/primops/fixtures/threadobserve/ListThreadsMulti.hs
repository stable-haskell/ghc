-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: multi-fiber enumeration (main + 3 children).
--
-- Barrier discipline: every child signals readiness, then blocks on the
-- release gate (alive, never DONE) while main enumerates. No producer
-- wait: the observation requires no child completion, so finished-thread
-- latitude (pinned may-or-may-not) never arises for the observed cohort.
--
-- Only the cohort delta and membership are printed: the native baseline
-- includes RTS system threads with no JVM counterpart, so absolute
-- counts cannot agree across targets. A major GC before the baseline
-- snapshot settles any collectible finished thread, so the delta is
-- exact by construction rather than by luck. Order is unspecified, so
-- membership (not position) is observed.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM, replicateM_)
import GHC.Conc (listThreads)
import System.Mem (performGC)

nChildren :: Int
nChildren = 3

main :: IO ()
main = do
  ready <- newEmptyMVar
  gate <- newEmptyMVar
  done <- newEmptyMVar
  let child = do
        putMVar ready ()
        takeMVar gate
        putMVar done ()
  performGC
  base <- length <$> listThreads
  tids <- replicateM nChildren (forkIO child)
  replicateM_ nChildren (takeMVar ready)
  snap <- listThreads
  print (length snap - base)
  print (all (`elem` snap) tids)
  replicateM_ nChildren (putMVar gate ())
  replicateM_ nChildren (takeMVar done)
