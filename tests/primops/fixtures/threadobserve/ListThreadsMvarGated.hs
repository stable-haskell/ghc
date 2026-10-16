-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: M1 probe 1 — live MVar-gated child enumeration.
--
-- Main settles a GC'd baseline, forks a child that blocks on a release
-- gate (alive, never DONE) during enumeration, and observes the cohort
-- delta plus membership. A second child spawned after the first snapshot
-- must not appear in it (snapshot independence), while the first snapshot
-- still names the gated child.
--
-- PENDING (M1, wired-unproven): no native outputs are captured yet (this
-- slice cannot run the oracle GHC). The coordinator must capture O0/O1
-- outputs plus transcripts before this case gates anything.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import GHC.Conc (listThreads)
import System.Mem (performGC)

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
  tid <- forkIO child
  takeMVar ready
  s1 <- listThreads
  print (length s1 - base)
  print (tid `elem` s1)
  tid2 <- forkIO child
  takeMVar ready
  print (tid2 `elem` s1)
  print (length s1 - base)
  putMVar gate ()
  putMVar gate ()
  takeMVar done
  takeMVar done
