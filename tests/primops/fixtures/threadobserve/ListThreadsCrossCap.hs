-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: cross-capability enumeration (main + forkOn 0/1).
--
-- Run with @+RTS -N2 -RTS@ (recorded in the driver and transcripts); the
-- printed capability count pins that the flag took effect.
-- Same barrier discipline as 'ListThreadsMulti': children stay alive on
-- the gate during enumeration (no DONE latitude, no producer wait), a
-- major GC settles the baseline, and only the cohort delta and
-- membership are observed (order unspecified; absolute counts carry
-- target-specific system threads).
module Main (main) where

import Control.Concurrent (forkOn, newEmptyMVar, putMVar, takeMVar)
import GHC.Conc (getNumCapabilities, listThreads)
import System.Mem (performGC)

main :: IO ()
main = do
  caps <- getNumCapabilities
  print caps
  ready <- newEmptyMVar
  gate <- newEmptyMVar
  done <- newEmptyMVar
  let child = do
        putMVar ready ()
        takeMVar gate
        putMVar done ()
  performGC
  base <- length <$> listThreads
  ta <- forkOn 0 child
  tb <- forkOn 1 child
  takeMVar ready
  takeMVar ready
  snap <- listThreads
  print (length snap - base)
  print (all (`elem` snap) [ta, tb])
  putMVar gate ()
  putMVar gate ()
  takeMVar done
  takeMVar done
