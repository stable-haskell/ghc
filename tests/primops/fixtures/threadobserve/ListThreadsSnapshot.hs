-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: snapshot stability under concurrent spawn.
--
-- Main settles a GC'd baseline, takes @s1@ with two children alive, then
-- a live spawner thread concurrently forks two more children; main takes
-- @s2@ once all are ready. Every observed thread stays alive on a gate
-- through both snapshots (no DONE latitude, no producer wait).
--
-- Only cohort deltas are printed (absolute counts carry target-specific
-- system threads): +2 for the first cohort, +3 for the spawner plus the
-- second cohort. Stability is the re-read assertion: @s1@'s length bound
-- before the concurrent spawn still equals @length s1@ after @s2@ was
-- taken (a live-view implementation would fail it), and every @s1@
-- member is still present in @s2@ (membership, not prefix order: native
-- order is unspecified).
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM_)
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
  _ <- forkIO child
  _ <- forkIO child
  takeMVar ready
  takeMVar ready
  s1 <- listThreads
  print (length s1 - base)
  let s1len = length s1
  -- Concurrent spawner: forks two more children, then parks itself on
  -- its own gate so it is alive (counted) during s2.
  sGate <- newEmptyMVar
  sDone <- newEmptyMVar
  _ <- forkIO $ do
    _ <- forkIO child
    _ <- forkIO child
    takeMVar sGate
    putMVar sDone ()
  takeMVar ready
  takeMVar ready
  s2 <- listThreads
  print (length s2 - length s1)
  print (s1len == length s1)
  print (all (`elem` s2) s1)
  replicateM_ 4 (putMVar gate ())
  putMVar sGate ()
  replicateM_ 4 (takeMVar done)
  takeMVar sDone
