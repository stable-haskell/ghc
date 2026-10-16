-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: M1 probe 3 — a retained snapshot keeps its
-- finished threads listed.
--
-- Main snapshots while the finished child is listed, keeps both the
-- snapshot and the child's ThreadId alive, and re-snapshots across major
-- GCs: the finished thread must still be listed (the array-element
-- retention edge). The isolation half — the snapshot alone, with no bare
-- holder rooted — is proven JVM-side by the narrow leg, which can root
-- exactly one of the two; Haskell-level GC subtlety (a 'show' thunk
-- retaining the ThreadId) makes the isolated comparison unobservable
-- here, so this case retains both and asserts the kept-listed outcome.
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
  s1 <- listThreads
  print (tid `elem` s1)
  let s1len = length s1
  performGC
  performGC
  s2 <- listThreads
  print (tid `elem` s2)
  print (tid `elem` s1)
  print (s1len == length s1)
