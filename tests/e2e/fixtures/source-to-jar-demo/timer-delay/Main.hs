-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)

-- Deterministic timer demo: every print boundary is MVar-gated, so
-- the marker order is construction-guaranteed. The parent blocks in
-- takeMVar until the child hands off; threadDelay calls exercise the
-- timer path on both threads but gate NOTHING -- no timing assumption
-- is load-bearing anywhere. The test asserts the exact 48 stdout
-- bytes below, rc 0, empty stderr.
--
-- Order: "timer:start" prints before the fork (guaranteed); the child
-- delays, prints "timer:child", then signals `printed`; the parent
-- takeMVars that signal before printing "timer:parent" (guaranteed);
-- the child also signals `done`, which the parent takeMVars before
-- printing "timer:done" (strictly last, guaranteed).
--
-- QUALIFIED 2026-10-16 (packaged JVM leg): high-level threadDelay
-- links and runs via the flag-0 raw-delay route (rtsSupportsBoundThreads
-- lowers to 0; the retained TimerManager arm links but never runs).
-- Exact 48B markers, empty stderr, rc 0; NOT a full TimerManager
-- startup claim. JVM-executed bytes ffffa808 (pre-comment sha); code below
-- unchanged by qualification. Native leg PASS 2026-10-16 on the 170bd04a
-- comment version (comments-only delta; code identical across versions).
main :: IO ()
main = do
  putStrLn "timer:start"
  printed <- newEmptyMVar
  done <- newEmptyMVar
  _ <- forkIO (child printed done)
  threadDelay 1000
  takeMVar printed
  putStrLn "timer:parent"
  takeMVar done
  putStrLn "timer:done"

child :: MVar () -> MVar () -> IO ()
child printed done = do
  threadDelay 1000
  putStrLn "timer:child"
  putMVar printed ()
  putMVar done ()
