-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)

-- Deterministic scheduling demo: every print boundary is MVar-gated, so
-- the marker order is construction-guaranteed. The parent blocks in
-- takeMVar until the child hands off (the scheduling property under
-- test: block/wakeup across two fibers); the test asserts the exact 48
-- stdout bytes below, rc 0, empty stderr.
--
-- Order: "sched:start" prints before the fork (guaranteed); the child
-- prints "sched:child" then signals `printed`; the parent takeMVars that
-- signal before printing "sched:parent" (guaranteed); the child also
-- signals `done`, which the parent takeMVars before printing "sched:done"
-- (strictly last, guaranteed).
--
-- No threadDelay: high-level delay is unlinkable in the current backend
-- (TimerManager needs the refused foreign op getMonotonicNSec, a
-- recorded genuine gap). MVar gating alone orders everything; timer
-- support is a separate product slice.
main :: IO ()
main = do
  putStrLn "sched:start"
  printed <- newEmptyMVar
  done <- newEmptyMVar
  _ <- forkIO (child printed done)
  takeMVar printed
  putStrLn "sched:parent"
  takeMVar done
  putStrLn "sched:done"

child :: MVar () -> MVar () -> IO ()
child printed done = do
  putStrLn "sched:child"
  putMVar printed ()
  putMVar done ()
