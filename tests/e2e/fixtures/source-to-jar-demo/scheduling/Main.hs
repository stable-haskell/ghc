-- SPDX-License-Identifier: Apache-2.0
module Main where

import GHC.Internal.Conc.IO (threadDelay)
import GHC.Internal.Conc.Sync (forkIO)
import GHC.Internal.MVar (MVar, newEmptyMVar, putMVar, takeMVar)

-- Deterministic scheduling demo: every print boundary is MVar-gated, so
-- the marker order is construction-guaranteed, never timing-gated. The
-- delays only exercise threadDelay on both threads and are never
-- asserted; the test asserts the exact 48 stdout bytes below, rc 0,
-- empty stderr.
--
-- Order: "sched:start" prints before the fork (guaranteed); the child
-- prints "sched:child" then signals `printed`; the parent takeMVars that
-- signal before printing "sched:parent" (guaranteed); the child also
-- signals `done`, which the parent takeMVars before printing "sched:done"
-- (strictly last, guaranteed).
main :: IO ()
main = do
  putStrLn "sched:start"
  printed <- newEmptyMVar
  done <- newEmptyMVar
  _ <- forkIO (child printed done)
  threadDelay 500000
  takeMVar printed
  putStrLn "sched:parent"
  takeMVar done
  putStrLn "sched:done"

child :: MVar () -> MVar () -> IO ()
child printed done = do
  threadDelay 50000
  putStrLn "sched:child"
  putMVar printed ()
  putMVar done ()
