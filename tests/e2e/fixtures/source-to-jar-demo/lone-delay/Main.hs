-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (threadDelay)

-- Lone-threadDelay functional probe: the ONLY thread blocks in one
-- short threadDelay, then prints an exact fixed-bytes marker.
-- Single-threaded by construction: NO forkIO, NO MVar, NO clock
-- reads. NO timing assertion anywhere (no lower/upper bounds): the
-- ONLY signal is completes-with-exact-bytes (the Main.runIo idle
-- pump delivers the lone delay wakeup) vs timeout against the 120 s
-- run limit (pump missing). The test asserts the exact 14 stdout
-- bytes below, rc 0, empty stderr. There are no predicates, so there
-- are no error labels to assign.
--
-- The 50 ms delay is small enough that a working path finishes in
-- well under a second, so a hang is unambiguous against the 120 s
-- run timeout.
--
-- Prep-only, UNVERIFIED: written without any build or test run.
main :: IO ()
main = do
  threadDelay 50000
  putStrLn "lone-delay:ok"
