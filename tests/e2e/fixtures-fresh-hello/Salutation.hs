-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: renamed-helper / NOINLINE-action fixture.
-- Staged alongside the staged Main.hs and imported qualified under a
-- renamed qualifier (`import qualified Salutation as Hello`).
-- Expected run (via the staged Main): stdout `Hello Helper!\n`
-- (14 bytes), empty stderr, exit 0.
module Salutation (greetAction) where
greeting :: String
greeting = "Hello Helper!"
{-# NOINLINE greetAction #-}
greetAction :: IO ()
greetAction = putStrLn greeting
