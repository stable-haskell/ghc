-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: exit-code variant, staged as Main.hs.
-- Expected run: exit code 3 with EMPTY stdout and EMPTY stderr.
module Main where
import System.Exit (ExitCode (ExitFailure), exitWith)
main :: IO ()
main = exitWith (ExitFailure 3)
