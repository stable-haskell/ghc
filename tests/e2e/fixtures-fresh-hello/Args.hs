-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: program-args variant, staged as Main.hs.
-- Run with argv ["alpha", "beta"]. Expected run: stdout `alpha\nbeta\n`
-- (11 bytes), empty stderr, exit 0.
module Main where
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  mapM_ putStrLn args
