-- SPDX-License-Identifier: Apache-2.0
module Main where

import ArgvSlice (fullArgs, ordinaryArgs)
import Prelude

-- Argv-slice native driver (Goal 0028). Prints two sections back to
-- back, each a count line followed by one line per arg, and exits 0:
--
--   <ordinary count>
--   <ordinary arg 1>
--   ...
--   <full count>
--   <full argv[0]>
--   ...
--
-- The ordinary section excludes argv0 (getArgs); the full section
-- includes it (raw getFullProgArgv). Typecheck-only in this task;
-- execution queues behind the single heavy lease.

main :: IO ()
main = do
  ord <- ordinaryArgs
  mapM_ putStrLn (show (length ord) : ord)
  full <- fullArgs
  mapM_ putStrLn (show (length full) : full)
