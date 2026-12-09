-- SPDX-License-Identifier: Apache-2.0
-- | Entry point for the unified single-binary @ghc@ driver: classify
-- argv once, then serve in-process or forward to the underlying GHC
-- driver. See 'GHC.Driver.UnifiedCli'.
module Main (main) where

import GHC.Driver.UnifiedCli (runUnified)
import System.Environment (getArgs)
import System.Exit (exitWith)

-- | Classify and serve; propagate the resident exit code.
main :: IO ()
main = getArgs >>= runUnified >>= exitWith
