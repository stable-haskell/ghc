{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar exit-status fixture: exitWith (ExitFailure 7).
-- Expected: status 7, empty stdout, empty stderr.
module Main (main) where

import Prelude (IO)
import System.Exit (exitWith, ExitCode (ExitFailure))

main :: IO ()
main = exitWith (ExitFailure 7)
