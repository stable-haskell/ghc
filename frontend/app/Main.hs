-- SPDX-License-Identifier: Apache-2.0
-- | Bootstrap for @ghc-jvm-frontend@: the real producer lives in
-- 'GhcJvm.Frontend.Driver'; this entry point only supplies the default
-- oracle libdir ('GhcJvm.Frontend.Paths.ghcLibdir') and the process
-- arguments. An explicit @--ghc-libdir@ on the command line overrides
-- the default inside 'GhcJvm.Frontend.Driver.runFrontend'.
module Main (main) where

import System.Environment (getArgs)

import GhcJvm.Frontend.Driver (runFrontend)
import qualified GhcJvm.Frontend.Paths as Paths

main :: IO ()
main = do
  args <- getArgs
  runFrontend Paths.ghcLibdir args
