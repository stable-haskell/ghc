-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Campaign entry point for the @LLVM Phase B@ expanded suite (@WO60@).
--
-- > LlvmPhaseBExpandedMain [--phase build|timing|all] [--blocks N]
-- >   [--workdir DIR]
--
-- @build@ holds the remote @ghc@ build lock (via the calling shell) and
-- compiles every oracle and LLVM binary; @timing@ runs lock-free paired
-- warm\/cold measurements. @all@ runs both (single-developer use).
module Main (main) where

import LlvmPhaseBExpandedRunner
  ( defaultConfig
  , runBuildPhase
  , runTimingPhase
  , wo60WorkDir
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

data Phase = Build | Timing | All

parseArgs :: [String] -> (Phase, Int, FilePath)
parseArgs = go (All, 5, wo60WorkDir)
  where
    go acc [] = acc
    go (_, blocks, work) ("--phase" : p : rest) = case p of
      "build" -> go (Build, blocks, work) rest
      "timing" -> go (Timing, blocks, work) rest
      _ -> go (All, blocks, work) rest
    go (phase, _, work) ("--blocks" : n : rest) = case readMaybe n of
      Just k -> go (phase, k, work) rest
      Nothing -> go (phase, 5, work) rest
    go (phase, blocks, _) ("--workdir" : dir : rest) =
      go (phase, blocks, dir) rest
    go acc (_ : rest) = go acc rest

main :: IO ()
main = do
  args <- getArgs
  let (phase, blocks, work) = parseArgs args
  cfg <- defaultConfig blocks work
  buildOk <- case phase of
    Timing -> return True
    _ -> runBuildPhase cfg
  timingOk <- case phase of
    Build -> return True
    _ -> if buildOk then runTimingPhase cfg else return False
  unlessAll buildOk timingOk
  where
    unlessAll b t
      | b && t = putStrLn "OVERALL campaign: PASS"
      | otherwise = do
          hPutStrLn stderr "OVERALL campaign: FAIL"
          exitWith (ExitFailure 1)
