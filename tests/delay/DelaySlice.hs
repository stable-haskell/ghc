-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Goal 0024 D1 delay# native-differential probe (PROOF ONLY).
--
-- Calls @delay#@ directly (not the @threadDelay@ wrapper) with the
-- @Int@ microseconds from argv, and prints the wall-clock elapsed
-- microseconds. The runner (@run_delay_diff.py@) compares native
-- elapsed against the JVM deadline mapping: never-early for
-- millisecond-scale inputs, prompt return for zero/negative, and
-- still-parked (runner timeout, no early return or crash) for the
-- overflow input. No qualification claims beyond that matrix.
module Main where

import GHC.Prim (delay#)
import GHC.Exts (Int(..))
import GHC.Types (IO(..))
import System.Environment (getArgs)
import Data.Time.Clock (getCurrentTime, diffUTCTime)

main :: IO ()
main = do
  [a] <- getArgs
  let n = read a :: Int
  t0 <- getCurrentTime
  case n of
    I# n# -> IO (\s -> case delay# n# s of s' -> (# s', () #))
  t1 <- getCurrentTime
  let us = floor (realToFrac (diffUTCTime t1 t0) * 1000000) :: Integer
  putStrLn ("input=" ++ show n ++ " elapsed_us=" ++ show us)
