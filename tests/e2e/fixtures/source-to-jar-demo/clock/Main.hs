-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Data.Word (Word64)
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import GHC.Exts (delay#)
import GHC.IO (IO (..))

-- Match the pinned GHC.Clock conversion when bracketing its Double API.
seconds :: Word64 -> Double
seconds ns = fromIntegral ns / 1000000000

-- Exercise the existing raw timer path through a normal IO action.
delay20ms :: IO ()
delay20ms = IO $ \s0 -> case delay# 20000# s0 of
  s1 -> (# s1, () #)

main :: IO ()
main = do
  n0 <- getMonotonicTimeNSec
  d0 <- getMonotonicTime
  n1 <- getMonotonicTimeNSec
  delay20ms
  n2 <- getMonotonicTimeNSec
  d1 <- getMonotonicTime
  n3 <- getMonotonicTimeNSec
  -- Predeclared semantic lower bound: 20 ms minus 3 ms timer granularity
  -- allowance. No origin value or maximum elapsed time is asserted.
  if not (n0 <= n1 && n1 <= n2 && n2 <= n3)
    then error "clock:ns-order"
    else if not (d0 <= d1)
      then error "clock:double-order"
      else if not (seconds n0 <= d0 && d0 <= seconds n1)
        then error "clock:before-bracket"
        else if not (seconds n2 <= d1 && d1 <= seconds n3)
          then error "clock:after-bracket"
          else if n2 - n1 < 17000000
            then error "clock:elapsed-below-17ms"
            else putStrLn "clock:ok"
