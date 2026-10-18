-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#)

-- Original primitive-literal dispatch. The normalized DEFAULT-first JSTG
-- and unique original-worker eligibility still need a fresh pinned capture.
{-# NOINLINE rawChoose #-}
rawChoose :: Int# -> Int#
rawChoose x = case x of
  0# -> 42#
  1# -> -7#
  _ -> -3#

observe :: Int -> String
observe (I# x) = show (I# (rawChoose x))

-- 24 signed 64-bit probes: both explicit tags, DEFAULT, asymmetry, high bits,
-- and both machine bounds. No stored native/JVM stdout is an oracle.
inputs :: [Int]
inputs =
  [0,1,-1,2,-2,7,-7,42,-42,127,-128,255,-256,65535,-65536
  ,2147483647,-2147483648,4294967295,-4294967296
  ,4611686018427387904,-4611686018427387904
  ,9223372036854775807,-9223372036854775808,3]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
