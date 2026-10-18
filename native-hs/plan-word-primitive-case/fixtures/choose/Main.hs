-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Word (W#), Word#)

-- Original full-Word dispatch, including high-bit tags AND return values.
-- Normalized DEFAULT-first capture/unique auto eligibility remain BET.
{-# NOINLINE rawChooseWord #-}
rawChooseWord :: Word# -> Word#
rawChooseWord x = case x of
  0## -> 18446744073709551615##
  18446744073709551615## -> 9223372036854775808##
  _ -> 1##

observe :: Word -> String
observe (W# x) = show (W# (rawChooseWord x))

-- 24 full unsigned 64-bit probes. Every output bit is observed, without
-- masks or normalization. No stored native/JVM stdout is an oracle.
inputs :: [Word]
inputs =
  [0,18446744073709551615,1,2,3,7,42,255,256,65535,65536
  ,2147483647,2147483648,4294967295,4294967296
  ,9223372036854775807,9223372036854775808,9223372036854775809
  ,18446744073709551614,6148914691236517205,12297829382473034410
  ,81985529216486895,18364758544493064720,4611686018427387904]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
