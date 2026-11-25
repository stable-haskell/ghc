{-# LANGUAGE ExtendedLiterals, MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC Word32# literal fixture. The raw worker
-- has exactly one Word32# formal and one bounded Word32# literal; output is
-- observed through the ordinary Word32 wrapper. No expected outputs stored.
-- Fresh native capture and copied-JAR execution are UNRUN.
module Main where

import GHC.Exts (Word32#, timesWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawTimesWord32Lit #-}
rawTimesWord32Lit :: Word32# -> Word32#
rawTimesWord32Lit x = timesWord32# x 3#Word32

observe :: Word32 -> Word32
observe (W32# x) = W32# (rawTimesWord32Lit x)

inputs :: [Word32]
inputs = [0, 1, 2, 3, 7, 2147483647, 2147483648, 2147483649, 4294967294, 4294967295, 1073741824, 3221225472]

main :: IO ()
main = mapM_ (print . observe) inputs
