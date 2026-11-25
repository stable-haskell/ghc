{-# LANGUAGE ExtendedLiterals, MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC Word16# literal fixture. The raw worker
-- has exactly one Word16# formal and one bounded Word16# literal; output is
-- observed through the ordinary Word16 wrapper. No expected outputs stored.
-- Fresh native capture and copied-JAR execution are UNRUN.
module Main where

import GHC.Exts (Word16#, plusWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawPlusWord16Lit #-}
rawPlusWord16Lit :: Word16# -> Word16#
rawPlusWord16Lit x = plusWord16# x 1#Word16

observe :: Word16 -> Word16
observe (W16# x) = W16# (rawPlusWord16Lit x)

inputs :: [Word16]
inputs = [0, 1, 2, 3, 7, 32767, 32768, 32769, 65534, 65535, 16384, 49152]

main :: IO ()
main = mapM_ (print . observe) inputs
