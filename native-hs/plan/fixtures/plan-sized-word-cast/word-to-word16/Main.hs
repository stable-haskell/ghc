{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct wordToWord16# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word16#, wordToWord16#)
import GHC.Word (Word (W#), Word16 (W16#))

{-# NOINLINE rawWordToWord16 #-}
rawWordToWord16 :: Word# -> Word16#
rawWordToWord16 value# = wordToWord16# value#

convert :: Word -> Word16
convert (W# value#) = W16# (rawWordToWord16 value#)

inputs :: [Word]
inputs = [0, 1, 65534, 65535, 65536, 65537, 0x8000000000000000, maxBound]

main :: IO ()
main = mapM_ (print . convert) inputs
