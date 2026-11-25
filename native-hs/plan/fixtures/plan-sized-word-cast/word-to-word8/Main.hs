{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct wordToWord8# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word8#, wordToWord8#)
import GHC.Word (Word (W#), Word8 (W8#))

{-# NOINLINE rawWordToWord8 #-}
rawWordToWord8 :: Word# -> Word8#
rawWordToWord8 value# = wordToWord8# value#

convert :: Word -> Word8
convert (W# value#) = W8# (rawWordToWord8 value#)

inputs :: [Word]
inputs = [0, 1, 254, 255, 256, 257, 0x8000000000000000, maxBound]

main :: IO ()
main = mapM_ (print . convert) inputs
