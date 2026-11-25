{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct wordToWord32# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word32#, wordToWord32#)
import GHC.Word (Word (W#), Word32 (W32#))

{-# NOINLINE rawWordToWord32 #-}
rawWordToWord32 :: Word# -> Word32#
rawWordToWord32 value# = wordToWord32# value#

convert :: Word -> Word32
convert (W# value#) = W32# (rawWordToWord32 value#)

inputs :: [Word]
inputs = [0, 1, 4294967294, 4294967295, 4294967296, 4294967297,
          0x8000000000000000, maxBound]

main :: IO ()
main = mapM_ (print . convert) inputs
