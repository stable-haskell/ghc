{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct word8ToWord# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word8#, word8ToWord#)
import GHC.Word (Word (W#), Word8 (W8#))

{-# NOINLINE rawWord8ToWord #-}
rawWord8ToWord :: Word8# -> Word#
rawWord8ToWord value# = word8ToWord# value#

convert :: Word8 -> Word
convert (W8# value#) = W# (rawWord8ToWord value#)

inputs :: [Word8]
inputs = [0, 1, 127, 128, 254, 255]

main :: IO ()
main = mapM_ (print . convert) inputs
