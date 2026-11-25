{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct word16ToWord# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word16#, word16ToWord#)
import GHC.Word (Word (W#), Word16 (W16#))

{-# NOINLINE rawWord16ToWord #-}
rawWord16ToWord :: Word16# -> Word#
rawWord16ToWord value# = word16ToWord# value#

convert :: Word16 -> Word
convert (W16# value#) = W# (rawWord16ToWord value#)

inputs :: [Word16]
inputs = [0, 1, 32767, 32768, 65534, 65535]

main :: IO ()
main = mapM_ (print . convert) inputs
