{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR input. Fresh capture must retain the
-- direct word32ToWord# worker; no expected output is stored in this fixture.
module Main where

import GHC.Exts (Word#, Word32#, word32ToWord#)
import GHC.Word (Word (W#), Word32 (W32#))

{-# NOINLINE rawWord32ToWord #-}
rawWord32ToWord :: Word32# -> Word#
rawWord32ToWord value# = word32ToWord# value#

convert :: Word32 -> Word
convert (W32# value#) = W# (rawWord32ToWord value#)

inputs :: [Word32]
inputs = [0, 1, 2147483647, 2147483648, 4294967294, 4294967295]

main :: IO ()
main = mapM_ (print . convert) inputs
