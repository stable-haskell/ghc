-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source shape for the pinned GHC 9.14, 64-bit Word# profile.
-- Actual source capture and native/JAR differential qualification remain UNRUN.
module Main (main) where

import GHC.Exts (Word#, bitReverse#)
import GHC.Word (Word (W#))
import System.Environment (getArgs)

{-# NOINLINE rawBitReverse #-}
rawBitReverse :: Word# -> Word#
rawBitReverse value = bitReverse# value

{-# NOINLINE observe #-}
observe :: Word -> Word
observe (W# value) = W# (rawBitReverse value)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [input] -> print (observe (read input :: Word))
    _ -> mapM_ (print . observe)
      [0, 1, 2, 0x8000000000000000, 0x0123456789abcdef,
       0xfedcba9876543210, maxBound]
