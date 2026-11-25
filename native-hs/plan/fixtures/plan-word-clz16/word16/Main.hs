-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; native capture and JVM qualification remain UNRUN.
-- rawClz16# counts only the original low16 bits and returns a full Word.
module Main (main) where

import Data.Bits (shiftL)
import Data.Word (Word)
import GHC.Exts

{-# NOINLINE rawClz16 #-}
rawClz16 :: Word# -> Word#
rawClz16 x = clz16# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawClz16 bits))

inputs :: [Word]
inputs =
  [0,1,2,4,8,16,32,64,128,255,256,257,0x8000,0xffff
  ,0x10000,0x8000000000000000,0x8000000000000001
  ,0xffff0000,0xabcd1234,0xabcd0001,0x12348000
  ,0x5555555555555555,0xaaaaaaaaaaaaaaaa,0x0123456789abcdef]
  ++ [shiftL 1 bit | bit <- [0..63 :: Int]]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
