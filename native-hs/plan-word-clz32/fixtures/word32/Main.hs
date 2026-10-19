-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; native capture and JVM qualification remain UNRUN.
-- rawClz32# counts only the original low32 bits and returns a full Word.
module Main (main) where

import Data.Bits (shiftL)
import Data.Word (Word)
import GHC.Exts

{-# NOINLINE rawClz32 #-}
rawClz32 :: Word# -> Word#
rawClz32 x = clz32# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawClz32 bits))

inputs :: [Word]
inputs =
  [0,1,2,3,0x7fffffff,0x80000000,0xffffffff
  ,0x100000000,0x100000001,0xffffffff00000000,0xabcdef0000000000
  ,0x00000000ffff0000,0x0000000080000000,0x000000000000ffff
  ,0x1234abcddeadbeef,0x55555555aaaaaaaa,0xaaaaaaaa55555555]
  ++ [shiftL 1 bit | bit <- [0..63 :: Int]]
  ++ [fromIntegral (p + delta)
     | p <- [1,2,15,16,31,32,63 :: Int], delta <- [-1,0,1]]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
