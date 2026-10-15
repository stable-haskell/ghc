-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native driver for the SIMD struct slice: prints the 30 observer
-- checksums plus the combined entry, one row per input, for inputs 0-7.
-- Compilable by the pinned GHC; running needs a SIMD-capable native
-- backend (NCG on x86_64 with SSE2 for the 128-bit rows, LLVM
-- (@-fllvm@) elsewhere and for the wide rows -- see the testsuite
-- @simd/should_run/all.T@ constraints and the fixture README).
module Main where

import GHC.Exts (Int (I#), Int#)
import VecStructSlice

observers :: [(String, Int# -> Int#)]
observers =
  [ ("Int8X16", obsInt8X16)
  , ("Int16X8", obsInt16X8)
  , ("Int32X4", obsInt32X4)
  , ("Int64X2", obsInt64X2)
  , ("Int8X32", obsInt8X32)
  , ("Int16X16", obsInt16X16)
  , ("Int32X8", obsInt32X8)
  , ("Int64X4", obsInt64X4)
  , ("Int8X64", obsInt8X64)
  , ("Int16X32", obsInt16X32)
  , ("Int32X16", obsInt32X16)
  , ("Int64X8", obsInt64X8)
  , ("Word8X16", obsWord8X16)
  , ("Word16X8", obsWord16X8)
  , ("Word32X4", obsWord32X4)
  , ("Word64X2", obsWord64X2)
  , ("Word8X32", obsWord8X32)
  , ("Word16X16", obsWord16X16)
  , ("Word32X8", obsWord32X8)
  , ("Word64X4", obsWord64X4)
  , ("Word8X64", obsWord8X64)
  , ("Word16X32", obsWord16X32)
  , ("Word32X16", obsWord32X16)
  , ("Word64X8", obsWord64X8)
  , ("FloatX4", obsFloatX4)
  , ("DoubleX2", obsDoubleX2)
  , ("FloatX8", obsFloatX8)
  , ("DoubleX4", obsDoubleX4)
  , ("FloatX16", obsFloatX16)
  , ("DoubleX8", obsDoubleX8)
  ]

main :: IO ()
main = mapM_ observe [0 .. 7]
  where
    observe n@(I# i) = do
      putStrLn ("input " ++ show n)
      mapM_ (\o -> row i o) observers
      putStrLn ("entry " ++ show (I# (entry i)))
    row :: Int# -> (String, Int# -> Int#) -> IO ()
    row i (name, f) = putStrLn (name ++ " " ++ show (I# (f i)))
