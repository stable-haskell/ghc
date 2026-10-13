-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Word(W#), Word#)
import Word64Slice

applyUnary :: (Word# -> Word#) -> Word -> Word
applyUnary f (W# n) = W# (f n)

applyBinary :: (Word# -> Word# -> Word#) -> Word -> Word -> Word
applyBinary f (W# s) (W# m) = W# (f s m)

-- Shared with Word64BitOpsCheck's differential output (unsigned decimals).
-- Covers zero, one, byte/halfword/word boundaries, the sign bit, all-ones,
-- interleaved nibbles and asymmetric hex pairs.
inputs :: [Word]
inputs =
  [ 0, 1, 2, 3, 127, 128, 255, 256, 32767, 32768, 65535, 65536
  , 2147483647, 2147483648, 4294967295, 4294967296
  , 9223372036854775807, 9223372036854775808, 18446744073709551615
  , 42, 0x0123456789ABCDEF, 0xFEDCBA9876543210, 0x8000000000000001
  , 0x5555555555555555, 0xAAAAAAAAAAAAAAAA, 0x8000000000000000
  ]

-- Bit-identical to the pair list exercised by Word64BitOpsCheck.
pairs :: [(Word, Word)]
pairs =
  [ (0, 0)
  , (0, 0xFFFFFFFFFFFFFFFF)
  , (0xFFFFFFFFFFFFFFFF, 0)
  , (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF)
  , (1, 0), (0, 1), (1, 1)
  , (1, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 1)
  , (0x8000000000000000, 0x8000000000000000)
  , (1, 0x8000000000000000), (0x8000000000000000, 1)
  , (0x5555555555555555, 0xAAAAAAAAAAAAAAAA)
  , (0xAAAAAAAAAAAAAAAA, 0x5555555555555555)
  , (0x5555555555555555, 0x5555555555555555)
  , (0xAAAAAAAAAAAAAAAA, 0xAAAAAAAAAAAAAAAA)
  , (0x0123456789ABCDEF, 0xFEDCBA9876543210)
  , (0xFEDCBA9876543210, 0x0123456789ABCDEF)
  , (0xFEDCBA9876543210, 0x0101010101010101)
  , (0x0101010101010101, 0xFEDCBA9876543210)
  , (0x8000000000000001, 0x8000000000000001)
  , (0x00000000FFFFFFFF, 0xFFFFFFFF00000000)
  , (0xFFFFFFFF00000000, 0x00000000FFFFFFFF)
  , (42, 0xFF), (0xFF, 42)
  , (0xDEADBEEF, 0x00FF00FF00FF00FF)
  , (0x00FF00FF00FF00FF, 0xDEADBEEF)
  , (0x8000000000000000, 0x0000000000000001)
  , (0x0000000000000001, 0x8000000000000000)
  , (0x7FFFFFFFFFFFFFFF, 0x8000000000000000)
  , (0x8000000000000000, 0x7FFFFFFFFFFFFFFF)
  , (7, 42), (42, 7)
  ]

unaryOps :: [(String, Word# -> Word#)]
unaryOps =
  [ ("popcount64", popcount64), ("leading64", leading64)
  , ("trailing64", trailing64), ("bswap64", bswap64), ("brev64", brev64)
  ]

binaryOps :: [(String, Word# -> Word# -> Word#)]
binaryOps =
  [ ("deposit64", deposit64), ("extract64", extract64)
  ]

main :: IO ()
main = do
  mapM_ runUnary unaryOps
  mapM_ runBinary binaryOps
  where
    runUnary (name, op) = mapM_ (\n -> putStrLn
      (name ++ " " ++ show n ++ " " ++ show (applyUnary op n))) inputs
    runBinary (name, op) = mapM_ (\(s, m) -> putStrLn
      (name ++ " " ++ show s ++ " " ++ show m ++ " " ++ show (applyBinary op s m))) pairs
