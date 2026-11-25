-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Source shape for pinned GHC 9.14 sized unsigned quot/rem lowering.
-- Native and JAR differential qualification remain UNRUN.
module Main (main) where

import GHC.Exts (Word8#, Word16#, Word32#, quotWord8#, remWord8#,
                 quotWord16#, remWord16#, quotWord32#, remWord32#)
import GHC.Word (Word8 (W8#), Word16 (W16#), Word32 (W32#))

{-# NOINLINE rawQuotWord8 #-}
rawQuotWord8 :: Word8# -> Word8# -> Word8#
rawQuotWord8 dividend divisor = quotWord8# dividend divisor

{-# NOINLINE rawRemWord8 #-}
rawRemWord8 :: Word8# -> Word8# -> Word8#
rawRemWord8 dividend divisor = remWord8# dividend divisor

{-# NOINLINE rawQuotWord16 #-}
rawQuotWord16 :: Word16# -> Word16# -> Word16#
rawQuotWord16 dividend divisor = quotWord16# dividend divisor

{-# NOINLINE rawRemWord16 #-}
rawRemWord16 :: Word16# -> Word16# -> Word16#
rawRemWord16 dividend divisor = remWord16# dividend divisor

{-# NOINLINE rawQuotWord32 #-}
rawQuotWord32 :: Word32# -> Word32# -> Word32#
rawQuotWord32 dividend divisor = quotWord32# dividend divisor

{-# NOINLINE rawRemWord32 #-}
rawRemWord32 :: Word32# -> Word32# -> Word32#
rawRemWord32 dividend divisor = remWord32# dividend divisor

observeQ8, observeR8 :: Word8 -> Word8 -> Word8
observeQ8 (W8# a) (W8# b) = W8# (rawQuotWord8 a b)
observeR8 (W8# a) (W8# b) = W8# (rawRemWord8 a b)

observeQ16, observeR16 :: Word16 -> Word16 -> Word16
observeQ16 (W16# a) (W16# b) = W16# (rawQuotWord16 a b)
observeR16 (W16# a) (W16# b) = W16# (rawRemWord16 a b)

observeQ32, observeR32 :: Word32 -> Word32 -> Word32
observeQ32 (W32# a) (W32# b) = W32# (rawQuotWord32 a b)
observeR32 (W32# a) (W32# b) = W32# (rawRemWord32 a b)

main :: IO ()
main = do
  print [observeQ8 a b | (a,b) <- pairs8]
  print [observeR8 a b | (a,b) <- pairs8]
  print [observeQ16 a b | (a,b) <- pairs16]
  print [observeR16 a b | (a,b) <- pairs16]
  print [observeQ32 a b | (a,b) <- pairs32]
  print [observeR32 a b | (a,b) <- pairs32]
  where
    pairs8 = [(0,1), (1,1), (7,3), (255,2), (200,17), (128,127)] :: [(Word8,Word8)]
    pairs16 = [(0,1), (1,1), (1000,3), (65535,2), (49152,255), (32768,32767)] :: [(Word16,Word16)]
    pairs32 = [(0,1), (1,1), (100000,3), (maxBound,2), (0x80000000,0xffff), (0xfedcba98,17)] :: [(Word32,Word32)]
