-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IntegerWideSlice (wide, quot32, word32) where
import GHC.Exts

{-# NOINLINE wide #-}
wide :: Int# -> Int# -> (# Int#, Int#, Int# #)
wide a b = timesInt2# a b

{-# NOINLINE quot32 #-}
quot32 :: Int# -> Int# -> (# Int#, Int# #)
quot32 a b = case quotRemInt32# (intToInt32# a) (intToInt32# b) of
  (# q, r #) -> (# int32ToInt# q, int32ToInt# r #)

{-# NOINLINE word32 #-}
word32 :: Word# -> Word# -> (# Word#, Word# #)
word32 a b = case quotRemWord32# (wordToWord32# a) (wordToWord32# b) of
  (# q, r #) -> (# word32ToWord# q, word32ToWord# r #)
