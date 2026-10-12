-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IntegerArithmeticSlice (addC, subC, quot8, word8, quot16, word16) where

import GHC.Exts

-- Keep inputs dynamic and preserve the two-result primop in the captured STG.
{-# NOINLINE addC #-}
addC :: Int# -> Int# -> (# Int#, Int# #)
addC a b = addIntC# a b

{-# NOINLINE subC #-}
subC :: Int# -> Int# -> (# Int#, Int# #)
subC a b = subIntC# a b

{-# NOINLINE quot8 #-}
quot8 :: Int# -> Int# -> (# Int#, Int# #)
quot8 a b = case quotRemInt8# (intToInt8# a) (intToInt8# b) of
  (# q, r #) -> (# int8ToInt# q, int8ToInt# r #)

{-# NOINLINE word8 #-}
word8 :: Word# -> Word# -> (# Word#, Word# #)
word8 a b = case quotRemWord8# (wordToWord8# a) (wordToWord8# b) of
  (# q, r #) -> (# word8ToWord# q, word8ToWord# r #)

{-# NOINLINE quot16 #-}
quot16 :: Int# -> Int# -> (# Int#, Int# #)
quot16 a b = case quotRemInt16# (intToInt16# a) (intToInt16# b) of
  (# q, r #) -> (# int16ToInt# q, int16ToInt# r #)

{-# NOINLINE word16 #-}
word16 :: Word# -> Word# -> (# Word#, Word# #)
word16 a b = case quotRemWord16# (wordToWord16# a) (wordToWord16# b) of
  (# q, r #) -> (# word16ToWord# q, word16ToWord# r #)
