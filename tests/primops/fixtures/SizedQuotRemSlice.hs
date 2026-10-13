-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module SizedQuotRemSlice
  ( q8, r8, wq8, wr8, q16, r16, wq16, wr16
  , pq8, pw8, pq16, pw16, entry
  ) where

import GHC.Exts

-- Keep inputs dynamic and preserve each primop in the captured STG.
-- Narrowing in, widening out: the JVM leg passes raw Int#/Word# longs and
-- the compiled code performs the intToIntN#/wordToWordN# conversion first,
-- exactly like the pinned native leg.

{-# NOINLINE q8 #-}
q8 :: Int# -> Int# -> Int#
q8 a b = int8ToInt# (quotInt8# (intToInt8# a) (intToInt8# b))

{-# NOINLINE r8 #-}
r8 :: Int# -> Int# -> Int#
r8 a b = int8ToInt# (remInt8# (intToInt8# a) (intToInt8# b))

{-# NOINLINE wq8 #-}
wq8 :: Word# -> Word# -> Word#
wq8 a b = word8ToWord# (quotWord8# (wordToWord8# a) (wordToWord8# b))

{-# NOINLINE wr8 #-}
wr8 :: Word# -> Word# -> Word#
wr8 a b = word8ToWord# (remWord8# (wordToWord8# a) (wordToWord8# b))

{-# NOINLINE q16 #-}
q16 :: Int# -> Int# -> Int#
q16 a b = int16ToInt# (quotInt16# (intToInt16# a) (intToInt16# b))

{-# NOINLINE r16 #-}
r16 :: Int# -> Int# -> Int#
r16 a b = int16ToInt# (remInt16# (intToInt16# a) (intToInt16# b))

{-# NOINLINE wq16 #-}
wq16 :: Word# -> Word# -> Word#
wq16 a b = word16ToWord# (quotWord16# (wordToWord16# a) (wordToWord16# b))

{-# NOINLINE wr16 #-}
wr16 :: Word# -> Word# -> Word#
wr16 a b = word16ToWord# (remWord16# (wordToWord16# a) (wordToWord16# b))

{-# NOINLINE pq8 #-}
pq8 :: Int# -> Int# -> (# Int#, Int# #)
pq8 a b = case quotRemInt8# (intToInt8# a) (intToInt8# b) of
  (# q, r #) -> (# int8ToInt# q, int8ToInt# r #)

{-# NOINLINE pw8 #-}
pw8 :: Word# -> Word# -> (# Word#, Word# #)
pw8 a b = case quotRemWord8# (wordToWord8# a) (wordToWord8# b) of
  (# q, r #) -> (# word8ToWord# q, word8ToWord# r #)

{-# NOINLINE pq16 #-}
pq16 :: Int# -> Int# -> (# Int#, Int# #)
pq16 a b = case quotRemInt16# (intToInt16# a) (intToInt16# b) of
  (# q, r #) -> (# int16ToInt# q, int16ToInt# r #)

{-# NOINLINE pw16 #-}
pw16 :: Word# -> Word# -> (# Word#, Word# #)
pw16 a b = case quotRemWord16# (wordToWord16# a) (wordToWord16# b) of
  (# q, r #) -> (# word16ToWord# q, word16ToWord# r #)

-- Arity-1 stock link-gate probe (ghc_jvm build links Module.entry at
-- int -> int). Body reuses q8; the differential corpus covers q8 itself.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = q8 n 3#
