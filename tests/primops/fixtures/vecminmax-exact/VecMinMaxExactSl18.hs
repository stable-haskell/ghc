-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 18/30: shape Word32X4 (shape index 18,
-- 4 lanes, 4 cases). Covers full-corpus global rows 6048-6111
-- (64 vector rows: local 0-63 select min then max exactly as the
-- committed full entry arms for global 6048-6079 and
-- 6080-6111; local 64 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 18, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl18 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 64

-- wMinWord32X4: local cases 0-31 (global 6048-6079)
-- wMaxWord32X4: local cases 32-63 (global 6080-6111)

bSelAWord32X4 :: Int# -> Int# -> Word#
bSelAWord32X4 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X4 :: Int# -> Int# -> Word#
bSelBWord32X4 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord32X4 #-}
wMinWord32X4 :: Int# -> Int# -> Int#
wMinWord32X4 c s =
  case unpackWord32X4# (minWord32X4# (packWord32X4# (# wordToWord32# (bSelAWord32X4 c 0#), wordToWord32# (bSelAWord32X4 c 1#), wordToWord32# (bSelAWord32X4 c 2#), wordToWord32# (bSelAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bSelBWord32X4 c 0#), wordToWord32# (bSelBWord32X4 c 1#), wordToWord32# (bSelBWord32X4 c 2#), wordToWord32# (bSelBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord32X4 #-}
wMaxWord32X4 :: Int# -> Int# -> Int#
wMaxWord32X4 c s =
  case unpackWord32X4# (maxWord32X4# (packWord32X4# (# wordToWord32# (bSelAWord32X4 c 0#), wordToWord32# (bSelAWord32X4 c 1#), wordToWord32# (bSelAWord32X4 c 2#), wordToWord32# (bSelAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bSelBWord32X4 c 0#), wordToWord32# (bSelBWord32X4 c 1#), wordToWord32# (bSelBWord32X4 c 2#), wordToWord32# (bSelBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord32X4 0# 0#
  1# -> wMinWord32X4 0# 1#
  2# -> wMinWord32X4 0# 2#
  3# -> wMinWord32X4 0# 3#
  4# -> wMinWord32X4 0# 4#
  5# -> wMinWord32X4 0# 5#
  6# -> wMinWord32X4 0# 6#
  7# -> wMinWord32X4 0# 7#
  8# -> wMinWord32X4 1# 0#
  9# -> wMinWord32X4 1# 1#
  10# -> wMinWord32X4 1# 2#
  11# -> wMinWord32X4 1# 3#
  12# -> wMinWord32X4 1# 4#
  13# -> wMinWord32X4 1# 5#
  14# -> wMinWord32X4 1# 6#
  15# -> wMinWord32X4 1# 7#
  16# -> wMinWord32X4 2# 0#
  17# -> wMinWord32X4 2# 1#
  18# -> wMinWord32X4 2# 2#
  19# -> wMinWord32X4 2# 3#
  20# -> wMinWord32X4 2# 4#
  21# -> wMinWord32X4 2# 5#
  22# -> wMinWord32X4 2# 6#
  23# -> wMinWord32X4 2# 7#
  24# -> wMinWord32X4 3# 0#
  25# -> wMinWord32X4 3# 1#
  26# -> wMinWord32X4 3# 2#
  27# -> wMinWord32X4 3# 3#
  28# -> wMinWord32X4 3# 4#
  29# -> wMinWord32X4 3# 5#
  30# -> wMinWord32X4 3# 6#
  31# -> wMinWord32X4 3# 7#
  32# -> wMaxWord32X4 0# 0#
  33# -> wMaxWord32X4 0# 1#
  34# -> wMaxWord32X4 0# 2#
  35# -> wMaxWord32X4 0# 3#
  36# -> wMaxWord32X4 0# 4#
  37# -> wMaxWord32X4 0# 5#
  38# -> wMaxWord32X4 0# 6#
  39# -> wMaxWord32X4 0# 7#
  40# -> wMaxWord32X4 1# 0#
  41# -> wMaxWord32X4 1# 1#
  42# -> wMaxWord32X4 1# 2#
  43# -> wMaxWord32X4 1# 3#
  44# -> wMaxWord32X4 1# 4#
  45# -> wMaxWord32X4 1# 5#
  46# -> wMaxWord32X4 1# 6#
  47# -> wMaxWord32X4 1# 7#
  48# -> wMaxWord32X4 2# 0#
  49# -> wMaxWord32X4 2# 1#
  50# -> wMaxWord32X4 2# 2#
  51# -> wMaxWord32X4 2# 3#
  52# -> wMaxWord32X4 2# 4#
  53# -> wMaxWord32X4 2# 5#
  54# -> wMaxWord32X4 2# 6#
  55# -> wMaxWord32X4 2# 7#
  56# -> wMaxWord32X4 3# 0#
  57# -> wMaxWord32X4 3# 1#
  58# -> wMaxWord32X4 3# 2#
  59# -> wMaxWord32X4 3# 3#
  60# -> wMaxWord32X4 3# 4#
  61# -> wMaxWord32X4 3# 5#
  62# -> wMaxWord32X4 3# 6#
  63# -> wMaxWord32X4 3# 7#
  _ -> -1#
