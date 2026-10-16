-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 23/30: shape Word64X8 (shape index 23,
-- 8 lanes, 4 cases). Covers full-corpus global rows 6592-6719
-- (128 vector rows: local 0-127 select min then max exactly as the
-- committed full entry arms for global 6592-6655 and
-- 6656-6719; local 128 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 23, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl23 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 128

-- wMinWord64X8: local cases 0-63 (global 6592-6655)
-- wMaxWord64X8: local cases 64-127 (global 6656-6719)

bSelAWord64X8 :: Int# -> Int# -> Word#
bSelAWord64X8 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X8 :: Int# -> Int# -> Word#
bSelBWord64X8 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord64X8 #-}
wMinWord64X8 :: Int# -> Int# -> Int#
wMinWord64X8 c s =
  case unpackWord64X8# (minWord64X8# (packWord64X8# (# wordToWord64# (bSelAWord64X8 c 0#), wordToWord64# (bSelAWord64X8 c 1#), wordToWord64# (bSelAWord64X8 c 2#), wordToWord64# (bSelAWord64X8 c 3#), wordToWord64# (bSelAWord64X8 c 4#), wordToWord64# (bSelAWord64X8 c 5#), wordToWord64# (bSelAWord64X8 c 6#), wordToWord64# (bSelAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bSelBWord64X8 c 0#), wordToWord64# (bSelBWord64X8 c 1#), wordToWord64# (bSelBWord64X8 c 2#), wordToWord64# (bSelBWord64X8 c 3#), wordToWord64# (bSelBWord64X8 c 4#), wordToWord64# (bSelBWord64X8 c 5#), wordToWord64# (bSelBWord64X8 c 6#), wordToWord64# (bSelBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word64ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word64ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word64ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word64ToWord# a7)
        15# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord64X8 #-}
wMaxWord64X8 :: Int# -> Int# -> Int#
wMaxWord64X8 c s =
  case unpackWord64X8# (maxWord64X8# (packWord64X8# (# wordToWord64# (bSelAWord64X8 c 0#), wordToWord64# (bSelAWord64X8 c 1#), wordToWord64# (bSelAWord64X8 c 2#), wordToWord64# (bSelAWord64X8 c 3#), wordToWord64# (bSelAWord64X8 c 4#), wordToWord64# (bSelAWord64X8 c 5#), wordToWord64# (bSelAWord64X8 c 6#), wordToWord64# (bSelAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bSelBWord64X8 c 0#), wordToWord64# (bSelBWord64X8 c 1#), wordToWord64# (bSelBWord64X8 c 2#), wordToWord64# (bSelBWord64X8 c 3#), wordToWord64# (bSelBWord64X8 c 4#), wordToWord64# (bSelBWord64X8 c 5#), wordToWord64# (bSelBWord64X8 c 6#), wordToWord64# (bSelBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word64ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word64ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word64ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word64ToWord# a7)
        15# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord64X8 0# 0#
  1# -> wMinWord64X8 0# 1#
  2# -> wMinWord64X8 0# 2#
  3# -> wMinWord64X8 0# 3#
  4# -> wMinWord64X8 0# 4#
  5# -> wMinWord64X8 0# 5#
  6# -> wMinWord64X8 0# 6#
  7# -> wMinWord64X8 0# 7#
  8# -> wMinWord64X8 0# 8#
  9# -> wMinWord64X8 0# 9#
  10# -> wMinWord64X8 0# 10#
  11# -> wMinWord64X8 0# 11#
  12# -> wMinWord64X8 0# 12#
  13# -> wMinWord64X8 0# 13#
  14# -> wMinWord64X8 0# 14#
  15# -> wMinWord64X8 0# 15#
  16# -> wMinWord64X8 1# 0#
  17# -> wMinWord64X8 1# 1#
  18# -> wMinWord64X8 1# 2#
  19# -> wMinWord64X8 1# 3#
  20# -> wMinWord64X8 1# 4#
  21# -> wMinWord64X8 1# 5#
  22# -> wMinWord64X8 1# 6#
  23# -> wMinWord64X8 1# 7#
  24# -> wMinWord64X8 1# 8#
  25# -> wMinWord64X8 1# 9#
  26# -> wMinWord64X8 1# 10#
  27# -> wMinWord64X8 1# 11#
  28# -> wMinWord64X8 1# 12#
  29# -> wMinWord64X8 1# 13#
  30# -> wMinWord64X8 1# 14#
  31# -> wMinWord64X8 1# 15#
  32# -> wMinWord64X8 2# 0#
  33# -> wMinWord64X8 2# 1#
  34# -> wMinWord64X8 2# 2#
  35# -> wMinWord64X8 2# 3#
  36# -> wMinWord64X8 2# 4#
  37# -> wMinWord64X8 2# 5#
  38# -> wMinWord64X8 2# 6#
  39# -> wMinWord64X8 2# 7#
  40# -> wMinWord64X8 2# 8#
  41# -> wMinWord64X8 2# 9#
  42# -> wMinWord64X8 2# 10#
  43# -> wMinWord64X8 2# 11#
  44# -> wMinWord64X8 2# 12#
  45# -> wMinWord64X8 2# 13#
  46# -> wMinWord64X8 2# 14#
  47# -> wMinWord64X8 2# 15#
  48# -> wMinWord64X8 3# 0#
  49# -> wMinWord64X8 3# 1#
  50# -> wMinWord64X8 3# 2#
  51# -> wMinWord64X8 3# 3#
  52# -> wMinWord64X8 3# 4#
  53# -> wMinWord64X8 3# 5#
  54# -> wMinWord64X8 3# 6#
  55# -> wMinWord64X8 3# 7#
  56# -> wMinWord64X8 3# 8#
  57# -> wMinWord64X8 3# 9#
  58# -> wMinWord64X8 3# 10#
  59# -> wMinWord64X8 3# 11#
  60# -> wMinWord64X8 3# 12#
  61# -> wMinWord64X8 3# 13#
  62# -> wMinWord64X8 3# 14#
  63# -> wMinWord64X8 3# 15#
  64# -> wMaxWord64X8 0# 0#
  65# -> wMaxWord64X8 0# 1#
  66# -> wMaxWord64X8 0# 2#
  67# -> wMaxWord64X8 0# 3#
  68# -> wMaxWord64X8 0# 4#
  69# -> wMaxWord64X8 0# 5#
  70# -> wMaxWord64X8 0# 6#
  71# -> wMaxWord64X8 0# 7#
  72# -> wMaxWord64X8 0# 8#
  73# -> wMaxWord64X8 0# 9#
  74# -> wMaxWord64X8 0# 10#
  75# -> wMaxWord64X8 0# 11#
  76# -> wMaxWord64X8 0# 12#
  77# -> wMaxWord64X8 0# 13#
  78# -> wMaxWord64X8 0# 14#
  79# -> wMaxWord64X8 0# 15#
  80# -> wMaxWord64X8 1# 0#
  81# -> wMaxWord64X8 1# 1#
  82# -> wMaxWord64X8 1# 2#
  83# -> wMaxWord64X8 1# 3#
  84# -> wMaxWord64X8 1# 4#
  85# -> wMaxWord64X8 1# 5#
  86# -> wMaxWord64X8 1# 6#
  87# -> wMaxWord64X8 1# 7#
  88# -> wMaxWord64X8 1# 8#
  89# -> wMaxWord64X8 1# 9#
  90# -> wMaxWord64X8 1# 10#
  91# -> wMaxWord64X8 1# 11#
  92# -> wMaxWord64X8 1# 12#
  93# -> wMaxWord64X8 1# 13#
  94# -> wMaxWord64X8 1# 14#
  95# -> wMaxWord64X8 1# 15#
  96# -> wMaxWord64X8 2# 0#
  97# -> wMaxWord64X8 2# 1#
  98# -> wMaxWord64X8 2# 2#
  99# -> wMaxWord64X8 2# 3#
  100# -> wMaxWord64X8 2# 4#
  101# -> wMaxWord64X8 2# 5#
  102# -> wMaxWord64X8 2# 6#
  103# -> wMaxWord64X8 2# 7#
  104# -> wMaxWord64X8 2# 8#
  105# -> wMaxWord64X8 2# 9#
  106# -> wMaxWord64X8 2# 10#
  107# -> wMaxWord64X8 2# 11#
  108# -> wMaxWord64X8 2# 12#
  109# -> wMaxWord64X8 2# 13#
  110# -> wMaxWord64X8 2# 14#
  111# -> wMaxWord64X8 2# 15#
  112# -> wMaxWord64X8 3# 0#
  113# -> wMaxWord64X8 3# 1#
  114# -> wMaxWord64X8 3# 2#
  115# -> wMaxWord64X8 3# 3#
  116# -> wMaxWord64X8 3# 4#
  117# -> wMaxWord64X8 3# 5#
  118# -> wMaxWord64X8 3# 6#
  119# -> wMaxWord64X8 3# 7#
  120# -> wMaxWord64X8 3# 8#
  121# -> wMaxWord64X8 3# 9#
  122# -> wMaxWord64X8 3# 10#
  123# -> wMaxWord64X8 3# 11#
  124# -> wMaxWord64X8 3# 12#
  125# -> wMaxWord64X8 3# 13#
  126# -> wMaxWord64X8 3# 14#
  127# -> wMaxWord64X8 3# 15#
  _ -> -1#
