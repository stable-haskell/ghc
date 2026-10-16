-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 19/30: shape Word32X8 (shape index 19,
-- 8 lanes, 4 cases). Covers full-corpus global rows 6112-6239
-- (128 vector rows: local 0-127 select min then max exactly as the
-- committed full entry arms for global 6112-6175 and
-- 6176-6239; local 128 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 19, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl19 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 128

-- wMinWord32X8: local cases 0-63 (global 6112-6175)
-- wMaxWord32X8: local cases 64-127 (global 6176-6239)

bSelAWord32X8 :: Int# -> Int# -> Word#
bSelAWord32X8 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X8 :: Int# -> Int# -> Word#
bSelBWord32X8 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord32X8 #-}
wMinWord32X8 :: Int# -> Int# -> Int#
wMinWord32X8 c s =
  case unpackWord32X8# (minWord32X8# (packWord32X8# (# wordToWord32# (bSelAWord32X8 c 0#), wordToWord32# (bSelAWord32X8 c 1#), wordToWord32# (bSelAWord32X8 c 2#), wordToWord32# (bSelAWord32X8 c 3#), wordToWord32# (bSelAWord32X8 c 4#), wordToWord32# (bSelAWord32X8 c 5#), wordToWord32# (bSelAWord32X8 c 6#), wordToWord32# (bSelAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bSelBWord32X8 c 0#), wordToWord32# (bSelBWord32X8 c 1#), wordToWord32# (bSelBWord32X8 c 2#), wordToWord32# (bSelBWord32X8 c 3#), wordToWord32# (bSelBWord32X8 c 4#), wordToWord32# (bSelBWord32X8 c 5#), wordToWord32# (bSelBWord32X8 c 6#), wordToWord32# (bSelBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord32X8 #-}
wMaxWord32X8 :: Int# -> Int# -> Int#
wMaxWord32X8 c s =
  case unpackWord32X8# (maxWord32X8# (packWord32X8# (# wordToWord32# (bSelAWord32X8 c 0#), wordToWord32# (bSelAWord32X8 c 1#), wordToWord32# (bSelAWord32X8 c 2#), wordToWord32# (bSelAWord32X8 c 3#), wordToWord32# (bSelAWord32X8 c 4#), wordToWord32# (bSelAWord32X8 c 5#), wordToWord32# (bSelAWord32X8 c 6#), wordToWord32# (bSelAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bSelBWord32X8 c 0#), wordToWord32# (bSelBWord32X8 c 1#), wordToWord32# (bSelBWord32X8 c 2#), wordToWord32# (bSelBWord32X8 c 3#), wordToWord32# (bSelBWord32X8 c 4#), wordToWord32# (bSelBWord32X8 c 5#), wordToWord32# (bSelBWord32X8 c 6#), wordToWord32# (bSelBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord32X8 0# 0#
  1# -> wMinWord32X8 0# 1#
  2# -> wMinWord32X8 0# 2#
  3# -> wMinWord32X8 0# 3#
  4# -> wMinWord32X8 0# 4#
  5# -> wMinWord32X8 0# 5#
  6# -> wMinWord32X8 0# 6#
  7# -> wMinWord32X8 0# 7#
  8# -> wMinWord32X8 0# 8#
  9# -> wMinWord32X8 0# 9#
  10# -> wMinWord32X8 0# 10#
  11# -> wMinWord32X8 0# 11#
  12# -> wMinWord32X8 0# 12#
  13# -> wMinWord32X8 0# 13#
  14# -> wMinWord32X8 0# 14#
  15# -> wMinWord32X8 0# 15#
  16# -> wMinWord32X8 1# 0#
  17# -> wMinWord32X8 1# 1#
  18# -> wMinWord32X8 1# 2#
  19# -> wMinWord32X8 1# 3#
  20# -> wMinWord32X8 1# 4#
  21# -> wMinWord32X8 1# 5#
  22# -> wMinWord32X8 1# 6#
  23# -> wMinWord32X8 1# 7#
  24# -> wMinWord32X8 1# 8#
  25# -> wMinWord32X8 1# 9#
  26# -> wMinWord32X8 1# 10#
  27# -> wMinWord32X8 1# 11#
  28# -> wMinWord32X8 1# 12#
  29# -> wMinWord32X8 1# 13#
  30# -> wMinWord32X8 1# 14#
  31# -> wMinWord32X8 1# 15#
  32# -> wMinWord32X8 2# 0#
  33# -> wMinWord32X8 2# 1#
  34# -> wMinWord32X8 2# 2#
  35# -> wMinWord32X8 2# 3#
  36# -> wMinWord32X8 2# 4#
  37# -> wMinWord32X8 2# 5#
  38# -> wMinWord32X8 2# 6#
  39# -> wMinWord32X8 2# 7#
  40# -> wMinWord32X8 2# 8#
  41# -> wMinWord32X8 2# 9#
  42# -> wMinWord32X8 2# 10#
  43# -> wMinWord32X8 2# 11#
  44# -> wMinWord32X8 2# 12#
  45# -> wMinWord32X8 2# 13#
  46# -> wMinWord32X8 2# 14#
  47# -> wMinWord32X8 2# 15#
  48# -> wMinWord32X8 3# 0#
  49# -> wMinWord32X8 3# 1#
  50# -> wMinWord32X8 3# 2#
  51# -> wMinWord32X8 3# 3#
  52# -> wMinWord32X8 3# 4#
  53# -> wMinWord32X8 3# 5#
  54# -> wMinWord32X8 3# 6#
  55# -> wMinWord32X8 3# 7#
  56# -> wMinWord32X8 3# 8#
  57# -> wMinWord32X8 3# 9#
  58# -> wMinWord32X8 3# 10#
  59# -> wMinWord32X8 3# 11#
  60# -> wMinWord32X8 3# 12#
  61# -> wMinWord32X8 3# 13#
  62# -> wMinWord32X8 3# 14#
  63# -> wMinWord32X8 3# 15#
  64# -> wMaxWord32X8 0# 0#
  65# -> wMaxWord32X8 0# 1#
  66# -> wMaxWord32X8 0# 2#
  67# -> wMaxWord32X8 0# 3#
  68# -> wMaxWord32X8 0# 4#
  69# -> wMaxWord32X8 0# 5#
  70# -> wMaxWord32X8 0# 6#
  71# -> wMaxWord32X8 0# 7#
  72# -> wMaxWord32X8 0# 8#
  73# -> wMaxWord32X8 0# 9#
  74# -> wMaxWord32X8 0# 10#
  75# -> wMaxWord32X8 0# 11#
  76# -> wMaxWord32X8 0# 12#
  77# -> wMaxWord32X8 0# 13#
  78# -> wMaxWord32X8 0# 14#
  79# -> wMaxWord32X8 0# 15#
  80# -> wMaxWord32X8 1# 0#
  81# -> wMaxWord32X8 1# 1#
  82# -> wMaxWord32X8 1# 2#
  83# -> wMaxWord32X8 1# 3#
  84# -> wMaxWord32X8 1# 4#
  85# -> wMaxWord32X8 1# 5#
  86# -> wMaxWord32X8 1# 6#
  87# -> wMaxWord32X8 1# 7#
  88# -> wMaxWord32X8 1# 8#
  89# -> wMaxWord32X8 1# 9#
  90# -> wMaxWord32X8 1# 10#
  91# -> wMaxWord32X8 1# 11#
  92# -> wMaxWord32X8 1# 12#
  93# -> wMaxWord32X8 1# 13#
  94# -> wMaxWord32X8 1# 14#
  95# -> wMaxWord32X8 1# 15#
  96# -> wMaxWord32X8 2# 0#
  97# -> wMaxWord32X8 2# 1#
  98# -> wMaxWord32X8 2# 2#
  99# -> wMaxWord32X8 2# 3#
  100# -> wMaxWord32X8 2# 4#
  101# -> wMaxWord32X8 2# 5#
  102# -> wMaxWord32X8 2# 6#
  103# -> wMaxWord32X8 2# 7#
  104# -> wMaxWord32X8 2# 8#
  105# -> wMaxWord32X8 2# 9#
  106# -> wMaxWord32X8 2# 10#
  107# -> wMaxWord32X8 2# 11#
  108# -> wMaxWord32X8 2# 12#
  109# -> wMaxWord32X8 2# 13#
  110# -> wMaxWord32X8 2# 14#
  111# -> wMaxWord32X8 2# 15#
  112# -> wMaxWord32X8 3# 0#
  113# -> wMaxWord32X8 3# 1#
  114# -> wMaxWord32X8 3# 2#
  115# -> wMaxWord32X8 3# 3#
  116# -> wMaxWord32X8 3# 4#
  117# -> wMaxWord32X8 3# 5#
  118# -> wMaxWord32X8 3# 6#
  119# -> wMaxWord32X8 3# 7#
  120# -> wMaxWord32X8 3# 8#
  121# -> wMaxWord32X8 3# 9#
  122# -> wMaxWord32X8 3# 10#
  123# -> wMaxWord32X8 3# 11#
  124# -> wMaxWord32X8 3# 12#
  125# -> wMaxWord32X8 3# 13#
  126# -> wMaxWord32X8 3# 14#
  127# -> wMaxWord32X8 3# 15#
  _ -> -1#
