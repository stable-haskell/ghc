-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 11/30: shape Int64X8 (shape index 11,
-- 8 lanes, 4 cases). Covers full-corpus global rows 3232-3359
-- (128 vector rows: local 0-127 select min then max exactly as the
-- committed full entry arms for global 3232-3295 and
-- 3296-3359; local 128 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 11, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl11 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 128

-- wMinInt64X8: local cases 0-63 (global 3232-3295)
-- wMaxInt64X8: local cases 64-127 (global 3296-3359)

bSelAInt64X8 :: Int# -> Int# -> Word#
bSelAInt64X8 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X8 :: Int# -> Int# -> Word#
bSelBInt64X8 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt64X8 #-}
wMinInt64X8 :: Int# -> Int# -> Int#
wMinInt64X8 c s =
  case unpackInt64X8# (minInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bSelAInt64X8 c 0#)), intToInt64# (word2Int# (bSelAInt64X8 c 1#)), intToInt64# (word2Int# (bSelAInt64X8 c 2#)), intToInt64# (word2Int# (bSelAInt64X8 c 3#)), intToInt64# (word2Int# (bSelAInt64X8 c 4#)), intToInt64# (word2Int# (bSelAInt64X8 c 5#)), intToInt64# (word2Int# (bSelAInt64X8 c 6#)), intToInt64# (word2Int# (bSelAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bSelBInt64X8 c 0#)), intToInt64# (word2Int# (bSelBInt64X8 c 1#)), intToInt64# (word2Int# (bSelBInt64X8 c 2#)), intToInt64# (word2Int# (bSelBInt64X8 c 3#)), intToInt64# (word2Int# (bSelBInt64X8 c 4#)), intToInt64# (word2Int# (bSelBInt64X8 c 5#)), intToInt64# (word2Int# (bSelBInt64X8 c 6#)), intToInt64# (word2Int# (bSelBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int64ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int64ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int64ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int64ToInt# a7))
        15# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt64X8 #-}
wMaxInt64X8 :: Int# -> Int# -> Int#
wMaxInt64X8 c s =
  case unpackInt64X8# (maxInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bSelAInt64X8 c 0#)), intToInt64# (word2Int# (bSelAInt64X8 c 1#)), intToInt64# (word2Int# (bSelAInt64X8 c 2#)), intToInt64# (word2Int# (bSelAInt64X8 c 3#)), intToInt64# (word2Int# (bSelAInt64X8 c 4#)), intToInt64# (word2Int# (bSelAInt64X8 c 5#)), intToInt64# (word2Int# (bSelAInt64X8 c 6#)), intToInt64# (word2Int# (bSelAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bSelBInt64X8 c 0#)), intToInt64# (word2Int# (bSelBInt64X8 c 1#)), intToInt64# (word2Int# (bSelBInt64X8 c 2#)), intToInt64# (word2Int# (bSelBInt64X8 c 3#)), intToInt64# (word2Int# (bSelBInt64X8 c 4#)), intToInt64# (word2Int# (bSelBInt64X8 c 5#)), intToInt64# (word2Int# (bSelBInt64X8 c 6#)), intToInt64# (word2Int# (bSelBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int64ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int64ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int64ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int64ToInt# a7))
        15# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt64X8 0# 0#
  1# -> wMinInt64X8 0# 1#
  2# -> wMinInt64X8 0# 2#
  3# -> wMinInt64X8 0# 3#
  4# -> wMinInt64X8 0# 4#
  5# -> wMinInt64X8 0# 5#
  6# -> wMinInt64X8 0# 6#
  7# -> wMinInt64X8 0# 7#
  8# -> wMinInt64X8 0# 8#
  9# -> wMinInt64X8 0# 9#
  10# -> wMinInt64X8 0# 10#
  11# -> wMinInt64X8 0# 11#
  12# -> wMinInt64X8 0# 12#
  13# -> wMinInt64X8 0# 13#
  14# -> wMinInt64X8 0# 14#
  15# -> wMinInt64X8 0# 15#
  16# -> wMinInt64X8 1# 0#
  17# -> wMinInt64X8 1# 1#
  18# -> wMinInt64X8 1# 2#
  19# -> wMinInt64X8 1# 3#
  20# -> wMinInt64X8 1# 4#
  21# -> wMinInt64X8 1# 5#
  22# -> wMinInt64X8 1# 6#
  23# -> wMinInt64X8 1# 7#
  24# -> wMinInt64X8 1# 8#
  25# -> wMinInt64X8 1# 9#
  26# -> wMinInt64X8 1# 10#
  27# -> wMinInt64X8 1# 11#
  28# -> wMinInt64X8 1# 12#
  29# -> wMinInt64X8 1# 13#
  30# -> wMinInt64X8 1# 14#
  31# -> wMinInt64X8 1# 15#
  32# -> wMinInt64X8 2# 0#
  33# -> wMinInt64X8 2# 1#
  34# -> wMinInt64X8 2# 2#
  35# -> wMinInt64X8 2# 3#
  36# -> wMinInt64X8 2# 4#
  37# -> wMinInt64X8 2# 5#
  38# -> wMinInt64X8 2# 6#
  39# -> wMinInt64X8 2# 7#
  40# -> wMinInt64X8 2# 8#
  41# -> wMinInt64X8 2# 9#
  42# -> wMinInt64X8 2# 10#
  43# -> wMinInt64X8 2# 11#
  44# -> wMinInt64X8 2# 12#
  45# -> wMinInt64X8 2# 13#
  46# -> wMinInt64X8 2# 14#
  47# -> wMinInt64X8 2# 15#
  48# -> wMinInt64X8 3# 0#
  49# -> wMinInt64X8 3# 1#
  50# -> wMinInt64X8 3# 2#
  51# -> wMinInt64X8 3# 3#
  52# -> wMinInt64X8 3# 4#
  53# -> wMinInt64X8 3# 5#
  54# -> wMinInt64X8 3# 6#
  55# -> wMinInt64X8 3# 7#
  56# -> wMinInt64X8 3# 8#
  57# -> wMinInt64X8 3# 9#
  58# -> wMinInt64X8 3# 10#
  59# -> wMinInt64X8 3# 11#
  60# -> wMinInt64X8 3# 12#
  61# -> wMinInt64X8 3# 13#
  62# -> wMinInt64X8 3# 14#
  63# -> wMinInt64X8 3# 15#
  64# -> wMaxInt64X8 0# 0#
  65# -> wMaxInt64X8 0# 1#
  66# -> wMaxInt64X8 0# 2#
  67# -> wMaxInt64X8 0# 3#
  68# -> wMaxInt64X8 0# 4#
  69# -> wMaxInt64X8 0# 5#
  70# -> wMaxInt64X8 0# 6#
  71# -> wMaxInt64X8 0# 7#
  72# -> wMaxInt64X8 0# 8#
  73# -> wMaxInt64X8 0# 9#
  74# -> wMaxInt64X8 0# 10#
  75# -> wMaxInt64X8 0# 11#
  76# -> wMaxInt64X8 0# 12#
  77# -> wMaxInt64X8 0# 13#
  78# -> wMaxInt64X8 0# 14#
  79# -> wMaxInt64X8 0# 15#
  80# -> wMaxInt64X8 1# 0#
  81# -> wMaxInt64X8 1# 1#
  82# -> wMaxInt64X8 1# 2#
  83# -> wMaxInt64X8 1# 3#
  84# -> wMaxInt64X8 1# 4#
  85# -> wMaxInt64X8 1# 5#
  86# -> wMaxInt64X8 1# 6#
  87# -> wMaxInt64X8 1# 7#
  88# -> wMaxInt64X8 1# 8#
  89# -> wMaxInt64X8 1# 9#
  90# -> wMaxInt64X8 1# 10#
  91# -> wMaxInt64X8 1# 11#
  92# -> wMaxInt64X8 1# 12#
  93# -> wMaxInt64X8 1# 13#
  94# -> wMaxInt64X8 1# 14#
  95# -> wMaxInt64X8 1# 15#
  96# -> wMaxInt64X8 2# 0#
  97# -> wMaxInt64X8 2# 1#
  98# -> wMaxInt64X8 2# 2#
  99# -> wMaxInt64X8 2# 3#
  100# -> wMaxInt64X8 2# 4#
  101# -> wMaxInt64X8 2# 5#
  102# -> wMaxInt64X8 2# 6#
  103# -> wMaxInt64X8 2# 7#
  104# -> wMaxInt64X8 2# 8#
  105# -> wMaxInt64X8 2# 9#
  106# -> wMaxInt64X8 2# 10#
  107# -> wMaxInt64X8 2# 11#
  108# -> wMaxInt64X8 2# 12#
  109# -> wMaxInt64X8 2# 13#
  110# -> wMaxInt64X8 2# 14#
  111# -> wMaxInt64X8 2# 15#
  112# -> wMaxInt64X8 3# 0#
  113# -> wMaxInt64X8 3# 1#
  114# -> wMaxInt64X8 3# 2#
  115# -> wMaxInt64X8 3# 3#
  116# -> wMaxInt64X8 3# 4#
  117# -> wMaxInt64X8 3# 5#
  118# -> wMaxInt64X8 3# 6#
  119# -> wMaxInt64X8 3# 7#
  120# -> wMaxInt64X8 3# 8#
  121# -> wMaxInt64X8 3# 9#
  122# -> wMaxInt64X8 3# 10#
  123# -> wMaxInt64X8 3# 11#
  124# -> wMaxInt64X8 3# 12#
  125# -> wMaxInt64X8 3# 13#
  126# -> wMaxInt64X8 3# 14#
  127# -> wMaxInt64X8 3# 15#
  _ -> -1#
