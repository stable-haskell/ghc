-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 10/30: shape Int64X4 (shape index 10,
-- 4 lanes, 4 cases). Covers full-corpus global rows 3168-3231
-- (64 vector rows: local 0-63 select min then max exactly as the
-- committed full entry arms for global 3168-3199 and
-- 3200-3231; local 64 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 10, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl10 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 64

-- wMinInt64X4: local cases 0-31 (global 3168-3199)
-- wMaxInt64X4: local cases 32-63 (global 3200-3231)

bSelAInt64X4 :: Int# -> Int# -> Word#
bSelAInt64X4 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X4 :: Int# -> Int# -> Word#
bSelBInt64X4 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt64X4 #-}
wMinInt64X4 :: Int# -> Int# -> Int#
wMinInt64X4 c s =
  case unpackInt64X4# (minInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bSelAInt64X4 c 0#)), intToInt64# (word2Int# (bSelAInt64X4 c 1#)), intToInt64# (word2Int# (bSelAInt64X4 c 2#)), intToInt64# (word2Int# (bSelAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bSelBInt64X4 c 0#)), intToInt64# (word2Int# (bSelBInt64X4 c 1#)), intToInt64# (word2Int# (bSelBInt64X4 c 2#)), intToInt64# (word2Int# (bSelBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt64X4 #-}
wMaxInt64X4 :: Int# -> Int# -> Int#
wMaxInt64X4 c s =
  case unpackInt64X4# (maxInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bSelAInt64X4 c 0#)), intToInt64# (word2Int# (bSelAInt64X4 c 1#)), intToInt64# (word2Int# (bSelAInt64X4 c 2#)), intToInt64# (word2Int# (bSelAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bSelBInt64X4 c 0#)), intToInt64# (word2Int# (bSelBInt64X4 c 1#)), intToInt64# (word2Int# (bSelBInt64X4 c 2#)), intToInt64# (word2Int# (bSelBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt64X4 0# 0#
  1# -> wMinInt64X4 0# 1#
  2# -> wMinInt64X4 0# 2#
  3# -> wMinInt64X4 0# 3#
  4# -> wMinInt64X4 0# 4#
  5# -> wMinInt64X4 0# 5#
  6# -> wMinInt64X4 0# 6#
  7# -> wMinInt64X4 0# 7#
  8# -> wMinInt64X4 1# 0#
  9# -> wMinInt64X4 1# 1#
  10# -> wMinInt64X4 1# 2#
  11# -> wMinInt64X4 1# 3#
  12# -> wMinInt64X4 1# 4#
  13# -> wMinInt64X4 1# 5#
  14# -> wMinInt64X4 1# 6#
  15# -> wMinInt64X4 1# 7#
  16# -> wMinInt64X4 2# 0#
  17# -> wMinInt64X4 2# 1#
  18# -> wMinInt64X4 2# 2#
  19# -> wMinInt64X4 2# 3#
  20# -> wMinInt64X4 2# 4#
  21# -> wMinInt64X4 2# 5#
  22# -> wMinInt64X4 2# 6#
  23# -> wMinInt64X4 2# 7#
  24# -> wMinInt64X4 3# 0#
  25# -> wMinInt64X4 3# 1#
  26# -> wMinInt64X4 3# 2#
  27# -> wMinInt64X4 3# 3#
  28# -> wMinInt64X4 3# 4#
  29# -> wMinInt64X4 3# 5#
  30# -> wMinInt64X4 3# 6#
  31# -> wMinInt64X4 3# 7#
  32# -> wMaxInt64X4 0# 0#
  33# -> wMaxInt64X4 0# 1#
  34# -> wMaxInt64X4 0# 2#
  35# -> wMaxInt64X4 0# 3#
  36# -> wMaxInt64X4 0# 4#
  37# -> wMaxInt64X4 0# 5#
  38# -> wMaxInt64X4 0# 6#
  39# -> wMaxInt64X4 0# 7#
  40# -> wMaxInt64X4 1# 0#
  41# -> wMaxInt64X4 1# 1#
  42# -> wMaxInt64X4 1# 2#
  43# -> wMaxInt64X4 1# 3#
  44# -> wMaxInt64X4 1# 4#
  45# -> wMaxInt64X4 1# 5#
  46# -> wMaxInt64X4 1# 6#
  47# -> wMaxInt64X4 1# 7#
  48# -> wMaxInt64X4 2# 0#
  49# -> wMaxInt64X4 2# 1#
  50# -> wMaxInt64X4 2# 2#
  51# -> wMaxInt64X4 2# 3#
  52# -> wMaxInt64X4 2# 4#
  53# -> wMaxInt64X4 2# 5#
  54# -> wMaxInt64X4 2# 6#
  55# -> wMaxInt64X4 2# 7#
  56# -> wMaxInt64X4 3# 0#
  57# -> wMaxInt64X4 3# 1#
  58# -> wMaxInt64X4 3# 2#
  59# -> wMaxInt64X4 3# 3#
  60# -> wMaxInt64X4 3# 4#
  61# -> wMaxInt64X4 3# 5#
  62# -> wMaxInt64X4 3# 6#
  63# -> wMaxInt64X4 3# 7#
  _ -> -1#
