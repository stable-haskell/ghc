-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 06/30: shape Int32X4 (shape index 6,
-- 4 lanes, 4 cases). Covers full-corpus global rows 2688-2751
-- (64 vector rows: local 0-63 select min then max exactly as the
-- committed full entry arms for global 2688-2719 and
-- 2720-2751; local 64 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 6, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl06 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 64

-- wMinInt32X4: local cases 0-31 (global 2688-2719)
-- wMaxInt32X4: local cases 32-63 (global 2720-2751)

bSelAInt32X4 :: Int# -> Int# -> Word#
bSelAInt32X4 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt32X4 :: Int# -> Int# -> Word#
bSelBInt32X4 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt32X4 #-}
wMinInt32X4 :: Int# -> Int# -> Int#
wMinInt32X4 c s =
  case unpackInt32X4# (minInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bSelAInt32X4 c 0#)), intToInt32# (word2Int# (bSelAInt32X4 c 1#)), intToInt32# (word2Int# (bSelAInt32X4 c 2#)), intToInt32# (word2Int# (bSelAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bSelBInt32X4 c 0#)), intToInt32# (word2Int# (bSelBInt32X4 c 1#)), intToInt32# (word2Int# (bSelBInt32X4 c 2#)), intToInt32# (word2Int# (bSelBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt32X4 #-}
wMaxInt32X4 :: Int# -> Int# -> Int#
wMaxInt32X4 c s =
  case unpackInt32X4# (maxInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bSelAInt32X4 c 0#)), intToInt32# (word2Int# (bSelAInt32X4 c 1#)), intToInt32# (word2Int# (bSelAInt32X4 c 2#)), intToInt32# (word2Int# (bSelAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bSelBInt32X4 c 0#)), intToInt32# (word2Int# (bSelBInt32X4 c 1#)), intToInt32# (word2Int# (bSelBInt32X4 c 2#)), intToInt32# (word2Int# (bSelBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt32X4 0# 0#
  1# -> wMinInt32X4 0# 1#
  2# -> wMinInt32X4 0# 2#
  3# -> wMinInt32X4 0# 3#
  4# -> wMinInt32X4 0# 4#
  5# -> wMinInt32X4 0# 5#
  6# -> wMinInt32X4 0# 6#
  7# -> wMinInt32X4 0# 7#
  8# -> wMinInt32X4 1# 0#
  9# -> wMinInt32X4 1# 1#
  10# -> wMinInt32X4 1# 2#
  11# -> wMinInt32X4 1# 3#
  12# -> wMinInt32X4 1# 4#
  13# -> wMinInt32X4 1# 5#
  14# -> wMinInt32X4 1# 6#
  15# -> wMinInt32X4 1# 7#
  16# -> wMinInt32X4 2# 0#
  17# -> wMinInt32X4 2# 1#
  18# -> wMinInt32X4 2# 2#
  19# -> wMinInt32X4 2# 3#
  20# -> wMinInt32X4 2# 4#
  21# -> wMinInt32X4 2# 5#
  22# -> wMinInt32X4 2# 6#
  23# -> wMinInt32X4 2# 7#
  24# -> wMinInt32X4 3# 0#
  25# -> wMinInt32X4 3# 1#
  26# -> wMinInt32X4 3# 2#
  27# -> wMinInt32X4 3# 3#
  28# -> wMinInt32X4 3# 4#
  29# -> wMinInt32X4 3# 5#
  30# -> wMinInt32X4 3# 6#
  31# -> wMinInt32X4 3# 7#
  32# -> wMaxInt32X4 0# 0#
  33# -> wMaxInt32X4 0# 1#
  34# -> wMaxInt32X4 0# 2#
  35# -> wMaxInt32X4 0# 3#
  36# -> wMaxInt32X4 0# 4#
  37# -> wMaxInt32X4 0# 5#
  38# -> wMaxInt32X4 0# 6#
  39# -> wMaxInt32X4 0# 7#
  40# -> wMaxInt32X4 1# 0#
  41# -> wMaxInt32X4 1# 1#
  42# -> wMaxInt32X4 1# 2#
  43# -> wMaxInt32X4 1# 3#
  44# -> wMaxInt32X4 1# 4#
  45# -> wMaxInt32X4 1# 5#
  46# -> wMaxInt32X4 1# 6#
  47# -> wMaxInt32X4 1# 7#
  48# -> wMaxInt32X4 2# 0#
  49# -> wMaxInt32X4 2# 1#
  50# -> wMaxInt32X4 2# 2#
  51# -> wMaxInt32X4 2# 3#
  52# -> wMaxInt32X4 2# 4#
  53# -> wMaxInt32X4 2# 5#
  54# -> wMaxInt32X4 2# 6#
  55# -> wMaxInt32X4 2# 7#
  56# -> wMaxInt32X4 3# 0#
  57# -> wMaxInt32X4 3# 1#
  58# -> wMaxInt32X4 3# 2#
  59# -> wMaxInt32X4 3# 3#
  60# -> wMaxInt32X4 3# 4#
  61# -> wMaxInt32X4 3# 5#
  62# -> wMaxInt32X4 3# 6#
  63# -> wMaxInt32X4 3# 7#
  _ -> -1#
