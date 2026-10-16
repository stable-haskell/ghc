-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 09/30: shape Int64X2 (shape index 9,
-- 2 lanes, 4 cases). Covers full-corpus global rows 3136-3167
-- (32 vector rows: local 0-31 select min then max exactly as the
-- committed full entry arms for global 3136-3151 and
-- 3152-3167; local 32 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 9, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl09 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 32

-- wMinInt64X2: local cases 0-15 (global 3136-3151)
-- wMaxInt64X2: local cases 16-31 (global 3152-3167)

bSelAInt64X2 :: Int# -> Int# -> Word#
bSelAInt64X2 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X2 :: Int# -> Int# -> Word#
bSelBInt64X2 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt64X2 #-}
wMinInt64X2 :: Int# -> Int# -> Int#
wMinInt64X2 c s =
  case unpackInt64X2# (minInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bSelAInt64X2 c 0#)), intToInt64# (word2Int# (bSelAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bSelBInt64X2 c 0#)), intToInt64# (word2Int# (bSelBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt64X2 #-}
wMaxInt64X2 :: Int# -> Int# -> Int#
wMaxInt64X2 c s =
  case unpackInt64X2# (maxInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bSelAInt64X2 c 0#)), intToInt64# (word2Int# (bSelAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bSelBInt64X2 c 0#)), intToInt64# (word2Int# (bSelBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt64X2 0# 0#
  1# -> wMinInt64X2 0# 1#
  2# -> wMinInt64X2 0# 2#
  3# -> wMinInt64X2 0# 3#
  4# -> wMinInt64X2 1# 0#
  5# -> wMinInt64X2 1# 1#
  6# -> wMinInt64X2 1# 2#
  7# -> wMinInt64X2 1# 3#
  8# -> wMinInt64X2 2# 0#
  9# -> wMinInt64X2 2# 1#
  10# -> wMinInt64X2 2# 2#
  11# -> wMinInt64X2 2# 3#
  12# -> wMinInt64X2 3# 0#
  13# -> wMinInt64X2 3# 1#
  14# -> wMinInt64X2 3# 2#
  15# -> wMinInt64X2 3# 3#
  16# -> wMaxInt64X2 0# 0#
  17# -> wMaxInt64X2 0# 1#
  18# -> wMaxInt64X2 0# 2#
  19# -> wMaxInt64X2 0# 3#
  20# -> wMaxInt64X2 1# 0#
  21# -> wMaxInt64X2 1# 1#
  22# -> wMaxInt64X2 1# 2#
  23# -> wMaxInt64X2 1# 3#
  24# -> wMaxInt64X2 2# 0#
  25# -> wMaxInt64X2 2# 1#
  26# -> wMaxInt64X2 2# 2#
  27# -> wMaxInt64X2 2# 3#
  28# -> wMaxInt64X2 3# 0#
  29# -> wMaxInt64X2 3# 1#
  30# -> wMaxInt64X2 3# 2#
  31# -> wMaxInt64X2 3# 3#
  _ -> -1#
