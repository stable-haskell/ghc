-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 21/30: shape Word64X2 (shape index 21,
-- 2 lanes, 4 cases). Covers full-corpus global rows 6496-6527
-- (32 vector rows: local 0-31 select min then max exactly as the
-- committed full entry arms for global 6496-6511 and
-- 6512-6527; local 32 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 21, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl21 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 32

-- wMinWord64X2: local cases 0-15 (global 6496-6511)
-- wMaxWord64X2: local cases 16-31 (global 6512-6527)

bSelAWord64X2 :: Int# -> Int# -> Word#
bSelAWord64X2 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X2 :: Int# -> Int# -> Word#
bSelBWord64X2 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord64X2 #-}
wMinWord64X2 :: Int# -> Int# -> Int#
wMinWord64X2 c s =
  case unpackWord64X2# (minWord64X2# (packWord64X2# (# wordToWord64# (bSelAWord64X2 c 0#), wordToWord64# (bSelAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bSelBWord64X2 c 0#), wordToWord64# (bSelBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord64X2 #-}
wMaxWord64X2 :: Int# -> Int# -> Int#
wMaxWord64X2 c s =
  case unpackWord64X2# (maxWord64X2# (packWord64X2# (# wordToWord64# (bSelAWord64X2 c 0#), wordToWord64# (bSelAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bSelBWord64X2 c 0#), wordToWord64# (bSelBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord64X2 0# 0#
  1# -> wMinWord64X2 0# 1#
  2# -> wMinWord64X2 0# 2#
  3# -> wMinWord64X2 0# 3#
  4# -> wMinWord64X2 1# 0#
  5# -> wMinWord64X2 1# 1#
  6# -> wMinWord64X2 1# 2#
  7# -> wMinWord64X2 1# 3#
  8# -> wMinWord64X2 2# 0#
  9# -> wMinWord64X2 2# 1#
  10# -> wMinWord64X2 2# 2#
  11# -> wMinWord64X2 2# 3#
  12# -> wMinWord64X2 3# 0#
  13# -> wMinWord64X2 3# 1#
  14# -> wMinWord64X2 3# 2#
  15# -> wMinWord64X2 3# 3#
  16# -> wMaxWord64X2 0# 0#
  17# -> wMaxWord64X2 0# 1#
  18# -> wMaxWord64X2 0# 2#
  19# -> wMaxWord64X2 0# 3#
  20# -> wMaxWord64X2 1# 0#
  21# -> wMaxWord64X2 1# 1#
  22# -> wMaxWord64X2 1# 2#
  23# -> wMaxWord64X2 1# 3#
  24# -> wMaxWord64X2 2# 0#
  25# -> wMaxWord64X2 2# 1#
  26# -> wMaxWord64X2 2# 2#
  27# -> wMaxWord64X2 2# 3#
  28# -> wMaxWord64X2 3# 0#
  29# -> wMaxWord64X2 3# 1#
  30# -> wMaxWord64X2 3# 2#
  31# -> wMaxWord64X2 3# 3#
  _ -> -1#
