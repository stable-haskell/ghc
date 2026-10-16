-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 22/30: shape Word64X4 (shape index 22,
-- 4 lanes, 4 cases). Covers full-corpus global rows 6528-6591
-- (64 vector rows: local 0-63 select min then max exactly as the
-- committed full entry arms for global 6528-6559 and
-- 6560-6591; local 64 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 22, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl22 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 64

-- wMinWord64X4: local cases 0-31 (global 6528-6559)
-- wMaxWord64X4: local cases 32-63 (global 6560-6591)

bSelAWord64X4 :: Int# -> Int# -> Word#
bSelAWord64X4 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X4 :: Int# -> Int# -> Word#
bSelBWord64X4 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord64X4 #-}
wMinWord64X4 :: Int# -> Int# -> Int#
wMinWord64X4 c s =
  case unpackWord64X4# (minWord64X4# (packWord64X4# (# wordToWord64# (bSelAWord64X4 c 0#), wordToWord64# (bSelAWord64X4 c 1#), wordToWord64# (bSelAWord64X4 c 2#), wordToWord64# (bSelAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bSelBWord64X4 c 0#), wordToWord64# (bSelBWord64X4 c 1#), wordToWord64# (bSelBWord64X4 c 2#), wordToWord64# (bSelBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord64X4 #-}
wMaxWord64X4 :: Int# -> Int# -> Int#
wMaxWord64X4 c s =
  case unpackWord64X4# (maxWord64X4# (packWord64X4# (# wordToWord64# (bSelAWord64X4 c 0#), wordToWord64# (bSelAWord64X4 c 1#), wordToWord64# (bSelAWord64X4 c 2#), wordToWord64# (bSelAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bSelBWord64X4 c 0#), wordToWord64# (bSelBWord64X4 c 1#), wordToWord64# (bSelBWord64X4 c 2#), wordToWord64# (bSelBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord64X4 0# 0#
  1# -> wMinWord64X4 0# 1#
  2# -> wMinWord64X4 0# 2#
  3# -> wMinWord64X4 0# 3#
  4# -> wMinWord64X4 0# 4#
  5# -> wMinWord64X4 0# 5#
  6# -> wMinWord64X4 0# 6#
  7# -> wMinWord64X4 0# 7#
  8# -> wMinWord64X4 1# 0#
  9# -> wMinWord64X4 1# 1#
  10# -> wMinWord64X4 1# 2#
  11# -> wMinWord64X4 1# 3#
  12# -> wMinWord64X4 1# 4#
  13# -> wMinWord64X4 1# 5#
  14# -> wMinWord64X4 1# 6#
  15# -> wMinWord64X4 1# 7#
  16# -> wMinWord64X4 2# 0#
  17# -> wMinWord64X4 2# 1#
  18# -> wMinWord64X4 2# 2#
  19# -> wMinWord64X4 2# 3#
  20# -> wMinWord64X4 2# 4#
  21# -> wMinWord64X4 2# 5#
  22# -> wMinWord64X4 2# 6#
  23# -> wMinWord64X4 2# 7#
  24# -> wMinWord64X4 3# 0#
  25# -> wMinWord64X4 3# 1#
  26# -> wMinWord64X4 3# 2#
  27# -> wMinWord64X4 3# 3#
  28# -> wMinWord64X4 3# 4#
  29# -> wMinWord64X4 3# 5#
  30# -> wMinWord64X4 3# 6#
  31# -> wMinWord64X4 3# 7#
  32# -> wMaxWord64X4 0# 0#
  33# -> wMaxWord64X4 0# 1#
  34# -> wMaxWord64X4 0# 2#
  35# -> wMaxWord64X4 0# 3#
  36# -> wMaxWord64X4 0# 4#
  37# -> wMaxWord64X4 0# 5#
  38# -> wMaxWord64X4 0# 6#
  39# -> wMaxWord64X4 0# 7#
  40# -> wMaxWord64X4 1# 0#
  41# -> wMaxWord64X4 1# 1#
  42# -> wMaxWord64X4 1# 2#
  43# -> wMaxWord64X4 1# 3#
  44# -> wMaxWord64X4 1# 4#
  45# -> wMaxWord64X4 1# 5#
  46# -> wMaxWord64X4 1# 6#
  47# -> wMaxWord64X4 1# 7#
  48# -> wMaxWord64X4 2# 0#
  49# -> wMaxWord64X4 2# 1#
  50# -> wMaxWord64X4 2# 2#
  51# -> wMaxWord64X4 2# 3#
  52# -> wMaxWord64X4 2# 4#
  53# -> wMaxWord64X4 2# 5#
  54# -> wMaxWord64X4 2# 6#
  55# -> wMaxWord64X4 2# 7#
  56# -> wMaxWord64X4 3# 0#
  57# -> wMaxWord64X4 3# 1#
  58# -> wMaxWord64X4 3# 2#
  59# -> wMaxWord64X4 3# 3#
  60# -> wMaxWord64X4 3# 4#
  61# -> wMaxWord64X4 3# 5#
  62# -> wMaxWord64X4 3# 6#
  63# -> wMaxWord64X4 3# 7#
  _ -> -1#
