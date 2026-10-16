-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 27/30: shape DoubleX2 (shape index 27,
-- 2 lanes, 8 cases). Covers full-corpus global rows 7616-7679
-- (64 vector rows: local 0-63 select min then max exactly as the
-- committed full entry arms for global 7616-7647 and
-- 7648-7679; local 64 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 27, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl27 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 64

-- wMinDoubleX2: local cases 0-31 (global 7616-7647)
-- wMaxDoubleX2: local cases 32-63 (global 7648-7679)

bSelADoubleX2 :: Int# -> Int# -> Word#
bSelADoubleX2 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX2 :: Int# -> Int# -> Word#
bSelBDoubleX2 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

{-# NOINLINE wMinDoubleX2 #-}
wMinDoubleX2 :: Int# -> Int# -> Int#
wMinDoubleX2 c s =
  case unpackDoubleX2# (minDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        _ -> -1#

{-# NOINLINE wMaxDoubleX2 #-}
wMaxDoubleX2 :: Int# -> Int# -> Int#
wMaxDoubleX2 c s =
  case unpackDoubleX2# (maxDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinDoubleX2 0# 0#
  1# -> wMinDoubleX2 0# 1#
  2# -> wMinDoubleX2 0# 2#
  3# -> wMinDoubleX2 0# 3#
  4# -> wMinDoubleX2 1# 0#
  5# -> wMinDoubleX2 1# 1#
  6# -> wMinDoubleX2 1# 2#
  7# -> wMinDoubleX2 1# 3#
  8# -> wMinDoubleX2 2# 0#
  9# -> wMinDoubleX2 2# 1#
  10# -> wMinDoubleX2 2# 2#
  11# -> wMinDoubleX2 2# 3#
  12# -> wMinDoubleX2 3# 0#
  13# -> wMinDoubleX2 3# 1#
  14# -> wMinDoubleX2 3# 2#
  15# -> wMinDoubleX2 3# 3#
  16# -> wMinDoubleX2 4# 0#
  17# -> wMinDoubleX2 4# 1#
  18# -> wMinDoubleX2 4# 2#
  19# -> wMinDoubleX2 4# 3#
  20# -> wMinDoubleX2 5# 0#
  21# -> wMinDoubleX2 5# 1#
  22# -> wMinDoubleX2 5# 2#
  23# -> wMinDoubleX2 5# 3#
  24# -> wMinDoubleX2 6# 0#
  25# -> wMinDoubleX2 6# 1#
  26# -> wMinDoubleX2 6# 2#
  27# -> wMinDoubleX2 6# 3#
  28# -> wMinDoubleX2 7# 0#
  29# -> wMinDoubleX2 7# 1#
  30# -> wMinDoubleX2 7# 2#
  31# -> wMinDoubleX2 7# 3#
  32# -> wMaxDoubleX2 0# 0#
  33# -> wMaxDoubleX2 0# 1#
  34# -> wMaxDoubleX2 0# 2#
  35# -> wMaxDoubleX2 0# 3#
  36# -> wMaxDoubleX2 1# 0#
  37# -> wMaxDoubleX2 1# 1#
  38# -> wMaxDoubleX2 1# 2#
  39# -> wMaxDoubleX2 1# 3#
  40# -> wMaxDoubleX2 2# 0#
  41# -> wMaxDoubleX2 2# 1#
  42# -> wMaxDoubleX2 2# 2#
  43# -> wMaxDoubleX2 2# 3#
  44# -> wMaxDoubleX2 3# 0#
  45# -> wMaxDoubleX2 3# 1#
  46# -> wMaxDoubleX2 3# 2#
  47# -> wMaxDoubleX2 3# 3#
  48# -> wMaxDoubleX2 4# 0#
  49# -> wMaxDoubleX2 4# 1#
  50# -> wMaxDoubleX2 4# 2#
  51# -> wMaxDoubleX2 4# 3#
  52# -> wMaxDoubleX2 5# 0#
  53# -> wMaxDoubleX2 5# 1#
  54# -> wMaxDoubleX2 5# 2#
  55# -> wMaxDoubleX2 5# 3#
  56# -> wMaxDoubleX2 6# 0#
  57# -> wMaxDoubleX2 6# 1#
  58# -> wMaxDoubleX2 6# 2#
  59# -> wMaxDoubleX2 6# 3#
  60# -> wMaxDoubleX2 7# 0#
  61# -> wMaxDoubleX2 7# 1#
  62# -> wMaxDoubleX2 7# 2#
  63# -> wMaxDoubleX2 7# 3#
  _ -> -1#
