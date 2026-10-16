-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 28/30: shape DoubleX4 (shape index 28,
-- 4 lanes, 8 cases). Covers full-corpus global rows 7680-7807
-- (128 vector rows: local 0-127 select min then max exactly as the
-- committed full entry arms for global 7680-7743 and
-- 7744-7807; local 128 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 28, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl28 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 128

-- wMinDoubleX4: local cases 0-63 (global 7680-7743)
-- wMaxDoubleX4: local cases 64-127 (global 7744-7807)

bSelADoubleX4 :: Int# -> Int# -> Word#
bSelADoubleX4 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX4 :: Int# -> Int# -> Word#
bSelBDoubleX4 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

{-# NOINLINE wMinDoubleX4 #-}
wMinDoubleX4 :: Int# -> Int# -> Int#
wMinDoubleX4 c s =
  case unpackDoubleX4# (minDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        _ -> -1#

{-# NOINLINE wMaxDoubleX4 #-}
wMaxDoubleX4 :: Int# -> Int# -> Int#
wMaxDoubleX4 c s =
  case unpackDoubleX4# (maxDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinDoubleX4 0# 0#
  1# -> wMinDoubleX4 0# 1#
  2# -> wMinDoubleX4 0# 2#
  3# -> wMinDoubleX4 0# 3#
  4# -> wMinDoubleX4 0# 4#
  5# -> wMinDoubleX4 0# 5#
  6# -> wMinDoubleX4 0# 6#
  7# -> wMinDoubleX4 0# 7#
  8# -> wMinDoubleX4 1# 0#
  9# -> wMinDoubleX4 1# 1#
  10# -> wMinDoubleX4 1# 2#
  11# -> wMinDoubleX4 1# 3#
  12# -> wMinDoubleX4 1# 4#
  13# -> wMinDoubleX4 1# 5#
  14# -> wMinDoubleX4 1# 6#
  15# -> wMinDoubleX4 1# 7#
  16# -> wMinDoubleX4 2# 0#
  17# -> wMinDoubleX4 2# 1#
  18# -> wMinDoubleX4 2# 2#
  19# -> wMinDoubleX4 2# 3#
  20# -> wMinDoubleX4 2# 4#
  21# -> wMinDoubleX4 2# 5#
  22# -> wMinDoubleX4 2# 6#
  23# -> wMinDoubleX4 2# 7#
  24# -> wMinDoubleX4 3# 0#
  25# -> wMinDoubleX4 3# 1#
  26# -> wMinDoubleX4 3# 2#
  27# -> wMinDoubleX4 3# 3#
  28# -> wMinDoubleX4 3# 4#
  29# -> wMinDoubleX4 3# 5#
  30# -> wMinDoubleX4 3# 6#
  31# -> wMinDoubleX4 3# 7#
  32# -> wMinDoubleX4 4# 0#
  33# -> wMinDoubleX4 4# 1#
  34# -> wMinDoubleX4 4# 2#
  35# -> wMinDoubleX4 4# 3#
  36# -> wMinDoubleX4 4# 4#
  37# -> wMinDoubleX4 4# 5#
  38# -> wMinDoubleX4 4# 6#
  39# -> wMinDoubleX4 4# 7#
  40# -> wMinDoubleX4 5# 0#
  41# -> wMinDoubleX4 5# 1#
  42# -> wMinDoubleX4 5# 2#
  43# -> wMinDoubleX4 5# 3#
  44# -> wMinDoubleX4 5# 4#
  45# -> wMinDoubleX4 5# 5#
  46# -> wMinDoubleX4 5# 6#
  47# -> wMinDoubleX4 5# 7#
  48# -> wMinDoubleX4 6# 0#
  49# -> wMinDoubleX4 6# 1#
  50# -> wMinDoubleX4 6# 2#
  51# -> wMinDoubleX4 6# 3#
  52# -> wMinDoubleX4 6# 4#
  53# -> wMinDoubleX4 6# 5#
  54# -> wMinDoubleX4 6# 6#
  55# -> wMinDoubleX4 6# 7#
  56# -> wMinDoubleX4 7# 0#
  57# -> wMinDoubleX4 7# 1#
  58# -> wMinDoubleX4 7# 2#
  59# -> wMinDoubleX4 7# 3#
  60# -> wMinDoubleX4 7# 4#
  61# -> wMinDoubleX4 7# 5#
  62# -> wMinDoubleX4 7# 6#
  63# -> wMinDoubleX4 7# 7#
  64# -> wMaxDoubleX4 0# 0#
  65# -> wMaxDoubleX4 0# 1#
  66# -> wMaxDoubleX4 0# 2#
  67# -> wMaxDoubleX4 0# 3#
  68# -> wMaxDoubleX4 0# 4#
  69# -> wMaxDoubleX4 0# 5#
  70# -> wMaxDoubleX4 0# 6#
  71# -> wMaxDoubleX4 0# 7#
  72# -> wMaxDoubleX4 1# 0#
  73# -> wMaxDoubleX4 1# 1#
  74# -> wMaxDoubleX4 1# 2#
  75# -> wMaxDoubleX4 1# 3#
  76# -> wMaxDoubleX4 1# 4#
  77# -> wMaxDoubleX4 1# 5#
  78# -> wMaxDoubleX4 1# 6#
  79# -> wMaxDoubleX4 1# 7#
  80# -> wMaxDoubleX4 2# 0#
  81# -> wMaxDoubleX4 2# 1#
  82# -> wMaxDoubleX4 2# 2#
  83# -> wMaxDoubleX4 2# 3#
  84# -> wMaxDoubleX4 2# 4#
  85# -> wMaxDoubleX4 2# 5#
  86# -> wMaxDoubleX4 2# 6#
  87# -> wMaxDoubleX4 2# 7#
  88# -> wMaxDoubleX4 3# 0#
  89# -> wMaxDoubleX4 3# 1#
  90# -> wMaxDoubleX4 3# 2#
  91# -> wMaxDoubleX4 3# 3#
  92# -> wMaxDoubleX4 3# 4#
  93# -> wMaxDoubleX4 3# 5#
  94# -> wMaxDoubleX4 3# 6#
  95# -> wMaxDoubleX4 3# 7#
  96# -> wMaxDoubleX4 4# 0#
  97# -> wMaxDoubleX4 4# 1#
  98# -> wMaxDoubleX4 4# 2#
  99# -> wMaxDoubleX4 4# 3#
  100# -> wMaxDoubleX4 4# 4#
  101# -> wMaxDoubleX4 4# 5#
  102# -> wMaxDoubleX4 4# 6#
  103# -> wMaxDoubleX4 4# 7#
  104# -> wMaxDoubleX4 5# 0#
  105# -> wMaxDoubleX4 5# 1#
  106# -> wMaxDoubleX4 5# 2#
  107# -> wMaxDoubleX4 5# 3#
  108# -> wMaxDoubleX4 5# 4#
  109# -> wMaxDoubleX4 5# 5#
  110# -> wMaxDoubleX4 5# 6#
  111# -> wMaxDoubleX4 5# 7#
  112# -> wMaxDoubleX4 6# 0#
  113# -> wMaxDoubleX4 6# 1#
  114# -> wMaxDoubleX4 6# 2#
  115# -> wMaxDoubleX4 6# 3#
  116# -> wMaxDoubleX4 6# 4#
  117# -> wMaxDoubleX4 6# 5#
  118# -> wMaxDoubleX4 6# 6#
  119# -> wMaxDoubleX4 6# 7#
  120# -> wMaxDoubleX4 7# 0#
  121# -> wMaxDoubleX4 7# 1#
  122# -> wMaxDoubleX4 7# 2#
  123# -> wMaxDoubleX4 7# 3#
  124# -> wMaxDoubleX4 7# 4#
  125# -> wMaxDoubleX4 7# 5#
  126# -> wMaxDoubleX4 7# 6#
  127# -> wMaxDoubleX4 7# 7#
  _ -> -1#
