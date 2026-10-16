-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 24/30: shape FloatX4 (shape index 24,
-- 4 lanes, 8 cases). Covers full-corpus global rows 6720-6847
-- (128 vector rows: local 0-127 select min then max exactly as the
-- committed full entry arms for global 6720-6783 and
-- 6784-6847; local 128 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 24, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl24 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 128

-- wMinFloatX4: local cases 0-63 (global 6720-6783)
-- wMaxFloatX4: local cases 64-127 (global 6784-6847)

bSelAFloatX4 :: Int# -> Int# -> Word#
bSelAFloatX4 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX4 :: Int# -> Int# -> Word#
bSelBFloatX4 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

{-# NOINLINE wMinFloatX4 #-}
wMinFloatX4 :: Int# -> Int# -> Int#
wMinFloatX4 c s =
  case unpackFloatX4# (minFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        _ -> -1#

{-# NOINLINE wMaxFloatX4 #-}
wMaxFloatX4 :: Int# -> Int# -> Int#
wMaxFloatX4 c s =
  case unpackFloatX4# (maxFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinFloatX4 0# 0#
  1# -> wMinFloatX4 0# 1#
  2# -> wMinFloatX4 0# 2#
  3# -> wMinFloatX4 0# 3#
  4# -> wMinFloatX4 0# 4#
  5# -> wMinFloatX4 0# 5#
  6# -> wMinFloatX4 0# 6#
  7# -> wMinFloatX4 0# 7#
  8# -> wMinFloatX4 1# 0#
  9# -> wMinFloatX4 1# 1#
  10# -> wMinFloatX4 1# 2#
  11# -> wMinFloatX4 1# 3#
  12# -> wMinFloatX4 1# 4#
  13# -> wMinFloatX4 1# 5#
  14# -> wMinFloatX4 1# 6#
  15# -> wMinFloatX4 1# 7#
  16# -> wMinFloatX4 2# 0#
  17# -> wMinFloatX4 2# 1#
  18# -> wMinFloatX4 2# 2#
  19# -> wMinFloatX4 2# 3#
  20# -> wMinFloatX4 2# 4#
  21# -> wMinFloatX4 2# 5#
  22# -> wMinFloatX4 2# 6#
  23# -> wMinFloatX4 2# 7#
  24# -> wMinFloatX4 3# 0#
  25# -> wMinFloatX4 3# 1#
  26# -> wMinFloatX4 3# 2#
  27# -> wMinFloatX4 3# 3#
  28# -> wMinFloatX4 3# 4#
  29# -> wMinFloatX4 3# 5#
  30# -> wMinFloatX4 3# 6#
  31# -> wMinFloatX4 3# 7#
  32# -> wMinFloatX4 4# 0#
  33# -> wMinFloatX4 4# 1#
  34# -> wMinFloatX4 4# 2#
  35# -> wMinFloatX4 4# 3#
  36# -> wMinFloatX4 4# 4#
  37# -> wMinFloatX4 4# 5#
  38# -> wMinFloatX4 4# 6#
  39# -> wMinFloatX4 4# 7#
  40# -> wMinFloatX4 5# 0#
  41# -> wMinFloatX4 5# 1#
  42# -> wMinFloatX4 5# 2#
  43# -> wMinFloatX4 5# 3#
  44# -> wMinFloatX4 5# 4#
  45# -> wMinFloatX4 5# 5#
  46# -> wMinFloatX4 5# 6#
  47# -> wMinFloatX4 5# 7#
  48# -> wMinFloatX4 6# 0#
  49# -> wMinFloatX4 6# 1#
  50# -> wMinFloatX4 6# 2#
  51# -> wMinFloatX4 6# 3#
  52# -> wMinFloatX4 6# 4#
  53# -> wMinFloatX4 6# 5#
  54# -> wMinFloatX4 6# 6#
  55# -> wMinFloatX4 6# 7#
  56# -> wMinFloatX4 7# 0#
  57# -> wMinFloatX4 7# 1#
  58# -> wMinFloatX4 7# 2#
  59# -> wMinFloatX4 7# 3#
  60# -> wMinFloatX4 7# 4#
  61# -> wMinFloatX4 7# 5#
  62# -> wMinFloatX4 7# 6#
  63# -> wMinFloatX4 7# 7#
  64# -> wMaxFloatX4 0# 0#
  65# -> wMaxFloatX4 0# 1#
  66# -> wMaxFloatX4 0# 2#
  67# -> wMaxFloatX4 0# 3#
  68# -> wMaxFloatX4 0# 4#
  69# -> wMaxFloatX4 0# 5#
  70# -> wMaxFloatX4 0# 6#
  71# -> wMaxFloatX4 0# 7#
  72# -> wMaxFloatX4 1# 0#
  73# -> wMaxFloatX4 1# 1#
  74# -> wMaxFloatX4 1# 2#
  75# -> wMaxFloatX4 1# 3#
  76# -> wMaxFloatX4 1# 4#
  77# -> wMaxFloatX4 1# 5#
  78# -> wMaxFloatX4 1# 6#
  79# -> wMaxFloatX4 1# 7#
  80# -> wMaxFloatX4 2# 0#
  81# -> wMaxFloatX4 2# 1#
  82# -> wMaxFloatX4 2# 2#
  83# -> wMaxFloatX4 2# 3#
  84# -> wMaxFloatX4 2# 4#
  85# -> wMaxFloatX4 2# 5#
  86# -> wMaxFloatX4 2# 6#
  87# -> wMaxFloatX4 2# 7#
  88# -> wMaxFloatX4 3# 0#
  89# -> wMaxFloatX4 3# 1#
  90# -> wMaxFloatX4 3# 2#
  91# -> wMaxFloatX4 3# 3#
  92# -> wMaxFloatX4 3# 4#
  93# -> wMaxFloatX4 3# 5#
  94# -> wMaxFloatX4 3# 6#
  95# -> wMaxFloatX4 3# 7#
  96# -> wMaxFloatX4 4# 0#
  97# -> wMaxFloatX4 4# 1#
  98# -> wMaxFloatX4 4# 2#
  99# -> wMaxFloatX4 4# 3#
  100# -> wMaxFloatX4 4# 4#
  101# -> wMaxFloatX4 4# 5#
  102# -> wMaxFloatX4 4# 6#
  103# -> wMaxFloatX4 4# 7#
  104# -> wMaxFloatX4 5# 0#
  105# -> wMaxFloatX4 5# 1#
  106# -> wMaxFloatX4 5# 2#
  107# -> wMaxFloatX4 5# 3#
  108# -> wMaxFloatX4 5# 4#
  109# -> wMaxFloatX4 5# 5#
  110# -> wMaxFloatX4 5# 6#
  111# -> wMaxFloatX4 5# 7#
  112# -> wMaxFloatX4 6# 0#
  113# -> wMaxFloatX4 6# 1#
  114# -> wMaxFloatX4 6# 2#
  115# -> wMaxFloatX4 6# 3#
  116# -> wMaxFloatX4 6# 4#
  117# -> wMaxFloatX4 6# 5#
  118# -> wMaxFloatX4 6# 6#
  119# -> wMaxFloatX4 6# 7#
  120# -> wMaxFloatX4 7# 0#
  121# -> wMaxFloatX4 7# 1#
  122# -> wMaxFloatX4 7# 2#
  123# -> wMaxFloatX4 7# 3#
  124# -> wMaxFloatX4 7# 4#
  125# -> wMaxFloatX4 7# 5#
  126# -> wMaxFloatX4 7# 6#
  127# -> wMaxFloatX4 7# 7#
  _ -> -1#
