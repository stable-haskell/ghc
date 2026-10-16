-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 26/30: shape FloatX16 (shape index 26,
-- 16 lanes, 8 cases). Covers full-corpus global rows 7104-7615
-- (512 vector rows: local 0-511 select min then max exactly as the
-- committed full entry arms for global 7104-7359 and
-- 7360-7615; local 512 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 26, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl26 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 512

-- wMinFloatX16: local cases 0-255 (global 7104-7359)
-- wMaxFloatX16: local cases 256-511 (global 7360-7615)

bSelAFloatX16 :: Int# -> Int# -> Word#
bSelAFloatX16 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX16 :: Int# -> Int# -> Word#
bSelBFloatX16 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

{-# NOINLINE wMinFloatX16 #-}
wMinFloatX16 :: Int# -> Int# -> Int#
wMinFloatX16 c s =
  case unpackFloatX16# (minFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        16# -> word2Int# (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })
        17# -> neFloat# a8 a8
        18# -> word2Int# (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })
        19# -> neFloat# a9 a9
        20# -> word2Int# (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })
        21# -> neFloat# a10 a10
        22# -> word2Int# (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })
        23# -> neFloat# a11 a11
        24# -> word2Int# (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })
        25# -> neFloat# a12 a12
        26# -> word2Int# (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })
        27# -> neFloat# a13 a13
        28# -> word2Int# (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })
        29# -> neFloat# a14 a14
        30# -> word2Int# (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) })
        31# -> neFloat# a15 a15
        _ -> -1#

{-# NOINLINE wMaxFloatX16 #-}
wMaxFloatX16 :: Int# -> Int# -> Int#
wMaxFloatX16 c s =
  case unpackFloatX16# (maxFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        16# -> word2Int# (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })
        17# -> neFloat# a8 a8
        18# -> word2Int# (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })
        19# -> neFloat# a9 a9
        20# -> word2Int# (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })
        21# -> neFloat# a10 a10
        22# -> word2Int# (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })
        23# -> neFloat# a11 a11
        24# -> word2Int# (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })
        25# -> neFloat# a12 a12
        26# -> word2Int# (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })
        27# -> neFloat# a13 a13
        28# -> word2Int# (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })
        29# -> neFloat# a14 a14
        30# -> word2Int# (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) })
        31# -> neFloat# a15 a15
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinFloatX16 0# 0#
  1# -> wMinFloatX16 0# 1#
  2# -> wMinFloatX16 0# 2#
  3# -> wMinFloatX16 0# 3#
  4# -> wMinFloatX16 0# 4#
  5# -> wMinFloatX16 0# 5#
  6# -> wMinFloatX16 0# 6#
  7# -> wMinFloatX16 0# 7#
  8# -> wMinFloatX16 0# 8#
  9# -> wMinFloatX16 0# 9#
  10# -> wMinFloatX16 0# 10#
  11# -> wMinFloatX16 0# 11#
  12# -> wMinFloatX16 0# 12#
  13# -> wMinFloatX16 0# 13#
  14# -> wMinFloatX16 0# 14#
  15# -> wMinFloatX16 0# 15#
  16# -> wMinFloatX16 0# 16#
  17# -> wMinFloatX16 0# 17#
  18# -> wMinFloatX16 0# 18#
  19# -> wMinFloatX16 0# 19#
  20# -> wMinFloatX16 0# 20#
  21# -> wMinFloatX16 0# 21#
  22# -> wMinFloatX16 0# 22#
  23# -> wMinFloatX16 0# 23#
  24# -> wMinFloatX16 0# 24#
  25# -> wMinFloatX16 0# 25#
  26# -> wMinFloatX16 0# 26#
  27# -> wMinFloatX16 0# 27#
  28# -> wMinFloatX16 0# 28#
  29# -> wMinFloatX16 0# 29#
  30# -> wMinFloatX16 0# 30#
  31# -> wMinFloatX16 0# 31#
  32# -> wMinFloatX16 1# 0#
  33# -> wMinFloatX16 1# 1#
  34# -> wMinFloatX16 1# 2#
  35# -> wMinFloatX16 1# 3#
  36# -> wMinFloatX16 1# 4#
  37# -> wMinFloatX16 1# 5#
  38# -> wMinFloatX16 1# 6#
  39# -> wMinFloatX16 1# 7#
  40# -> wMinFloatX16 1# 8#
  41# -> wMinFloatX16 1# 9#
  42# -> wMinFloatX16 1# 10#
  43# -> wMinFloatX16 1# 11#
  44# -> wMinFloatX16 1# 12#
  45# -> wMinFloatX16 1# 13#
  46# -> wMinFloatX16 1# 14#
  47# -> wMinFloatX16 1# 15#
  48# -> wMinFloatX16 1# 16#
  49# -> wMinFloatX16 1# 17#
  50# -> wMinFloatX16 1# 18#
  51# -> wMinFloatX16 1# 19#
  52# -> wMinFloatX16 1# 20#
  53# -> wMinFloatX16 1# 21#
  54# -> wMinFloatX16 1# 22#
  55# -> wMinFloatX16 1# 23#
  56# -> wMinFloatX16 1# 24#
  57# -> wMinFloatX16 1# 25#
  58# -> wMinFloatX16 1# 26#
  59# -> wMinFloatX16 1# 27#
  60# -> wMinFloatX16 1# 28#
  61# -> wMinFloatX16 1# 29#
  62# -> wMinFloatX16 1# 30#
  63# -> wMinFloatX16 1# 31#
  64# -> wMinFloatX16 2# 0#
  65# -> wMinFloatX16 2# 1#
  66# -> wMinFloatX16 2# 2#
  67# -> wMinFloatX16 2# 3#
  68# -> wMinFloatX16 2# 4#
  69# -> wMinFloatX16 2# 5#
  70# -> wMinFloatX16 2# 6#
  71# -> wMinFloatX16 2# 7#
  72# -> wMinFloatX16 2# 8#
  73# -> wMinFloatX16 2# 9#
  74# -> wMinFloatX16 2# 10#
  75# -> wMinFloatX16 2# 11#
  76# -> wMinFloatX16 2# 12#
  77# -> wMinFloatX16 2# 13#
  78# -> wMinFloatX16 2# 14#
  79# -> wMinFloatX16 2# 15#
  80# -> wMinFloatX16 2# 16#
  81# -> wMinFloatX16 2# 17#
  82# -> wMinFloatX16 2# 18#
  83# -> wMinFloatX16 2# 19#
  84# -> wMinFloatX16 2# 20#
  85# -> wMinFloatX16 2# 21#
  86# -> wMinFloatX16 2# 22#
  87# -> wMinFloatX16 2# 23#
  88# -> wMinFloatX16 2# 24#
  89# -> wMinFloatX16 2# 25#
  90# -> wMinFloatX16 2# 26#
  91# -> wMinFloatX16 2# 27#
  92# -> wMinFloatX16 2# 28#
  93# -> wMinFloatX16 2# 29#
  94# -> wMinFloatX16 2# 30#
  95# -> wMinFloatX16 2# 31#
  96# -> wMinFloatX16 3# 0#
  97# -> wMinFloatX16 3# 1#
  98# -> wMinFloatX16 3# 2#
  99# -> wMinFloatX16 3# 3#
  100# -> wMinFloatX16 3# 4#
  101# -> wMinFloatX16 3# 5#
  102# -> wMinFloatX16 3# 6#
  103# -> wMinFloatX16 3# 7#
  104# -> wMinFloatX16 3# 8#
  105# -> wMinFloatX16 3# 9#
  106# -> wMinFloatX16 3# 10#
  107# -> wMinFloatX16 3# 11#
  108# -> wMinFloatX16 3# 12#
  109# -> wMinFloatX16 3# 13#
  110# -> wMinFloatX16 3# 14#
  111# -> wMinFloatX16 3# 15#
  112# -> wMinFloatX16 3# 16#
  113# -> wMinFloatX16 3# 17#
  114# -> wMinFloatX16 3# 18#
  115# -> wMinFloatX16 3# 19#
  116# -> wMinFloatX16 3# 20#
  117# -> wMinFloatX16 3# 21#
  118# -> wMinFloatX16 3# 22#
  119# -> wMinFloatX16 3# 23#
  120# -> wMinFloatX16 3# 24#
  121# -> wMinFloatX16 3# 25#
  122# -> wMinFloatX16 3# 26#
  123# -> wMinFloatX16 3# 27#
  124# -> wMinFloatX16 3# 28#
  125# -> wMinFloatX16 3# 29#
  126# -> wMinFloatX16 3# 30#
  127# -> wMinFloatX16 3# 31#
  128# -> wMinFloatX16 4# 0#
  129# -> wMinFloatX16 4# 1#
  130# -> wMinFloatX16 4# 2#
  131# -> wMinFloatX16 4# 3#
  132# -> wMinFloatX16 4# 4#
  133# -> wMinFloatX16 4# 5#
  134# -> wMinFloatX16 4# 6#
  135# -> wMinFloatX16 4# 7#
  136# -> wMinFloatX16 4# 8#
  137# -> wMinFloatX16 4# 9#
  138# -> wMinFloatX16 4# 10#
  139# -> wMinFloatX16 4# 11#
  140# -> wMinFloatX16 4# 12#
  141# -> wMinFloatX16 4# 13#
  142# -> wMinFloatX16 4# 14#
  143# -> wMinFloatX16 4# 15#
  144# -> wMinFloatX16 4# 16#
  145# -> wMinFloatX16 4# 17#
  146# -> wMinFloatX16 4# 18#
  147# -> wMinFloatX16 4# 19#
  148# -> wMinFloatX16 4# 20#
  149# -> wMinFloatX16 4# 21#
  150# -> wMinFloatX16 4# 22#
  151# -> wMinFloatX16 4# 23#
  152# -> wMinFloatX16 4# 24#
  153# -> wMinFloatX16 4# 25#
  154# -> wMinFloatX16 4# 26#
  155# -> wMinFloatX16 4# 27#
  156# -> wMinFloatX16 4# 28#
  157# -> wMinFloatX16 4# 29#
  158# -> wMinFloatX16 4# 30#
  159# -> wMinFloatX16 4# 31#
  160# -> wMinFloatX16 5# 0#
  161# -> wMinFloatX16 5# 1#
  162# -> wMinFloatX16 5# 2#
  163# -> wMinFloatX16 5# 3#
  164# -> wMinFloatX16 5# 4#
  165# -> wMinFloatX16 5# 5#
  166# -> wMinFloatX16 5# 6#
  167# -> wMinFloatX16 5# 7#
  168# -> wMinFloatX16 5# 8#
  169# -> wMinFloatX16 5# 9#
  170# -> wMinFloatX16 5# 10#
  171# -> wMinFloatX16 5# 11#
  172# -> wMinFloatX16 5# 12#
  173# -> wMinFloatX16 5# 13#
  174# -> wMinFloatX16 5# 14#
  175# -> wMinFloatX16 5# 15#
  176# -> wMinFloatX16 5# 16#
  177# -> wMinFloatX16 5# 17#
  178# -> wMinFloatX16 5# 18#
  179# -> wMinFloatX16 5# 19#
  180# -> wMinFloatX16 5# 20#
  181# -> wMinFloatX16 5# 21#
  182# -> wMinFloatX16 5# 22#
  183# -> wMinFloatX16 5# 23#
  184# -> wMinFloatX16 5# 24#
  185# -> wMinFloatX16 5# 25#
  186# -> wMinFloatX16 5# 26#
  187# -> wMinFloatX16 5# 27#
  188# -> wMinFloatX16 5# 28#
  189# -> wMinFloatX16 5# 29#
  190# -> wMinFloatX16 5# 30#
  191# -> wMinFloatX16 5# 31#
  192# -> wMinFloatX16 6# 0#
  193# -> wMinFloatX16 6# 1#
  194# -> wMinFloatX16 6# 2#
  195# -> wMinFloatX16 6# 3#
  196# -> wMinFloatX16 6# 4#
  197# -> wMinFloatX16 6# 5#
  198# -> wMinFloatX16 6# 6#
  199# -> wMinFloatX16 6# 7#
  200# -> wMinFloatX16 6# 8#
  201# -> wMinFloatX16 6# 9#
  202# -> wMinFloatX16 6# 10#
  203# -> wMinFloatX16 6# 11#
  204# -> wMinFloatX16 6# 12#
  205# -> wMinFloatX16 6# 13#
  206# -> wMinFloatX16 6# 14#
  207# -> wMinFloatX16 6# 15#
  208# -> wMinFloatX16 6# 16#
  209# -> wMinFloatX16 6# 17#
  210# -> wMinFloatX16 6# 18#
  211# -> wMinFloatX16 6# 19#
  212# -> wMinFloatX16 6# 20#
  213# -> wMinFloatX16 6# 21#
  214# -> wMinFloatX16 6# 22#
  215# -> wMinFloatX16 6# 23#
  216# -> wMinFloatX16 6# 24#
  217# -> wMinFloatX16 6# 25#
  218# -> wMinFloatX16 6# 26#
  219# -> wMinFloatX16 6# 27#
  220# -> wMinFloatX16 6# 28#
  221# -> wMinFloatX16 6# 29#
  222# -> wMinFloatX16 6# 30#
  223# -> wMinFloatX16 6# 31#
  224# -> wMinFloatX16 7# 0#
  225# -> wMinFloatX16 7# 1#
  226# -> wMinFloatX16 7# 2#
  227# -> wMinFloatX16 7# 3#
  228# -> wMinFloatX16 7# 4#
  229# -> wMinFloatX16 7# 5#
  230# -> wMinFloatX16 7# 6#
  231# -> wMinFloatX16 7# 7#
  232# -> wMinFloatX16 7# 8#
  233# -> wMinFloatX16 7# 9#
  234# -> wMinFloatX16 7# 10#
  235# -> wMinFloatX16 7# 11#
  236# -> wMinFloatX16 7# 12#
  237# -> wMinFloatX16 7# 13#
  238# -> wMinFloatX16 7# 14#
  239# -> wMinFloatX16 7# 15#
  240# -> wMinFloatX16 7# 16#
  241# -> wMinFloatX16 7# 17#
  242# -> wMinFloatX16 7# 18#
  243# -> wMinFloatX16 7# 19#
  244# -> wMinFloatX16 7# 20#
  245# -> wMinFloatX16 7# 21#
  246# -> wMinFloatX16 7# 22#
  247# -> wMinFloatX16 7# 23#
  248# -> wMinFloatX16 7# 24#
  249# -> wMinFloatX16 7# 25#
  250# -> wMinFloatX16 7# 26#
  251# -> wMinFloatX16 7# 27#
  252# -> wMinFloatX16 7# 28#
  253# -> wMinFloatX16 7# 29#
  254# -> wMinFloatX16 7# 30#
  255# -> wMinFloatX16 7# 31#
  256# -> wMaxFloatX16 0# 0#
  257# -> wMaxFloatX16 0# 1#
  258# -> wMaxFloatX16 0# 2#
  259# -> wMaxFloatX16 0# 3#
  260# -> wMaxFloatX16 0# 4#
  261# -> wMaxFloatX16 0# 5#
  262# -> wMaxFloatX16 0# 6#
  263# -> wMaxFloatX16 0# 7#
  264# -> wMaxFloatX16 0# 8#
  265# -> wMaxFloatX16 0# 9#
  266# -> wMaxFloatX16 0# 10#
  267# -> wMaxFloatX16 0# 11#
  268# -> wMaxFloatX16 0# 12#
  269# -> wMaxFloatX16 0# 13#
  270# -> wMaxFloatX16 0# 14#
  271# -> wMaxFloatX16 0# 15#
  272# -> wMaxFloatX16 0# 16#
  273# -> wMaxFloatX16 0# 17#
  274# -> wMaxFloatX16 0# 18#
  275# -> wMaxFloatX16 0# 19#
  276# -> wMaxFloatX16 0# 20#
  277# -> wMaxFloatX16 0# 21#
  278# -> wMaxFloatX16 0# 22#
  279# -> wMaxFloatX16 0# 23#
  280# -> wMaxFloatX16 0# 24#
  281# -> wMaxFloatX16 0# 25#
  282# -> wMaxFloatX16 0# 26#
  283# -> wMaxFloatX16 0# 27#
  284# -> wMaxFloatX16 0# 28#
  285# -> wMaxFloatX16 0# 29#
  286# -> wMaxFloatX16 0# 30#
  287# -> wMaxFloatX16 0# 31#
  288# -> wMaxFloatX16 1# 0#
  289# -> wMaxFloatX16 1# 1#
  290# -> wMaxFloatX16 1# 2#
  291# -> wMaxFloatX16 1# 3#
  292# -> wMaxFloatX16 1# 4#
  293# -> wMaxFloatX16 1# 5#
  294# -> wMaxFloatX16 1# 6#
  295# -> wMaxFloatX16 1# 7#
  296# -> wMaxFloatX16 1# 8#
  297# -> wMaxFloatX16 1# 9#
  298# -> wMaxFloatX16 1# 10#
  299# -> wMaxFloatX16 1# 11#
  300# -> wMaxFloatX16 1# 12#
  301# -> wMaxFloatX16 1# 13#
  302# -> wMaxFloatX16 1# 14#
  303# -> wMaxFloatX16 1# 15#
  304# -> wMaxFloatX16 1# 16#
  305# -> wMaxFloatX16 1# 17#
  306# -> wMaxFloatX16 1# 18#
  307# -> wMaxFloatX16 1# 19#
  308# -> wMaxFloatX16 1# 20#
  309# -> wMaxFloatX16 1# 21#
  310# -> wMaxFloatX16 1# 22#
  311# -> wMaxFloatX16 1# 23#
  312# -> wMaxFloatX16 1# 24#
  313# -> wMaxFloatX16 1# 25#
  314# -> wMaxFloatX16 1# 26#
  315# -> wMaxFloatX16 1# 27#
  316# -> wMaxFloatX16 1# 28#
  317# -> wMaxFloatX16 1# 29#
  318# -> wMaxFloatX16 1# 30#
  319# -> wMaxFloatX16 1# 31#
  320# -> wMaxFloatX16 2# 0#
  321# -> wMaxFloatX16 2# 1#
  322# -> wMaxFloatX16 2# 2#
  323# -> wMaxFloatX16 2# 3#
  324# -> wMaxFloatX16 2# 4#
  325# -> wMaxFloatX16 2# 5#
  326# -> wMaxFloatX16 2# 6#
  327# -> wMaxFloatX16 2# 7#
  328# -> wMaxFloatX16 2# 8#
  329# -> wMaxFloatX16 2# 9#
  330# -> wMaxFloatX16 2# 10#
  331# -> wMaxFloatX16 2# 11#
  332# -> wMaxFloatX16 2# 12#
  333# -> wMaxFloatX16 2# 13#
  334# -> wMaxFloatX16 2# 14#
  335# -> wMaxFloatX16 2# 15#
  336# -> wMaxFloatX16 2# 16#
  337# -> wMaxFloatX16 2# 17#
  338# -> wMaxFloatX16 2# 18#
  339# -> wMaxFloatX16 2# 19#
  340# -> wMaxFloatX16 2# 20#
  341# -> wMaxFloatX16 2# 21#
  342# -> wMaxFloatX16 2# 22#
  343# -> wMaxFloatX16 2# 23#
  344# -> wMaxFloatX16 2# 24#
  345# -> wMaxFloatX16 2# 25#
  346# -> wMaxFloatX16 2# 26#
  347# -> wMaxFloatX16 2# 27#
  348# -> wMaxFloatX16 2# 28#
  349# -> wMaxFloatX16 2# 29#
  350# -> wMaxFloatX16 2# 30#
  351# -> wMaxFloatX16 2# 31#
  352# -> wMaxFloatX16 3# 0#
  353# -> wMaxFloatX16 3# 1#
  354# -> wMaxFloatX16 3# 2#
  355# -> wMaxFloatX16 3# 3#
  356# -> wMaxFloatX16 3# 4#
  357# -> wMaxFloatX16 3# 5#
  358# -> wMaxFloatX16 3# 6#
  359# -> wMaxFloatX16 3# 7#
  360# -> wMaxFloatX16 3# 8#
  361# -> wMaxFloatX16 3# 9#
  362# -> wMaxFloatX16 3# 10#
  363# -> wMaxFloatX16 3# 11#
  364# -> wMaxFloatX16 3# 12#
  365# -> wMaxFloatX16 3# 13#
  366# -> wMaxFloatX16 3# 14#
  367# -> wMaxFloatX16 3# 15#
  368# -> wMaxFloatX16 3# 16#
  369# -> wMaxFloatX16 3# 17#
  370# -> wMaxFloatX16 3# 18#
  371# -> wMaxFloatX16 3# 19#
  372# -> wMaxFloatX16 3# 20#
  373# -> wMaxFloatX16 3# 21#
  374# -> wMaxFloatX16 3# 22#
  375# -> wMaxFloatX16 3# 23#
  376# -> wMaxFloatX16 3# 24#
  377# -> wMaxFloatX16 3# 25#
  378# -> wMaxFloatX16 3# 26#
  379# -> wMaxFloatX16 3# 27#
  380# -> wMaxFloatX16 3# 28#
  381# -> wMaxFloatX16 3# 29#
  382# -> wMaxFloatX16 3# 30#
  383# -> wMaxFloatX16 3# 31#
  384# -> wMaxFloatX16 4# 0#
  385# -> wMaxFloatX16 4# 1#
  386# -> wMaxFloatX16 4# 2#
  387# -> wMaxFloatX16 4# 3#
  388# -> wMaxFloatX16 4# 4#
  389# -> wMaxFloatX16 4# 5#
  390# -> wMaxFloatX16 4# 6#
  391# -> wMaxFloatX16 4# 7#
  392# -> wMaxFloatX16 4# 8#
  393# -> wMaxFloatX16 4# 9#
  394# -> wMaxFloatX16 4# 10#
  395# -> wMaxFloatX16 4# 11#
  396# -> wMaxFloatX16 4# 12#
  397# -> wMaxFloatX16 4# 13#
  398# -> wMaxFloatX16 4# 14#
  399# -> wMaxFloatX16 4# 15#
  400# -> wMaxFloatX16 4# 16#
  401# -> wMaxFloatX16 4# 17#
  402# -> wMaxFloatX16 4# 18#
  403# -> wMaxFloatX16 4# 19#
  404# -> wMaxFloatX16 4# 20#
  405# -> wMaxFloatX16 4# 21#
  406# -> wMaxFloatX16 4# 22#
  407# -> wMaxFloatX16 4# 23#
  408# -> wMaxFloatX16 4# 24#
  409# -> wMaxFloatX16 4# 25#
  410# -> wMaxFloatX16 4# 26#
  411# -> wMaxFloatX16 4# 27#
  412# -> wMaxFloatX16 4# 28#
  413# -> wMaxFloatX16 4# 29#
  414# -> wMaxFloatX16 4# 30#
  415# -> wMaxFloatX16 4# 31#
  416# -> wMaxFloatX16 5# 0#
  417# -> wMaxFloatX16 5# 1#
  418# -> wMaxFloatX16 5# 2#
  419# -> wMaxFloatX16 5# 3#
  420# -> wMaxFloatX16 5# 4#
  421# -> wMaxFloatX16 5# 5#
  422# -> wMaxFloatX16 5# 6#
  423# -> wMaxFloatX16 5# 7#
  424# -> wMaxFloatX16 5# 8#
  425# -> wMaxFloatX16 5# 9#
  426# -> wMaxFloatX16 5# 10#
  427# -> wMaxFloatX16 5# 11#
  428# -> wMaxFloatX16 5# 12#
  429# -> wMaxFloatX16 5# 13#
  430# -> wMaxFloatX16 5# 14#
  431# -> wMaxFloatX16 5# 15#
  432# -> wMaxFloatX16 5# 16#
  433# -> wMaxFloatX16 5# 17#
  434# -> wMaxFloatX16 5# 18#
  435# -> wMaxFloatX16 5# 19#
  436# -> wMaxFloatX16 5# 20#
  437# -> wMaxFloatX16 5# 21#
  438# -> wMaxFloatX16 5# 22#
  439# -> wMaxFloatX16 5# 23#
  440# -> wMaxFloatX16 5# 24#
  441# -> wMaxFloatX16 5# 25#
  442# -> wMaxFloatX16 5# 26#
  443# -> wMaxFloatX16 5# 27#
  444# -> wMaxFloatX16 5# 28#
  445# -> wMaxFloatX16 5# 29#
  446# -> wMaxFloatX16 5# 30#
  447# -> wMaxFloatX16 5# 31#
  448# -> wMaxFloatX16 6# 0#
  449# -> wMaxFloatX16 6# 1#
  450# -> wMaxFloatX16 6# 2#
  451# -> wMaxFloatX16 6# 3#
  452# -> wMaxFloatX16 6# 4#
  453# -> wMaxFloatX16 6# 5#
  454# -> wMaxFloatX16 6# 6#
  455# -> wMaxFloatX16 6# 7#
  456# -> wMaxFloatX16 6# 8#
  457# -> wMaxFloatX16 6# 9#
  458# -> wMaxFloatX16 6# 10#
  459# -> wMaxFloatX16 6# 11#
  460# -> wMaxFloatX16 6# 12#
  461# -> wMaxFloatX16 6# 13#
  462# -> wMaxFloatX16 6# 14#
  463# -> wMaxFloatX16 6# 15#
  464# -> wMaxFloatX16 6# 16#
  465# -> wMaxFloatX16 6# 17#
  466# -> wMaxFloatX16 6# 18#
  467# -> wMaxFloatX16 6# 19#
  468# -> wMaxFloatX16 6# 20#
  469# -> wMaxFloatX16 6# 21#
  470# -> wMaxFloatX16 6# 22#
  471# -> wMaxFloatX16 6# 23#
  472# -> wMaxFloatX16 6# 24#
  473# -> wMaxFloatX16 6# 25#
  474# -> wMaxFloatX16 6# 26#
  475# -> wMaxFloatX16 6# 27#
  476# -> wMaxFloatX16 6# 28#
  477# -> wMaxFloatX16 6# 29#
  478# -> wMaxFloatX16 6# 30#
  479# -> wMaxFloatX16 6# 31#
  480# -> wMaxFloatX16 7# 0#
  481# -> wMaxFloatX16 7# 1#
  482# -> wMaxFloatX16 7# 2#
  483# -> wMaxFloatX16 7# 3#
  484# -> wMaxFloatX16 7# 4#
  485# -> wMaxFloatX16 7# 5#
  486# -> wMaxFloatX16 7# 6#
  487# -> wMaxFloatX16 7# 7#
  488# -> wMaxFloatX16 7# 8#
  489# -> wMaxFloatX16 7# 9#
  490# -> wMaxFloatX16 7# 10#
  491# -> wMaxFloatX16 7# 11#
  492# -> wMaxFloatX16 7# 12#
  493# -> wMaxFloatX16 7# 13#
  494# -> wMaxFloatX16 7# 14#
  495# -> wMaxFloatX16 7# 15#
  496# -> wMaxFloatX16 7# 16#
  497# -> wMaxFloatX16 7# 17#
  498# -> wMaxFloatX16 7# 18#
  499# -> wMaxFloatX16 7# 19#
  500# -> wMaxFloatX16 7# 20#
  501# -> wMaxFloatX16 7# 21#
  502# -> wMaxFloatX16 7# 22#
  503# -> wMaxFloatX16 7# 23#
  504# -> wMaxFloatX16 7# 24#
  505# -> wMaxFloatX16 7# 25#
  506# -> wMaxFloatX16 7# 26#
  507# -> wMaxFloatX16 7# 27#
  508# -> wMaxFloatX16 7# 28#
  509# -> wMaxFloatX16 7# 29#
  510# -> wMaxFloatX16 7# 30#
  511# -> wMaxFloatX16 7# 31#
  _ -> -1#
