-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 25/30: shape FloatX8 (shape index 25,
-- 8 lanes, 8 cases). Covers full-corpus global rows 6848-7103
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 6848-6975 and
-- 6976-7103; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 25, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl25 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinFloatX8: local cases 0-127 (global 6848-6975)
-- wMaxFloatX8: local cases 128-255 (global 6976-7103)

bSelAFloatX8 :: Int# -> Int# -> Word#
bSelAFloatX8 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX8 :: Int# -> Int# -> Word#
bSelBFloatX8 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

{-# NOINLINE wMinFloatX8 #-}
wMinFloatX8 :: Int# -> Int# -> Int#
wMinFloatX8 c s =
  case unpackFloatX8# (minFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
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
        _ -> -1#

{-# NOINLINE wMaxFloatX8 #-}
wMaxFloatX8 :: Int# -> Int# -> Int#
wMaxFloatX8 c s =
  case unpackFloatX8# (maxFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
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
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinFloatX8 0# 0#
  1# -> wMinFloatX8 0# 1#
  2# -> wMinFloatX8 0# 2#
  3# -> wMinFloatX8 0# 3#
  4# -> wMinFloatX8 0# 4#
  5# -> wMinFloatX8 0# 5#
  6# -> wMinFloatX8 0# 6#
  7# -> wMinFloatX8 0# 7#
  8# -> wMinFloatX8 0# 8#
  9# -> wMinFloatX8 0# 9#
  10# -> wMinFloatX8 0# 10#
  11# -> wMinFloatX8 0# 11#
  12# -> wMinFloatX8 0# 12#
  13# -> wMinFloatX8 0# 13#
  14# -> wMinFloatX8 0# 14#
  15# -> wMinFloatX8 0# 15#
  16# -> wMinFloatX8 1# 0#
  17# -> wMinFloatX8 1# 1#
  18# -> wMinFloatX8 1# 2#
  19# -> wMinFloatX8 1# 3#
  20# -> wMinFloatX8 1# 4#
  21# -> wMinFloatX8 1# 5#
  22# -> wMinFloatX8 1# 6#
  23# -> wMinFloatX8 1# 7#
  24# -> wMinFloatX8 1# 8#
  25# -> wMinFloatX8 1# 9#
  26# -> wMinFloatX8 1# 10#
  27# -> wMinFloatX8 1# 11#
  28# -> wMinFloatX8 1# 12#
  29# -> wMinFloatX8 1# 13#
  30# -> wMinFloatX8 1# 14#
  31# -> wMinFloatX8 1# 15#
  32# -> wMinFloatX8 2# 0#
  33# -> wMinFloatX8 2# 1#
  34# -> wMinFloatX8 2# 2#
  35# -> wMinFloatX8 2# 3#
  36# -> wMinFloatX8 2# 4#
  37# -> wMinFloatX8 2# 5#
  38# -> wMinFloatX8 2# 6#
  39# -> wMinFloatX8 2# 7#
  40# -> wMinFloatX8 2# 8#
  41# -> wMinFloatX8 2# 9#
  42# -> wMinFloatX8 2# 10#
  43# -> wMinFloatX8 2# 11#
  44# -> wMinFloatX8 2# 12#
  45# -> wMinFloatX8 2# 13#
  46# -> wMinFloatX8 2# 14#
  47# -> wMinFloatX8 2# 15#
  48# -> wMinFloatX8 3# 0#
  49# -> wMinFloatX8 3# 1#
  50# -> wMinFloatX8 3# 2#
  51# -> wMinFloatX8 3# 3#
  52# -> wMinFloatX8 3# 4#
  53# -> wMinFloatX8 3# 5#
  54# -> wMinFloatX8 3# 6#
  55# -> wMinFloatX8 3# 7#
  56# -> wMinFloatX8 3# 8#
  57# -> wMinFloatX8 3# 9#
  58# -> wMinFloatX8 3# 10#
  59# -> wMinFloatX8 3# 11#
  60# -> wMinFloatX8 3# 12#
  61# -> wMinFloatX8 3# 13#
  62# -> wMinFloatX8 3# 14#
  63# -> wMinFloatX8 3# 15#
  64# -> wMinFloatX8 4# 0#
  65# -> wMinFloatX8 4# 1#
  66# -> wMinFloatX8 4# 2#
  67# -> wMinFloatX8 4# 3#
  68# -> wMinFloatX8 4# 4#
  69# -> wMinFloatX8 4# 5#
  70# -> wMinFloatX8 4# 6#
  71# -> wMinFloatX8 4# 7#
  72# -> wMinFloatX8 4# 8#
  73# -> wMinFloatX8 4# 9#
  74# -> wMinFloatX8 4# 10#
  75# -> wMinFloatX8 4# 11#
  76# -> wMinFloatX8 4# 12#
  77# -> wMinFloatX8 4# 13#
  78# -> wMinFloatX8 4# 14#
  79# -> wMinFloatX8 4# 15#
  80# -> wMinFloatX8 5# 0#
  81# -> wMinFloatX8 5# 1#
  82# -> wMinFloatX8 5# 2#
  83# -> wMinFloatX8 5# 3#
  84# -> wMinFloatX8 5# 4#
  85# -> wMinFloatX8 5# 5#
  86# -> wMinFloatX8 5# 6#
  87# -> wMinFloatX8 5# 7#
  88# -> wMinFloatX8 5# 8#
  89# -> wMinFloatX8 5# 9#
  90# -> wMinFloatX8 5# 10#
  91# -> wMinFloatX8 5# 11#
  92# -> wMinFloatX8 5# 12#
  93# -> wMinFloatX8 5# 13#
  94# -> wMinFloatX8 5# 14#
  95# -> wMinFloatX8 5# 15#
  96# -> wMinFloatX8 6# 0#
  97# -> wMinFloatX8 6# 1#
  98# -> wMinFloatX8 6# 2#
  99# -> wMinFloatX8 6# 3#
  100# -> wMinFloatX8 6# 4#
  101# -> wMinFloatX8 6# 5#
  102# -> wMinFloatX8 6# 6#
  103# -> wMinFloatX8 6# 7#
  104# -> wMinFloatX8 6# 8#
  105# -> wMinFloatX8 6# 9#
  106# -> wMinFloatX8 6# 10#
  107# -> wMinFloatX8 6# 11#
  108# -> wMinFloatX8 6# 12#
  109# -> wMinFloatX8 6# 13#
  110# -> wMinFloatX8 6# 14#
  111# -> wMinFloatX8 6# 15#
  112# -> wMinFloatX8 7# 0#
  113# -> wMinFloatX8 7# 1#
  114# -> wMinFloatX8 7# 2#
  115# -> wMinFloatX8 7# 3#
  116# -> wMinFloatX8 7# 4#
  117# -> wMinFloatX8 7# 5#
  118# -> wMinFloatX8 7# 6#
  119# -> wMinFloatX8 7# 7#
  120# -> wMinFloatX8 7# 8#
  121# -> wMinFloatX8 7# 9#
  122# -> wMinFloatX8 7# 10#
  123# -> wMinFloatX8 7# 11#
  124# -> wMinFloatX8 7# 12#
  125# -> wMinFloatX8 7# 13#
  126# -> wMinFloatX8 7# 14#
  127# -> wMinFloatX8 7# 15#
  128# -> wMaxFloatX8 0# 0#
  129# -> wMaxFloatX8 0# 1#
  130# -> wMaxFloatX8 0# 2#
  131# -> wMaxFloatX8 0# 3#
  132# -> wMaxFloatX8 0# 4#
  133# -> wMaxFloatX8 0# 5#
  134# -> wMaxFloatX8 0# 6#
  135# -> wMaxFloatX8 0# 7#
  136# -> wMaxFloatX8 0# 8#
  137# -> wMaxFloatX8 0# 9#
  138# -> wMaxFloatX8 0# 10#
  139# -> wMaxFloatX8 0# 11#
  140# -> wMaxFloatX8 0# 12#
  141# -> wMaxFloatX8 0# 13#
  142# -> wMaxFloatX8 0# 14#
  143# -> wMaxFloatX8 0# 15#
  144# -> wMaxFloatX8 1# 0#
  145# -> wMaxFloatX8 1# 1#
  146# -> wMaxFloatX8 1# 2#
  147# -> wMaxFloatX8 1# 3#
  148# -> wMaxFloatX8 1# 4#
  149# -> wMaxFloatX8 1# 5#
  150# -> wMaxFloatX8 1# 6#
  151# -> wMaxFloatX8 1# 7#
  152# -> wMaxFloatX8 1# 8#
  153# -> wMaxFloatX8 1# 9#
  154# -> wMaxFloatX8 1# 10#
  155# -> wMaxFloatX8 1# 11#
  156# -> wMaxFloatX8 1# 12#
  157# -> wMaxFloatX8 1# 13#
  158# -> wMaxFloatX8 1# 14#
  159# -> wMaxFloatX8 1# 15#
  160# -> wMaxFloatX8 2# 0#
  161# -> wMaxFloatX8 2# 1#
  162# -> wMaxFloatX8 2# 2#
  163# -> wMaxFloatX8 2# 3#
  164# -> wMaxFloatX8 2# 4#
  165# -> wMaxFloatX8 2# 5#
  166# -> wMaxFloatX8 2# 6#
  167# -> wMaxFloatX8 2# 7#
  168# -> wMaxFloatX8 2# 8#
  169# -> wMaxFloatX8 2# 9#
  170# -> wMaxFloatX8 2# 10#
  171# -> wMaxFloatX8 2# 11#
  172# -> wMaxFloatX8 2# 12#
  173# -> wMaxFloatX8 2# 13#
  174# -> wMaxFloatX8 2# 14#
  175# -> wMaxFloatX8 2# 15#
  176# -> wMaxFloatX8 3# 0#
  177# -> wMaxFloatX8 3# 1#
  178# -> wMaxFloatX8 3# 2#
  179# -> wMaxFloatX8 3# 3#
  180# -> wMaxFloatX8 3# 4#
  181# -> wMaxFloatX8 3# 5#
  182# -> wMaxFloatX8 3# 6#
  183# -> wMaxFloatX8 3# 7#
  184# -> wMaxFloatX8 3# 8#
  185# -> wMaxFloatX8 3# 9#
  186# -> wMaxFloatX8 3# 10#
  187# -> wMaxFloatX8 3# 11#
  188# -> wMaxFloatX8 3# 12#
  189# -> wMaxFloatX8 3# 13#
  190# -> wMaxFloatX8 3# 14#
  191# -> wMaxFloatX8 3# 15#
  192# -> wMaxFloatX8 4# 0#
  193# -> wMaxFloatX8 4# 1#
  194# -> wMaxFloatX8 4# 2#
  195# -> wMaxFloatX8 4# 3#
  196# -> wMaxFloatX8 4# 4#
  197# -> wMaxFloatX8 4# 5#
  198# -> wMaxFloatX8 4# 6#
  199# -> wMaxFloatX8 4# 7#
  200# -> wMaxFloatX8 4# 8#
  201# -> wMaxFloatX8 4# 9#
  202# -> wMaxFloatX8 4# 10#
  203# -> wMaxFloatX8 4# 11#
  204# -> wMaxFloatX8 4# 12#
  205# -> wMaxFloatX8 4# 13#
  206# -> wMaxFloatX8 4# 14#
  207# -> wMaxFloatX8 4# 15#
  208# -> wMaxFloatX8 5# 0#
  209# -> wMaxFloatX8 5# 1#
  210# -> wMaxFloatX8 5# 2#
  211# -> wMaxFloatX8 5# 3#
  212# -> wMaxFloatX8 5# 4#
  213# -> wMaxFloatX8 5# 5#
  214# -> wMaxFloatX8 5# 6#
  215# -> wMaxFloatX8 5# 7#
  216# -> wMaxFloatX8 5# 8#
  217# -> wMaxFloatX8 5# 9#
  218# -> wMaxFloatX8 5# 10#
  219# -> wMaxFloatX8 5# 11#
  220# -> wMaxFloatX8 5# 12#
  221# -> wMaxFloatX8 5# 13#
  222# -> wMaxFloatX8 5# 14#
  223# -> wMaxFloatX8 5# 15#
  224# -> wMaxFloatX8 6# 0#
  225# -> wMaxFloatX8 6# 1#
  226# -> wMaxFloatX8 6# 2#
  227# -> wMaxFloatX8 6# 3#
  228# -> wMaxFloatX8 6# 4#
  229# -> wMaxFloatX8 6# 5#
  230# -> wMaxFloatX8 6# 6#
  231# -> wMaxFloatX8 6# 7#
  232# -> wMaxFloatX8 6# 8#
  233# -> wMaxFloatX8 6# 9#
  234# -> wMaxFloatX8 6# 10#
  235# -> wMaxFloatX8 6# 11#
  236# -> wMaxFloatX8 6# 12#
  237# -> wMaxFloatX8 6# 13#
  238# -> wMaxFloatX8 6# 14#
  239# -> wMaxFloatX8 6# 15#
  240# -> wMaxFloatX8 7# 0#
  241# -> wMaxFloatX8 7# 1#
  242# -> wMaxFloatX8 7# 2#
  243# -> wMaxFloatX8 7# 3#
  244# -> wMaxFloatX8 7# 4#
  245# -> wMaxFloatX8 7# 5#
  246# -> wMaxFloatX8 7# 6#
  247# -> wMaxFloatX8 7# 7#
  248# -> wMaxFloatX8 7# 8#
  249# -> wMaxFloatX8 7# 9#
  250# -> wMaxFloatX8 7# 10#
  251# -> wMaxFloatX8 7# 11#
  252# -> wMaxFloatX8 7# 12#
  253# -> wMaxFloatX8 7# 13#
  254# -> wMaxFloatX8 7# 14#
  255# -> wMaxFloatX8 7# 15#
  _ -> -1#
