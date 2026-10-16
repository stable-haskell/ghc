-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 29/30: shape DoubleX8 (shape index 29,
-- 8 lanes, 8 cases). Covers full-corpus global rows 7808-8063
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 7808-7935 and
-- 7936-8063; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 29, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl29 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinDoubleX8: local cases 0-127 (global 7808-7935)
-- wMaxDoubleX8: local cases 128-255 (global 7936-8063)

bSelADoubleX8 :: Int# -> Int# -> Word#
bSelADoubleX8 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX8 :: Int# -> Int# -> Word#
bSelBDoubleX8 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

{-# NOINLINE wMinDoubleX8 #-}
wMinDoubleX8 :: Int# -> Int# -> Int#
wMinDoubleX8 c s =
  case unpackDoubleX8# (minDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        8# -> word2Int# (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })
        9# -> (a4 /=## a4)
        10# -> word2Int# (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })
        11# -> (a5 /=## a5)
        12# -> word2Int# (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })
        13# -> (a6 /=## a6)
        14# -> word2Int# (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) })
        15# -> (a7 /=## a7)
        _ -> -1#

{-# NOINLINE wMaxDoubleX8 #-}
wMaxDoubleX8 :: Int# -> Int# -> Int#
wMaxDoubleX8 c s =
  case unpackDoubleX8# (maxDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        8# -> word2Int# (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })
        9# -> (a4 /=## a4)
        10# -> word2Int# (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })
        11# -> (a5 /=## a5)
        12# -> word2Int# (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })
        13# -> (a6 /=## a6)
        14# -> word2Int# (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) })
        15# -> (a7 /=## a7)
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinDoubleX8 0# 0#
  1# -> wMinDoubleX8 0# 1#
  2# -> wMinDoubleX8 0# 2#
  3# -> wMinDoubleX8 0# 3#
  4# -> wMinDoubleX8 0# 4#
  5# -> wMinDoubleX8 0# 5#
  6# -> wMinDoubleX8 0# 6#
  7# -> wMinDoubleX8 0# 7#
  8# -> wMinDoubleX8 0# 8#
  9# -> wMinDoubleX8 0# 9#
  10# -> wMinDoubleX8 0# 10#
  11# -> wMinDoubleX8 0# 11#
  12# -> wMinDoubleX8 0# 12#
  13# -> wMinDoubleX8 0# 13#
  14# -> wMinDoubleX8 0# 14#
  15# -> wMinDoubleX8 0# 15#
  16# -> wMinDoubleX8 1# 0#
  17# -> wMinDoubleX8 1# 1#
  18# -> wMinDoubleX8 1# 2#
  19# -> wMinDoubleX8 1# 3#
  20# -> wMinDoubleX8 1# 4#
  21# -> wMinDoubleX8 1# 5#
  22# -> wMinDoubleX8 1# 6#
  23# -> wMinDoubleX8 1# 7#
  24# -> wMinDoubleX8 1# 8#
  25# -> wMinDoubleX8 1# 9#
  26# -> wMinDoubleX8 1# 10#
  27# -> wMinDoubleX8 1# 11#
  28# -> wMinDoubleX8 1# 12#
  29# -> wMinDoubleX8 1# 13#
  30# -> wMinDoubleX8 1# 14#
  31# -> wMinDoubleX8 1# 15#
  32# -> wMinDoubleX8 2# 0#
  33# -> wMinDoubleX8 2# 1#
  34# -> wMinDoubleX8 2# 2#
  35# -> wMinDoubleX8 2# 3#
  36# -> wMinDoubleX8 2# 4#
  37# -> wMinDoubleX8 2# 5#
  38# -> wMinDoubleX8 2# 6#
  39# -> wMinDoubleX8 2# 7#
  40# -> wMinDoubleX8 2# 8#
  41# -> wMinDoubleX8 2# 9#
  42# -> wMinDoubleX8 2# 10#
  43# -> wMinDoubleX8 2# 11#
  44# -> wMinDoubleX8 2# 12#
  45# -> wMinDoubleX8 2# 13#
  46# -> wMinDoubleX8 2# 14#
  47# -> wMinDoubleX8 2# 15#
  48# -> wMinDoubleX8 3# 0#
  49# -> wMinDoubleX8 3# 1#
  50# -> wMinDoubleX8 3# 2#
  51# -> wMinDoubleX8 3# 3#
  52# -> wMinDoubleX8 3# 4#
  53# -> wMinDoubleX8 3# 5#
  54# -> wMinDoubleX8 3# 6#
  55# -> wMinDoubleX8 3# 7#
  56# -> wMinDoubleX8 3# 8#
  57# -> wMinDoubleX8 3# 9#
  58# -> wMinDoubleX8 3# 10#
  59# -> wMinDoubleX8 3# 11#
  60# -> wMinDoubleX8 3# 12#
  61# -> wMinDoubleX8 3# 13#
  62# -> wMinDoubleX8 3# 14#
  63# -> wMinDoubleX8 3# 15#
  64# -> wMinDoubleX8 4# 0#
  65# -> wMinDoubleX8 4# 1#
  66# -> wMinDoubleX8 4# 2#
  67# -> wMinDoubleX8 4# 3#
  68# -> wMinDoubleX8 4# 4#
  69# -> wMinDoubleX8 4# 5#
  70# -> wMinDoubleX8 4# 6#
  71# -> wMinDoubleX8 4# 7#
  72# -> wMinDoubleX8 4# 8#
  73# -> wMinDoubleX8 4# 9#
  74# -> wMinDoubleX8 4# 10#
  75# -> wMinDoubleX8 4# 11#
  76# -> wMinDoubleX8 4# 12#
  77# -> wMinDoubleX8 4# 13#
  78# -> wMinDoubleX8 4# 14#
  79# -> wMinDoubleX8 4# 15#
  80# -> wMinDoubleX8 5# 0#
  81# -> wMinDoubleX8 5# 1#
  82# -> wMinDoubleX8 5# 2#
  83# -> wMinDoubleX8 5# 3#
  84# -> wMinDoubleX8 5# 4#
  85# -> wMinDoubleX8 5# 5#
  86# -> wMinDoubleX8 5# 6#
  87# -> wMinDoubleX8 5# 7#
  88# -> wMinDoubleX8 5# 8#
  89# -> wMinDoubleX8 5# 9#
  90# -> wMinDoubleX8 5# 10#
  91# -> wMinDoubleX8 5# 11#
  92# -> wMinDoubleX8 5# 12#
  93# -> wMinDoubleX8 5# 13#
  94# -> wMinDoubleX8 5# 14#
  95# -> wMinDoubleX8 5# 15#
  96# -> wMinDoubleX8 6# 0#
  97# -> wMinDoubleX8 6# 1#
  98# -> wMinDoubleX8 6# 2#
  99# -> wMinDoubleX8 6# 3#
  100# -> wMinDoubleX8 6# 4#
  101# -> wMinDoubleX8 6# 5#
  102# -> wMinDoubleX8 6# 6#
  103# -> wMinDoubleX8 6# 7#
  104# -> wMinDoubleX8 6# 8#
  105# -> wMinDoubleX8 6# 9#
  106# -> wMinDoubleX8 6# 10#
  107# -> wMinDoubleX8 6# 11#
  108# -> wMinDoubleX8 6# 12#
  109# -> wMinDoubleX8 6# 13#
  110# -> wMinDoubleX8 6# 14#
  111# -> wMinDoubleX8 6# 15#
  112# -> wMinDoubleX8 7# 0#
  113# -> wMinDoubleX8 7# 1#
  114# -> wMinDoubleX8 7# 2#
  115# -> wMinDoubleX8 7# 3#
  116# -> wMinDoubleX8 7# 4#
  117# -> wMinDoubleX8 7# 5#
  118# -> wMinDoubleX8 7# 6#
  119# -> wMinDoubleX8 7# 7#
  120# -> wMinDoubleX8 7# 8#
  121# -> wMinDoubleX8 7# 9#
  122# -> wMinDoubleX8 7# 10#
  123# -> wMinDoubleX8 7# 11#
  124# -> wMinDoubleX8 7# 12#
  125# -> wMinDoubleX8 7# 13#
  126# -> wMinDoubleX8 7# 14#
  127# -> wMinDoubleX8 7# 15#
  128# -> wMaxDoubleX8 0# 0#
  129# -> wMaxDoubleX8 0# 1#
  130# -> wMaxDoubleX8 0# 2#
  131# -> wMaxDoubleX8 0# 3#
  132# -> wMaxDoubleX8 0# 4#
  133# -> wMaxDoubleX8 0# 5#
  134# -> wMaxDoubleX8 0# 6#
  135# -> wMaxDoubleX8 0# 7#
  136# -> wMaxDoubleX8 0# 8#
  137# -> wMaxDoubleX8 0# 9#
  138# -> wMaxDoubleX8 0# 10#
  139# -> wMaxDoubleX8 0# 11#
  140# -> wMaxDoubleX8 0# 12#
  141# -> wMaxDoubleX8 0# 13#
  142# -> wMaxDoubleX8 0# 14#
  143# -> wMaxDoubleX8 0# 15#
  144# -> wMaxDoubleX8 1# 0#
  145# -> wMaxDoubleX8 1# 1#
  146# -> wMaxDoubleX8 1# 2#
  147# -> wMaxDoubleX8 1# 3#
  148# -> wMaxDoubleX8 1# 4#
  149# -> wMaxDoubleX8 1# 5#
  150# -> wMaxDoubleX8 1# 6#
  151# -> wMaxDoubleX8 1# 7#
  152# -> wMaxDoubleX8 1# 8#
  153# -> wMaxDoubleX8 1# 9#
  154# -> wMaxDoubleX8 1# 10#
  155# -> wMaxDoubleX8 1# 11#
  156# -> wMaxDoubleX8 1# 12#
  157# -> wMaxDoubleX8 1# 13#
  158# -> wMaxDoubleX8 1# 14#
  159# -> wMaxDoubleX8 1# 15#
  160# -> wMaxDoubleX8 2# 0#
  161# -> wMaxDoubleX8 2# 1#
  162# -> wMaxDoubleX8 2# 2#
  163# -> wMaxDoubleX8 2# 3#
  164# -> wMaxDoubleX8 2# 4#
  165# -> wMaxDoubleX8 2# 5#
  166# -> wMaxDoubleX8 2# 6#
  167# -> wMaxDoubleX8 2# 7#
  168# -> wMaxDoubleX8 2# 8#
  169# -> wMaxDoubleX8 2# 9#
  170# -> wMaxDoubleX8 2# 10#
  171# -> wMaxDoubleX8 2# 11#
  172# -> wMaxDoubleX8 2# 12#
  173# -> wMaxDoubleX8 2# 13#
  174# -> wMaxDoubleX8 2# 14#
  175# -> wMaxDoubleX8 2# 15#
  176# -> wMaxDoubleX8 3# 0#
  177# -> wMaxDoubleX8 3# 1#
  178# -> wMaxDoubleX8 3# 2#
  179# -> wMaxDoubleX8 3# 3#
  180# -> wMaxDoubleX8 3# 4#
  181# -> wMaxDoubleX8 3# 5#
  182# -> wMaxDoubleX8 3# 6#
  183# -> wMaxDoubleX8 3# 7#
  184# -> wMaxDoubleX8 3# 8#
  185# -> wMaxDoubleX8 3# 9#
  186# -> wMaxDoubleX8 3# 10#
  187# -> wMaxDoubleX8 3# 11#
  188# -> wMaxDoubleX8 3# 12#
  189# -> wMaxDoubleX8 3# 13#
  190# -> wMaxDoubleX8 3# 14#
  191# -> wMaxDoubleX8 3# 15#
  192# -> wMaxDoubleX8 4# 0#
  193# -> wMaxDoubleX8 4# 1#
  194# -> wMaxDoubleX8 4# 2#
  195# -> wMaxDoubleX8 4# 3#
  196# -> wMaxDoubleX8 4# 4#
  197# -> wMaxDoubleX8 4# 5#
  198# -> wMaxDoubleX8 4# 6#
  199# -> wMaxDoubleX8 4# 7#
  200# -> wMaxDoubleX8 4# 8#
  201# -> wMaxDoubleX8 4# 9#
  202# -> wMaxDoubleX8 4# 10#
  203# -> wMaxDoubleX8 4# 11#
  204# -> wMaxDoubleX8 4# 12#
  205# -> wMaxDoubleX8 4# 13#
  206# -> wMaxDoubleX8 4# 14#
  207# -> wMaxDoubleX8 4# 15#
  208# -> wMaxDoubleX8 5# 0#
  209# -> wMaxDoubleX8 5# 1#
  210# -> wMaxDoubleX8 5# 2#
  211# -> wMaxDoubleX8 5# 3#
  212# -> wMaxDoubleX8 5# 4#
  213# -> wMaxDoubleX8 5# 5#
  214# -> wMaxDoubleX8 5# 6#
  215# -> wMaxDoubleX8 5# 7#
  216# -> wMaxDoubleX8 5# 8#
  217# -> wMaxDoubleX8 5# 9#
  218# -> wMaxDoubleX8 5# 10#
  219# -> wMaxDoubleX8 5# 11#
  220# -> wMaxDoubleX8 5# 12#
  221# -> wMaxDoubleX8 5# 13#
  222# -> wMaxDoubleX8 5# 14#
  223# -> wMaxDoubleX8 5# 15#
  224# -> wMaxDoubleX8 6# 0#
  225# -> wMaxDoubleX8 6# 1#
  226# -> wMaxDoubleX8 6# 2#
  227# -> wMaxDoubleX8 6# 3#
  228# -> wMaxDoubleX8 6# 4#
  229# -> wMaxDoubleX8 6# 5#
  230# -> wMaxDoubleX8 6# 6#
  231# -> wMaxDoubleX8 6# 7#
  232# -> wMaxDoubleX8 6# 8#
  233# -> wMaxDoubleX8 6# 9#
  234# -> wMaxDoubleX8 6# 10#
  235# -> wMaxDoubleX8 6# 11#
  236# -> wMaxDoubleX8 6# 12#
  237# -> wMaxDoubleX8 6# 13#
  238# -> wMaxDoubleX8 6# 14#
  239# -> wMaxDoubleX8 6# 15#
  240# -> wMaxDoubleX8 7# 0#
  241# -> wMaxDoubleX8 7# 1#
  242# -> wMaxDoubleX8 7# 2#
  243# -> wMaxDoubleX8 7# 3#
  244# -> wMaxDoubleX8 7# 4#
  245# -> wMaxDoubleX8 7# 5#
  246# -> wMaxDoubleX8 7# 6#
  247# -> wMaxDoubleX8 7# 7#
  248# -> wMaxDoubleX8 7# 8#
  249# -> wMaxDoubleX8 7# 9#
  250# -> wMaxDoubleX8 7# 10#
  251# -> wMaxDoubleX8 7# 11#
  252# -> wMaxDoubleX8 7# 12#
  253# -> wMaxDoubleX8 7# 13#
  254# -> wMaxDoubleX8 7# 14#
  255# -> wMaxDoubleX8 7# 15#
  _ -> -1#
