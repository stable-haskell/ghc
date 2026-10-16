-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 08/30: shape Int32X16 (shape index 8,
-- 16 lanes, 4 cases). Covers full-corpus global rows 2880-3135
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 2880-3007 and
-- 3008-3135; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 8, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl08 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinInt32X16: local cases 0-127 (global 2880-3007)
-- wMaxInt32X16: local cases 128-255 (global 3008-3135)

bSelAInt32X16 :: Int# -> Int# -> Word#
bSelAInt32X16 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt32X16 :: Int# -> Int# -> Word#
bSelBInt32X16 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt32X16 #-}
wMinInt32X16 :: Int# -> Int# -> Int#
wMinInt32X16 c s =
  case unpackInt32X16# (minInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bSelAInt32X16 c 0#)), intToInt32# (word2Int# (bSelAInt32X16 c 1#)), intToInt32# (word2Int# (bSelAInt32X16 c 2#)), intToInt32# (word2Int# (bSelAInt32X16 c 3#)), intToInt32# (word2Int# (bSelAInt32X16 c 4#)), intToInt32# (word2Int# (bSelAInt32X16 c 5#)), intToInt32# (word2Int# (bSelAInt32X16 c 6#)), intToInt32# (word2Int# (bSelAInt32X16 c 7#)), intToInt32# (word2Int# (bSelAInt32X16 c 8#)), intToInt32# (word2Int# (bSelAInt32X16 c 9#)), intToInt32# (word2Int# (bSelAInt32X16 c 10#)), intToInt32# (word2Int# (bSelAInt32X16 c 11#)), intToInt32# (word2Int# (bSelAInt32X16 c 12#)), intToInt32# (word2Int# (bSelAInt32X16 c 13#)), intToInt32# (word2Int# (bSelAInt32X16 c 14#)), intToInt32# (word2Int# (bSelAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bSelBInt32X16 c 0#)), intToInt32# (word2Int# (bSelBInt32X16 c 1#)), intToInt32# (word2Int# (bSelBInt32X16 c 2#)), intToInt32# (word2Int# (bSelBInt32X16 c 3#)), intToInt32# (word2Int# (bSelBInt32X16 c 4#)), intToInt32# (word2Int# (bSelBInt32X16 c 5#)), intToInt32# (word2Int# (bSelBInt32X16 c 6#)), intToInt32# (word2Int# (bSelBInt32X16 c 7#)), intToInt32# (word2Int# (bSelBInt32X16 c 8#)), intToInt32# (word2Int# (bSelBInt32X16 c 9#)), intToInt32# (word2Int# (bSelBInt32X16 c 10#)), intToInt32# (word2Int# (bSelBInt32X16 c 11#)), intToInt32# (word2Int# (bSelBInt32X16 c 12#)), intToInt32# (word2Int# (bSelBInt32X16 c 13#)), intToInt32# (word2Int# (bSelBInt32X16 c 14#)), intToInt32# (word2Int# (bSelBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int32ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int32ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int32ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int32ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int32ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int32ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int32ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int32ToInt# a15))
        31# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt32X16 #-}
wMaxInt32X16 :: Int# -> Int# -> Int#
wMaxInt32X16 c s =
  case unpackInt32X16# (maxInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bSelAInt32X16 c 0#)), intToInt32# (word2Int# (bSelAInt32X16 c 1#)), intToInt32# (word2Int# (bSelAInt32X16 c 2#)), intToInt32# (word2Int# (bSelAInt32X16 c 3#)), intToInt32# (word2Int# (bSelAInt32X16 c 4#)), intToInt32# (word2Int# (bSelAInt32X16 c 5#)), intToInt32# (word2Int# (bSelAInt32X16 c 6#)), intToInt32# (word2Int# (bSelAInt32X16 c 7#)), intToInt32# (word2Int# (bSelAInt32X16 c 8#)), intToInt32# (word2Int# (bSelAInt32X16 c 9#)), intToInt32# (word2Int# (bSelAInt32X16 c 10#)), intToInt32# (word2Int# (bSelAInt32X16 c 11#)), intToInt32# (word2Int# (bSelAInt32X16 c 12#)), intToInt32# (word2Int# (bSelAInt32X16 c 13#)), intToInt32# (word2Int# (bSelAInt32X16 c 14#)), intToInt32# (word2Int# (bSelAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bSelBInt32X16 c 0#)), intToInt32# (word2Int# (bSelBInt32X16 c 1#)), intToInt32# (word2Int# (bSelBInt32X16 c 2#)), intToInt32# (word2Int# (bSelBInt32X16 c 3#)), intToInt32# (word2Int# (bSelBInt32X16 c 4#)), intToInt32# (word2Int# (bSelBInt32X16 c 5#)), intToInt32# (word2Int# (bSelBInt32X16 c 6#)), intToInt32# (word2Int# (bSelBInt32X16 c 7#)), intToInt32# (word2Int# (bSelBInt32X16 c 8#)), intToInt32# (word2Int# (bSelBInt32X16 c 9#)), intToInt32# (word2Int# (bSelBInt32X16 c 10#)), intToInt32# (word2Int# (bSelBInt32X16 c 11#)), intToInt32# (word2Int# (bSelBInt32X16 c 12#)), intToInt32# (word2Int# (bSelBInt32X16 c 13#)), intToInt32# (word2Int# (bSelBInt32X16 c 14#)), intToInt32# (word2Int# (bSelBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int32ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int32ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int32ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int32ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int32ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int32ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int32ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int32ToInt# a15))
        31# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt32X16 0# 0#
  1# -> wMinInt32X16 0# 1#
  2# -> wMinInt32X16 0# 2#
  3# -> wMinInt32X16 0# 3#
  4# -> wMinInt32X16 0# 4#
  5# -> wMinInt32X16 0# 5#
  6# -> wMinInt32X16 0# 6#
  7# -> wMinInt32X16 0# 7#
  8# -> wMinInt32X16 0# 8#
  9# -> wMinInt32X16 0# 9#
  10# -> wMinInt32X16 0# 10#
  11# -> wMinInt32X16 0# 11#
  12# -> wMinInt32X16 0# 12#
  13# -> wMinInt32X16 0# 13#
  14# -> wMinInt32X16 0# 14#
  15# -> wMinInt32X16 0# 15#
  16# -> wMinInt32X16 0# 16#
  17# -> wMinInt32X16 0# 17#
  18# -> wMinInt32X16 0# 18#
  19# -> wMinInt32X16 0# 19#
  20# -> wMinInt32X16 0# 20#
  21# -> wMinInt32X16 0# 21#
  22# -> wMinInt32X16 0# 22#
  23# -> wMinInt32X16 0# 23#
  24# -> wMinInt32X16 0# 24#
  25# -> wMinInt32X16 0# 25#
  26# -> wMinInt32X16 0# 26#
  27# -> wMinInt32X16 0# 27#
  28# -> wMinInt32X16 0# 28#
  29# -> wMinInt32X16 0# 29#
  30# -> wMinInt32X16 0# 30#
  31# -> wMinInt32X16 0# 31#
  32# -> wMinInt32X16 1# 0#
  33# -> wMinInt32X16 1# 1#
  34# -> wMinInt32X16 1# 2#
  35# -> wMinInt32X16 1# 3#
  36# -> wMinInt32X16 1# 4#
  37# -> wMinInt32X16 1# 5#
  38# -> wMinInt32X16 1# 6#
  39# -> wMinInt32X16 1# 7#
  40# -> wMinInt32X16 1# 8#
  41# -> wMinInt32X16 1# 9#
  42# -> wMinInt32X16 1# 10#
  43# -> wMinInt32X16 1# 11#
  44# -> wMinInt32X16 1# 12#
  45# -> wMinInt32X16 1# 13#
  46# -> wMinInt32X16 1# 14#
  47# -> wMinInt32X16 1# 15#
  48# -> wMinInt32X16 1# 16#
  49# -> wMinInt32X16 1# 17#
  50# -> wMinInt32X16 1# 18#
  51# -> wMinInt32X16 1# 19#
  52# -> wMinInt32X16 1# 20#
  53# -> wMinInt32X16 1# 21#
  54# -> wMinInt32X16 1# 22#
  55# -> wMinInt32X16 1# 23#
  56# -> wMinInt32X16 1# 24#
  57# -> wMinInt32X16 1# 25#
  58# -> wMinInt32X16 1# 26#
  59# -> wMinInt32X16 1# 27#
  60# -> wMinInt32X16 1# 28#
  61# -> wMinInt32X16 1# 29#
  62# -> wMinInt32X16 1# 30#
  63# -> wMinInt32X16 1# 31#
  64# -> wMinInt32X16 2# 0#
  65# -> wMinInt32X16 2# 1#
  66# -> wMinInt32X16 2# 2#
  67# -> wMinInt32X16 2# 3#
  68# -> wMinInt32X16 2# 4#
  69# -> wMinInt32X16 2# 5#
  70# -> wMinInt32X16 2# 6#
  71# -> wMinInt32X16 2# 7#
  72# -> wMinInt32X16 2# 8#
  73# -> wMinInt32X16 2# 9#
  74# -> wMinInt32X16 2# 10#
  75# -> wMinInt32X16 2# 11#
  76# -> wMinInt32X16 2# 12#
  77# -> wMinInt32X16 2# 13#
  78# -> wMinInt32X16 2# 14#
  79# -> wMinInt32X16 2# 15#
  80# -> wMinInt32X16 2# 16#
  81# -> wMinInt32X16 2# 17#
  82# -> wMinInt32X16 2# 18#
  83# -> wMinInt32X16 2# 19#
  84# -> wMinInt32X16 2# 20#
  85# -> wMinInt32X16 2# 21#
  86# -> wMinInt32X16 2# 22#
  87# -> wMinInt32X16 2# 23#
  88# -> wMinInt32X16 2# 24#
  89# -> wMinInt32X16 2# 25#
  90# -> wMinInt32X16 2# 26#
  91# -> wMinInt32X16 2# 27#
  92# -> wMinInt32X16 2# 28#
  93# -> wMinInt32X16 2# 29#
  94# -> wMinInt32X16 2# 30#
  95# -> wMinInt32X16 2# 31#
  96# -> wMinInt32X16 3# 0#
  97# -> wMinInt32X16 3# 1#
  98# -> wMinInt32X16 3# 2#
  99# -> wMinInt32X16 3# 3#
  100# -> wMinInt32X16 3# 4#
  101# -> wMinInt32X16 3# 5#
  102# -> wMinInt32X16 3# 6#
  103# -> wMinInt32X16 3# 7#
  104# -> wMinInt32X16 3# 8#
  105# -> wMinInt32X16 3# 9#
  106# -> wMinInt32X16 3# 10#
  107# -> wMinInt32X16 3# 11#
  108# -> wMinInt32X16 3# 12#
  109# -> wMinInt32X16 3# 13#
  110# -> wMinInt32X16 3# 14#
  111# -> wMinInt32X16 3# 15#
  112# -> wMinInt32X16 3# 16#
  113# -> wMinInt32X16 3# 17#
  114# -> wMinInt32X16 3# 18#
  115# -> wMinInt32X16 3# 19#
  116# -> wMinInt32X16 3# 20#
  117# -> wMinInt32X16 3# 21#
  118# -> wMinInt32X16 3# 22#
  119# -> wMinInt32X16 3# 23#
  120# -> wMinInt32X16 3# 24#
  121# -> wMinInt32X16 3# 25#
  122# -> wMinInt32X16 3# 26#
  123# -> wMinInt32X16 3# 27#
  124# -> wMinInt32X16 3# 28#
  125# -> wMinInt32X16 3# 29#
  126# -> wMinInt32X16 3# 30#
  127# -> wMinInt32X16 3# 31#
  128# -> wMaxInt32X16 0# 0#
  129# -> wMaxInt32X16 0# 1#
  130# -> wMaxInt32X16 0# 2#
  131# -> wMaxInt32X16 0# 3#
  132# -> wMaxInt32X16 0# 4#
  133# -> wMaxInt32X16 0# 5#
  134# -> wMaxInt32X16 0# 6#
  135# -> wMaxInt32X16 0# 7#
  136# -> wMaxInt32X16 0# 8#
  137# -> wMaxInt32X16 0# 9#
  138# -> wMaxInt32X16 0# 10#
  139# -> wMaxInt32X16 0# 11#
  140# -> wMaxInt32X16 0# 12#
  141# -> wMaxInt32X16 0# 13#
  142# -> wMaxInt32X16 0# 14#
  143# -> wMaxInt32X16 0# 15#
  144# -> wMaxInt32X16 0# 16#
  145# -> wMaxInt32X16 0# 17#
  146# -> wMaxInt32X16 0# 18#
  147# -> wMaxInt32X16 0# 19#
  148# -> wMaxInt32X16 0# 20#
  149# -> wMaxInt32X16 0# 21#
  150# -> wMaxInt32X16 0# 22#
  151# -> wMaxInt32X16 0# 23#
  152# -> wMaxInt32X16 0# 24#
  153# -> wMaxInt32X16 0# 25#
  154# -> wMaxInt32X16 0# 26#
  155# -> wMaxInt32X16 0# 27#
  156# -> wMaxInt32X16 0# 28#
  157# -> wMaxInt32X16 0# 29#
  158# -> wMaxInt32X16 0# 30#
  159# -> wMaxInt32X16 0# 31#
  160# -> wMaxInt32X16 1# 0#
  161# -> wMaxInt32X16 1# 1#
  162# -> wMaxInt32X16 1# 2#
  163# -> wMaxInt32X16 1# 3#
  164# -> wMaxInt32X16 1# 4#
  165# -> wMaxInt32X16 1# 5#
  166# -> wMaxInt32X16 1# 6#
  167# -> wMaxInt32X16 1# 7#
  168# -> wMaxInt32X16 1# 8#
  169# -> wMaxInt32X16 1# 9#
  170# -> wMaxInt32X16 1# 10#
  171# -> wMaxInt32X16 1# 11#
  172# -> wMaxInt32X16 1# 12#
  173# -> wMaxInt32X16 1# 13#
  174# -> wMaxInt32X16 1# 14#
  175# -> wMaxInt32X16 1# 15#
  176# -> wMaxInt32X16 1# 16#
  177# -> wMaxInt32X16 1# 17#
  178# -> wMaxInt32X16 1# 18#
  179# -> wMaxInt32X16 1# 19#
  180# -> wMaxInt32X16 1# 20#
  181# -> wMaxInt32X16 1# 21#
  182# -> wMaxInt32X16 1# 22#
  183# -> wMaxInt32X16 1# 23#
  184# -> wMaxInt32X16 1# 24#
  185# -> wMaxInt32X16 1# 25#
  186# -> wMaxInt32X16 1# 26#
  187# -> wMaxInt32X16 1# 27#
  188# -> wMaxInt32X16 1# 28#
  189# -> wMaxInt32X16 1# 29#
  190# -> wMaxInt32X16 1# 30#
  191# -> wMaxInt32X16 1# 31#
  192# -> wMaxInt32X16 2# 0#
  193# -> wMaxInt32X16 2# 1#
  194# -> wMaxInt32X16 2# 2#
  195# -> wMaxInt32X16 2# 3#
  196# -> wMaxInt32X16 2# 4#
  197# -> wMaxInt32X16 2# 5#
  198# -> wMaxInt32X16 2# 6#
  199# -> wMaxInt32X16 2# 7#
  200# -> wMaxInt32X16 2# 8#
  201# -> wMaxInt32X16 2# 9#
  202# -> wMaxInt32X16 2# 10#
  203# -> wMaxInt32X16 2# 11#
  204# -> wMaxInt32X16 2# 12#
  205# -> wMaxInt32X16 2# 13#
  206# -> wMaxInt32X16 2# 14#
  207# -> wMaxInt32X16 2# 15#
  208# -> wMaxInt32X16 2# 16#
  209# -> wMaxInt32X16 2# 17#
  210# -> wMaxInt32X16 2# 18#
  211# -> wMaxInt32X16 2# 19#
  212# -> wMaxInt32X16 2# 20#
  213# -> wMaxInt32X16 2# 21#
  214# -> wMaxInt32X16 2# 22#
  215# -> wMaxInt32X16 2# 23#
  216# -> wMaxInt32X16 2# 24#
  217# -> wMaxInt32X16 2# 25#
  218# -> wMaxInt32X16 2# 26#
  219# -> wMaxInt32X16 2# 27#
  220# -> wMaxInt32X16 2# 28#
  221# -> wMaxInt32X16 2# 29#
  222# -> wMaxInt32X16 2# 30#
  223# -> wMaxInt32X16 2# 31#
  224# -> wMaxInt32X16 3# 0#
  225# -> wMaxInt32X16 3# 1#
  226# -> wMaxInt32X16 3# 2#
  227# -> wMaxInt32X16 3# 3#
  228# -> wMaxInt32X16 3# 4#
  229# -> wMaxInt32X16 3# 5#
  230# -> wMaxInt32X16 3# 6#
  231# -> wMaxInt32X16 3# 7#
  232# -> wMaxInt32X16 3# 8#
  233# -> wMaxInt32X16 3# 9#
  234# -> wMaxInt32X16 3# 10#
  235# -> wMaxInt32X16 3# 11#
  236# -> wMaxInt32X16 3# 12#
  237# -> wMaxInt32X16 3# 13#
  238# -> wMaxInt32X16 3# 14#
  239# -> wMaxInt32X16 3# 15#
  240# -> wMaxInt32X16 3# 16#
  241# -> wMaxInt32X16 3# 17#
  242# -> wMaxInt32X16 3# 18#
  243# -> wMaxInt32X16 3# 19#
  244# -> wMaxInt32X16 3# 20#
  245# -> wMaxInt32X16 3# 21#
  246# -> wMaxInt32X16 3# 22#
  247# -> wMaxInt32X16 3# 23#
  248# -> wMaxInt32X16 3# 24#
  249# -> wMaxInt32X16 3# 25#
  250# -> wMaxInt32X16 3# 26#
  251# -> wMaxInt32X16 3# 27#
  252# -> wMaxInt32X16 3# 28#
  253# -> wMaxInt32X16 3# 29#
  254# -> wMaxInt32X16 3# 30#
  255# -> wMaxInt32X16 3# 31#
  _ -> -1#
