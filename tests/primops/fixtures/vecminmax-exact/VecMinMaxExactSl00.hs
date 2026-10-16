-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 00/30: shape Int8X16 (shape index 0,
-- 16 lanes, 4 cases). Covers full-corpus global rows 0-255
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 0-127 and
-- 128-255; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 0, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl00 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinInt8X16: local cases 0-127 (global 0-127)
-- wMaxInt8X16: local cases 128-255 (global 128-255)

bSelAInt8X16 :: Int# -> Int# -> Word#
bSelAInt8X16 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X16 :: Int# -> Int# -> Word#
bSelBInt8X16 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt8X16 #-}
wMinInt8X16 :: Int# -> Int# -> Int#
wMinInt8X16 c s =
  case unpackInt8X16# (minInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bSelAInt8X16 c 0#)), intToInt8# (word2Int# (bSelAInt8X16 c 1#)), intToInt8# (word2Int# (bSelAInt8X16 c 2#)), intToInt8# (word2Int# (bSelAInt8X16 c 3#)), intToInt8# (word2Int# (bSelAInt8X16 c 4#)), intToInt8# (word2Int# (bSelAInt8X16 c 5#)), intToInt8# (word2Int# (bSelAInt8X16 c 6#)), intToInt8# (word2Int# (bSelAInt8X16 c 7#)), intToInt8# (word2Int# (bSelAInt8X16 c 8#)), intToInt8# (word2Int# (bSelAInt8X16 c 9#)), intToInt8# (word2Int# (bSelAInt8X16 c 10#)), intToInt8# (word2Int# (bSelAInt8X16 c 11#)), intToInt8# (word2Int# (bSelAInt8X16 c 12#)), intToInt8# (word2Int# (bSelAInt8X16 c 13#)), intToInt8# (word2Int# (bSelAInt8X16 c 14#)), intToInt8# (word2Int# (bSelAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bSelBInt8X16 c 0#)), intToInt8# (word2Int# (bSelBInt8X16 c 1#)), intToInt8# (word2Int# (bSelBInt8X16 c 2#)), intToInt8# (word2Int# (bSelBInt8X16 c 3#)), intToInt8# (word2Int# (bSelBInt8X16 c 4#)), intToInt8# (word2Int# (bSelBInt8X16 c 5#)), intToInt8# (word2Int# (bSelBInt8X16 c 6#)), intToInt8# (word2Int# (bSelBInt8X16 c 7#)), intToInt8# (word2Int# (bSelBInt8X16 c 8#)), intToInt8# (word2Int# (bSelBInt8X16 c 9#)), intToInt8# (word2Int# (bSelBInt8X16 c 10#)), intToInt8# (word2Int# (bSelBInt8X16 c 11#)), intToInt8# (word2Int# (bSelBInt8X16 c 12#)), intToInt8# (word2Int# (bSelBInt8X16 c 13#)), intToInt8# (word2Int# (bSelBInt8X16 c 14#)), intToInt8# (word2Int# (bSelBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt8X16 #-}
wMaxInt8X16 :: Int# -> Int# -> Int#
wMaxInt8X16 c s =
  case unpackInt8X16# (maxInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bSelAInt8X16 c 0#)), intToInt8# (word2Int# (bSelAInt8X16 c 1#)), intToInt8# (word2Int# (bSelAInt8X16 c 2#)), intToInt8# (word2Int# (bSelAInt8X16 c 3#)), intToInt8# (word2Int# (bSelAInt8X16 c 4#)), intToInt8# (word2Int# (bSelAInt8X16 c 5#)), intToInt8# (word2Int# (bSelAInt8X16 c 6#)), intToInt8# (word2Int# (bSelAInt8X16 c 7#)), intToInt8# (word2Int# (bSelAInt8X16 c 8#)), intToInt8# (word2Int# (bSelAInt8X16 c 9#)), intToInt8# (word2Int# (bSelAInt8X16 c 10#)), intToInt8# (word2Int# (bSelAInt8X16 c 11#)), intToInt8# (word2Int# (bSelAInt8X16 c 12#)), intToInt8# (word2Int# (bSelAInt8X16 c 13#)), intToInt8# (word2Int# (bSelAInt8X16 c 14#)), intToInt8# (word2Int# (bSelAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bSelBInt8X16 c 0#)), intToInt8# (word2Int# (bSelBInt8X16 c 1#)), intToInt8# (word2Int# (bSelBInt8X16 c 2#)), intToInt8# (word2Int# (bSelBInt8X16 c 3#)), intToInt8# (word2Int# (bSelBInt8X16 c 4#)), intToInt8# (word2Int# (bSelBInt8X16 c 5#)), intToInt8# (word2Int# (bSelBInt8X16 c 6#)), intToInt8# (word2Int# (bSelBInt8X16 c 7#)), intToInt8# (word2Int# (bSelBInt8X16 c 8#)), intToInt8# (word2Int# (bSelBInt8X16 c 9#)), intToInt8# (word2Int# (bSelBInt8X16 c 10#)), intToInt8# (word2Int# (bSelBInt8X16 c 11#)), intToInt8# (word2Int# (bSelBInt8X16 c 12#)), intToInt8# (word2Int# (bSelBInt8X16 c 13#)), intToInt8# (word2Int# (bSelBInt8X16 c 14#)), intToInt8# (word2Int# (bSelBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt8X16 0# 0#
  1# -> wMinInt8X16 0# 1#
  2# -> wMinInt8X16 0# 2#
  3# -> wMinInt8X16 0# 3#
  4# -> wMinInt8X16 0# 4#
  5# -> wMinInt8X16 0# 5#
  6# -> wMinInt8X16 0# 6#
  7# -> wMinInt8X16 0# 7#
  8# -> wMinInt8X16 0# 8#
  9# -> wMinInt8X16 0# 9#
  10# -> wMinInt8X16 0# 10#
  11# -> wMinInt8X16 0# 11#
  12# -> wMinInt8X16 0# 12#
  13# -> wMinInt8X16 0# 13#
  14# -> wMinInt8X16 0# 14#
  15# -> wMinInt8X16 0# 15#
  16# -> wMinInt8X16 0# 16#
  17# -> wMinInt8X16 0# 17#
  18# -> wMinInt8X16 0# 18#
  19# -> wMinInt8X16 0# 19#
  20# -> wMinInt8X16 0# 20#
  21# -> wMinInt8X16 0# 21#
  22# -> wMinInt8X16 0# 22#
  23# -> wMinInt8X16 0# 23#
  24# -> wMinInt8X16 0# 24#
  25# -> wMinInt8X16 0# 25#
  26# -> wMinInt8X16 0# 26#
  27# -> wMinInt8X16 0# 27#
  28# -> wMinInt8X16 0# 28#
  29# -> wMinInt8X16 0# 29#
  30# -> wMinInt8X16 0# 30#
  31# -> wMinInt8X16 0# 31#
  32# -> wMinInt8X16 1# 0#
  33# -> wMinInt8X16 1# 1#
  34# -> wMinInt8X16 1# 2#
  35# -> wMinInt8X16 1# 3#
  36# -> wMinInt8X16 1# 4#
  37# -> wMinInt8X16 1# 5#
  38# -> wMinInt8X16 1# 6#
  39# -> wMinInt8X16 1# 7#
  40# -> wMinInt8X16 1# 8#
  41# -> wMinInt8X16 1# 9#
  42# -> wMinInt8X16 1# 10#
  43# -> wMinInt8X16 1# 11#
  44# -> wMinInt8X16 1# 12#
  45# -> wMinInt8X16 1# 13#
  46# -> wMinInt8X16 1# 14#
  47# -> wMinInt8X16 1# 15#
  48# -> wMinInt8X16 1# 16#
  49# -> wMinInt8X16 1# 17#
  50# -> wMinInt8X16 1# 18#
  51# -> wMinInt8X16 1# 19#
  52# -> wMinInt8X16 1# 20#
  53# -> wMinInt8X16 1# 21#
  54# -> wMinInt8X16 1# 22#
  55# -> wMinInt8X16 1# 23#
  56# -> wMinInt8X16 1# 24#
  57# -> wMinInt8X16 1# 25#
  58# -> wMinInt8X16 1# 26#
  59# -> wMinInt8X16 1# 27#
  60# -> wMinInt8X16 1# 28#
  61# -> wMinInt8X16 1# 29#
  62# -> wMinInt8X16 1# 30#
  63# -> wMinInt8X16 1# 31#
  64# -> wMinInt8X16 2# 0#
  65# -> wMinInt8X16 2# 1#
  66# -> wMinInt8X16 2# 2#
  67# -> wMinInt8X16 2# 3#
  68# -> wMinInt8X16 2# 4#
  69# -> wMinInt8X16 2# 5#
  70# -> wMinInt8X16 2# 6#
  71# -> wMinInt8X16 2# 7#
  72# -> wMinInt8X16 2# 8#
  73# -> wMinInt8X16 2# 9#
  74# -> wMinInt8X16 2# 10#
  75# -> wMinInt8X16 2# 11#
  76# -> wMinInt8X16 2# 12#
  77# -> wMinInt8X16 2# 13#
  78# -> wMinInt8X16 2# 14#
  79# -> wMinInt8X16 2# 15#
  80# -> wMinInt8X16 2# 16#
  81# -> wMinInt8X16 2# 17#
  82# -> wMinInt8X16 2# 18#
  83# -> wMinInt8X16 2# 19#
  84# -> wMinInt8X16 2# 20#
  85# -> wMinInt8X16 2# 21#
  86# -> wMinInt8X16 2# 22#
  87# -> wMinInt8X16 2# 23#
  88# -> wMinInt8X16 2# 24#
  89# -> wMinInt8X16 2# 25#
  90# -> wMinInt8X16 2# 26#
  91# -> wMinInt8X16 2# 27#
  92# -> wMinInt8X16 2# 28#
  93# -> wMinInt8X16 2# 29#
  94# -> wMinInt8X16 2# 30#
  95# -> wMinInt8X16 2# 31#
  96# -> wMinInt8X16 3# 0#
  97# -> wMinInt8X16 3# 1#
  98# -> wMinInt8X16 3# 2#
  99# -> wMinInt8X16 3# 3#
  100# -> wMinInt8X16 3# 4#
  101# -> wMinInt8X16 3# 5#
  102# -> wMinInt8X16 3# 6#
  103# -> wMinInt8X16 3# 7#
  104# -> wMinInt8X16 3# 8#
  105# -> wMinInt8X16 3# 9#
  106# -> wMinInt8X16 3# 10#
  107# -> wMinInt8X16 3# 11#
  108# -> wMinInt8X16 3# 12#
  109# -> wMinInt8X16 3# 13#
  110# -> wMinInt8X16 3# 14#
  111# -> wMinInt8X16 3# 15#
  112# -> wMinInt8X16 3# 16#
  113# -> wMinInt8X16 3# 17#
  114# -> wMinInt8X16 3# 18#
  115# -> wMinInt8X16 3# 19#
  116# -> wMinInt8X16 3# 20#
  117# -> wMinInt8X16 3# 21#
  118# -> wMinInt8X16 3# 22#
  119# -> wMinInt8X16 3# 23#
  120# -> wMinInt8X16 3# 24#
  121# -> wMinInt8X16 3# 25#
  122# -> wMinInt8X16 3# 26#
  123# -> wMinInt8X16 3# 27#
  124# -> wMinInt8X16 3# 28#
  125# -> wMinInt8X16 3# 29#
  126# -> wMinInt8X16 3# 30#
  127# -> wMinInt8X16 3# 31#
  128# -> wMaxInt8X16 0# 0#
  129# -> wMaxInt8X16 0# 1#
  130# -> wMaxInt8X16 0# 2#
  131# -> wMaxInt8X16 0# 3#
  132# -> wMaxInt8X16 0# 4#
  133# -> wMaxInt8X16 0# 5#
  134# -> wMaxInt8X16 0# 6#
  135# -> wMaxInt8X16 0# 7#
  136# -> wMaxInt8X16 0# 8#
  137# -> wMaxInt8X16 0# 9#
  138# -> wMaxInt8X16 0# 10#
  139# -> wMaxInt8X16 0# 11#
  140# -> wMaxInt8X16 0# 12#
  141# -> wMaxInt8X16 0# 13#
  142# -> wMaxInt8X16 0# 14#
  143# -> wMaxInt8X16 0# 15#
  144# -> wMaxInt8X16 0# 16#
  145# -> wMaxInt8X16 0# 17#
  146# -> wMaxInt8X16 0# 18#
  147# -> wMaxInt8X16 0# 19#
  148# -> wMaxInt8X16 0# 20#
  149# -> wMaxInt8X16 0# 21#
  150# -> wMaxInt8X16 0# 22#
  151# -> wMaxInt8X16 0# 23#
  152# -> wMaxInt8X16 0# 24#
  153# -> wMaxInt8X16 0# 25#
  154# -> wMaxInt8X16 0# 26#
  155# -> wMaxInt8X16 0# 27#
  156# -> wMaxInt8X16 0# 28#
  157# -> wMaxInt8X16 0# 29#
  158# -> wMaxInt8X16 0# 30#
  159# -> wMaxInt8X16 0# 31#
  160# -> wMaxInt8X16 1# 0#
  161# -> wMaxInt8X16 1# 1#
  162# -> wMaxInt8X16 1# 2#
  163# -> wMaxInt8X16 1# 3#
  164# -> wMaxInt8X16 1# 4#
  165# -> wMaxInt8X16 1# 5#
  166# -> wMaxInt8X16 1# 6#
  167# -> wMaxInt8X16 1# 7#
  168# -> wMaxInt8X16 1# 8#
  169# -> wMaxInt8X16 1# 9#
  170# -> wMaxInt8X16 1# 10#
  171# -> wMaxInt8X16 1# 11#
  172# -> wMaxInt8X16 1# 12#
  173# -> wMaxInt8X16 1# 13#
  174# -> wMaxInt8X16 1# 14#
  175# -> wMaxInt8X16 1# 15#
  176# -> wMaxInt8X16 1# 16#
  177# -> wMaxInt8X16 1# 17#
  178# -> wMaxInt8X16 1# 18#
  179# -> wMaxInt8X16 1# 19#
  180# -> wMaxInt8X16 1# 20#
  181# -> wMaxInt8X16 1# 21#
  182# -> wMaxInt8X16 1# 22#
  183# -> wMaxInt8X16 1# 23#
  184# -> wMaxInt8X16 1# 24#
  185# -> wMaxInt8X16 1# 25#
  186# -> wMaxInt8X16 1# 26#
  187# -> wMaxInt8X16 1# 27#
  188# -> wMaxInt8X16 1# 28#
  189# -> wMaxInt8X16 1# 29#
  190# -> wMaxInt8X16 1# 30#
  191# -> wMaxInt8X16 1# 31#
  192# -> wMaxInt8X16 2# 0#
  193# -> wMaxInt8X16 2# 1#
  194# -> wMaxInt8X16 2# 2#
  195# -> wMaxInt8X16 2# 3#
  196# -> wMaxInt8X16 2# 4#
  197# -> wMaxInt8X16 2# 5#
  198# -> wMaxInt8X16 2# 6#
  199# -> wMaxInt8X16 2# 7#
  200# -> wMaxInt8X16 2# 8#
  201# -> wMaxInt8X16 2# 9#
  202# -> wMaxInt8X16 2# 10#
  203# -> wMaxInt8X16 2# 11#
  204# -> wMaxInt8X16 2# 12#
  205# -> wMaxInt8X16 2# 13#
  206# -> wMaxInt8X16 2# 14#
  207# -> wMaxInt8X16 2# 15#
  208# -> wMaxInt8X16 2# 16#
  209# -> wMaxInt8X16 2# 17#
  210# -> wMaxInt8X16 2# 18#
  211# -> wMaxInt8X16 2# 19#
  212# -> wMaxInt8X16 2# 20#
  213# -> wMaxInt8X16 2# 21#
  214# -> wMaxInt8X16 2# 22#
  215# -> wMaxInt8X16 2# 23#
  216# -> wMaxInt8X16 2# 24#
  217# -> wMaxInt8X16 2# 25#
  218# -> wMaxInt8X16 2# 26#
  219# -> wMaxInt8X16 2# 27#
  220# -> wMaxInt8X16 2# 28#
  221# -> wMaxInt8X16 2# 29#
  222# -> wMaxInt8X16 2# 30#
  223# -> wMaxInt8X16 2# 31#
  224# -> wMaxInt8X16 3# 0#
  225# -> wMaxInt8X16 3# 1#
  226# -> wMaxInt8X16 3# 2#
  227# -> wMaxInt8X16 3# 3#
  228# -> wMaxInt8X16 3# 4#
  229# -> wMaxInt8X16 3# 5#
  230# -> wMaxInt8X16 3# 6#
  231# -> wMaxInt8X16 3# 7#
  232# -> wMaxInt8X16 3# 8#
  233# -> wMaxInt8X16 3# 9#
  234# -> wMaxInt8X16 3# 10#
  235# -> wMaxInt8X16 3# 11#
  236# -> wMaxInt8X16 3# 12#
  237# -> wMaxInt8X16 3# 13#
  238# -> wMaxInt8X16 3# 14#
  239# -> wMaxInt8X16 3# 15#
  240# -> wMaxInt8X16 3# 16#
  241# -> wMaxInt8X16 3# 17#
  242# -> wMaxInt8X16 3# 18#
  243# -> wMaxInt8X16 3# 19#
  244# -> wMaxInt8X16 3# 20#
  245# -> wMaxInt8X16 3# 21#
  246# -> wMaxInt8X16 3# 22#
  247# -> wMaxInt8X16 3# 23#
  248# -> wMaxInt8X16 3# 24#
  249# -> wMaxInt8X16 3# 25#
  250# -> wMaxInt8X16 3# 26#
  251# -> wMaxInt8X16 3# 27#
  252# -> wMaxInt8X16 3# 28#
  253# -> wMaxInt8X16 3# 29#
  254# -> wMaxInt8X16 3# 30#
  255# -> wMaxInt8X16 3# 31#
  _ -> -1#
