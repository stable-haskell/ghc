-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 16/30: shape Word16X16 (shape index 16,
-- 16 lanes, 4 cases). Covers full-corpus global rows 5280-5535
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 5280-5407 and
-- 5408-5535; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 16, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl16 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinWord16X16: local cases 0-127 (global 5280-5407)
-- wMaxWord16X16: local cases 128-255 (global 5408-5535)

bSelAWord16X16 :: Int# -> Int# -> Word#
bSelAWord16X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord16X16 :: Int# -> Int# -> Word#
bSelBWord16X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord16X16 #-}
wMinWord16X16 :: Int# -> Int# -> Int#
wMinWord16X16 c s =
  case unpackWord16X16# (minWord16X16# (packWord16X16# (# wordToWord16# (bSelAWord16X16 c 0#), wordToWord16# (bSelAWord16X16 c 1#), wordToWord16# (bSelAWord16X16 c 2#), wordToWord16# (bSelAWord16X16 c 3#), wordToWord16# (bSelAWord16X16 c 4#), wordToWord16# (bSelAWord16X16 c 5#), wordToWord16# (bSelAWord16X16 c 6#), wordToWord16# (bSelAWord16X16 c 7#), wordToWord16# (bSelAWord16X16 c 8#), wordToWord16# (bSelAWord16X16 c 9#), wordToWord16# (bSelAWord16X16 c 10#), wordToWord16# (bSelAWord16X16 c 11#), wordToWord16# (bSelAWord16X16 c 12#), wordToWord16# (bSelAWord16X16 c 13#), wordToWord16# (bSelAWord16X16 c 14#), wordToWord16# (bSelAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bSelBWord16X16 c 0#), wordToWord16# (bSelBWord16X16 c 1#), wordToWord16# (bSelBWord16X16 c 2#), wordToWord16# (bSelBWord16X16 c 3#), wordToWord16# (bSelBWord16X16 c 4#), wordToWord16# (bSelBWord16X16 c 5#), wordToWord16# (bSelBWord16X16 c 6#), wordToWord16# (bSelBWord16X16 c 7#), wordToWord16# (bSelBWord16X16 c 8#), wordToWord16# (bSelBWord16X16 c 9#), wordToWord16# (bSelBWord16X16 c 10#), wordToWord16# (bSelBWord16X16 c 11#), wordToWord16# (bSelBWord16X16 c 12#), wordToWord16# (bSelBWord16X16 c 13#), wordToWord16# (bSelBWord16X16 c 14#), wordToWord16# (bSelBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord16X16 #-}
wMaxWord16X16 :: Int# -> Int# -> Int#
wMaxWord16X16 c s =
  case unpackWord16X16# (maxWord16X16# (packWord16X16# (# wordToWord16# (bSelAWord16X16 c 0#), wordToWord16# (bSelAWord16X16 c 1#), wordToWord16# (bSelAWord16X16 c 2#), wordToWord16# (bSelAWord16X16 c 3#), wordToWord16# (bSelAWord16X16 c 4#), wordToWord16# (bSelAWord16X16 c 5#), wordToWord16# (bSelAWord16X16 c 6#), wordToWord16# (bSelAWord16X16 c 7#), wordToWord16# (bSelAWord16X16 c 8#), wordToWord16# (bSelAWord16X16 c 9#), wordToWord16# (bSelAWord16X16 c 10#), wordToWord16# (bSelAWord16X16 c 11#), wordToWord16# (bSelAWord16X16 c 12#), wordToWord16# (bSelAWord16X16 c 13#), wordToWord16# (bSelAWord16X16 c 14#), wordToWord16# (bSelAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bSelBWord16X16 c 0#), wordToWord16# (bSelBWord16X16 c 1#), wordToWord16# (bSelBWord16X16 c 2#), wordToWord16# (bSelBWord16X16 c 3#), wordToWord16# (bSelBWord16X16 c 4#), wordToWord16# (bSelBWord16X16 c 5#), wordToWord16# (bSelBWord16X16 c 6#), wordToWord16# (bSelBWord16X16 c 7#), wordToWord16# (bSelBWord16X16 c 8#), wordToWord16# (bSelBWord16X16 c 9#), wordToWord16# (bSelBWord16X16 c 10#), wordToWord16# (bSelBWord16X16 c 11#), wordToWord16# (bSelBWord16X16 c 12#), wordToWord16# (bSelBWord16X16 c 13#), wordToWord16# (bSelBWord16X16 c 14#), wordToWord16# (bSelBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord16X16 0# 0#
  1# -> wMinWord16X16 0# 1#
  2# -> wMinWord16X16 0# 2#
  3# -> wMinWord16X16 0# 3#
  4# -> wMinWord16X16 0# 4#
  5# -> wMinWord16X16 0# 5#
  6# -> wMinWord16X16 0# 6#
  7# -> wMinWord16X16 0# 7#
  8# -> wMinWord16X16 0# 8#
  9# -> wMinWord16X16 0# 9#
  10# -> wMinWord16X16 0# 10#
  11# -> wMinWord16X16 0# 11#
  12# -> wMinWord16X16 0# 12#
  13# -> wMinWord16X16 0# 13#
  14# -> wMinWord16X16 0# 14#
  15# -> wMinWord16X16 0# 15#
  16# -> wMinWord16X16 0# 16#
  17# -> wMinWord16X16 0# 17#
  18# -> wMinWord16X16 0# 18#
  19# -> wMinWord16X16 0# 19#
  20# -> wMinWord16X16 0# 20#
  21# -> wMinWord16X16 0# 21#
  22# -> wMinWord16X16 0# 22#
  23# -> wMinWord16X16 0# 23#
  24# -> wMinWord16X16 0# 24#
  25# -> wMinWord16X16 0# 25#
  26# -> wMinWord16X16 0# 26#
  27# -> wMinWord16X16 0# 27#
  28# -> wMinWord16X16 0# 28#
  29# -> wMinWord16X16 0# 29#
  30# -> wMinWord16X16 0# 30#
  31# -> wMinWord16X16 0# 31#
  32# -> wMinWord16X16 1# 0#
  33# -> wMinWord16X16 1# 1#
  34# -> wMinWord16X16 1# 2#
  35# -> wMinWord16X16 1# 3#
  36# -> wMinWord16X16 1# 4#
  37# -> wMinWord16X16 1# 5#
  38# -> wMinWord16X16 1# 6#
  39# -> wMinWord16X16 1# 7#
  40# -> wMinWord16X16 1# 8#
  41# -> wMinWord16X16 1# 9#
  42# -> wMinWord16X16 1# 10#
  43# -> wMinWord16X16 1# 11#
  44# -> wMinWord16X16 1# 12#
  45# -> wMinWord16X16 1# 13#
  46# -> wMinWord16X16 1# 14#
  47# -> wMinWord16X16 1# 15#
  48# -> wMinWord16X16 1# 16#
  49# -> wMinWord16X16 1# 17#
  50# -> wMinWord16X16 1# 18#
  51# -> wMinWord16X16 1# 19#
  52# -> wMinWord16X16 1# 20#
  53# -> wMinWord16X16 1# 21#
  54# -> wMinWord16X16 1# 22#
  55# -> wMinWord16X16 1# 23#
  56# -> wMinWord16X16 1# 24#
  57# -> wMinWord16X16 1# 25#
  58# -> wMinWord16X16 1# 26#
  59# -> wMinWord16X16 1# 27#
  60# -> wMinWord16X16 1# 28#
  61# -> wMinWord16X16 1# 29#
  62# -> wMinWord16X16 1# 30#
  63# -> wMinWord16X16 1# 31#
  64# -> wMinWord16X16 2# 0#
  65# -> wMinWord16X16 2# 1#
  66# -> wMinWord16X16 2# 2#
  67# -> wMinWord16X16 2# 3#
  68# -> wMinWord16X16 2# 4#
  69# -> wMinWord16X16 2# 5#
  70# -> wMinWord16X16 2# 6#
  71# -> wMinWord16X16 2# 7#
  72# -> wMinWord16X16 2# 8#
  73# -> wMinWord16X16 2# 9#
  74# -> wMinWord16X16 2# 10#
  75# -> wMinWord16X16 2# 11#
  76# -> wMinWord16X16 2# 12#
  77# -> wMinWord16X16 2# 13#
  78# -> wMinWord16X16 2# 14#
  79# -> wMinWord16X16 2# 15#
  80# -> wMinWord16X16 2# 16#
  81# -> wMinWord16X16 2# 17#
  82# -> wMinWord16X16 2# 18#
  83# -> wMinWord16X16 2# 19#
  84# -> wMinWord16X16 2# 20#
  85# -> wMinWord16X16 2# 21#
  86# -> wMinWord16X16 2# 22#
  87# -> wMinWord16X16 2# 23#
  88# -> wMinWord16X16 2# 24#
  89# -> wMinWord16X16 2# 25#
  90# -> wMinWord16X16 2# 26#
  91# -> wMinWord16X16 2# 27#
  92# -> wMinWord16X16 2# 28#
  93# -> wMinWord16X16 2# 29#
  94# -> wMinWord16X16 2# 30#
  95# -> wMinWord16X16 2# 31#
  96# -> wMinWord16X16 3# 0#
  97# -> wMinWord16X16 3# 1#
  98# -> wMinWord16X16 3# 2#
  99# -> wMinWord16X16 3# 3#
  100# -> wMinWord16X16 3# 4#
  101# -> wMinWord16X16 3# 5#
  102# -> wMinWord16X16 3# 6#
  103# -> wMinWord16X16 3# 7#
  104# -> wMinWord16X16 3# 8#
  105# -> wMinWord16X16 3# 9#
  106# -> wMinWord16X16 3# 10#
  107# -> wMinWord16X16 3# 11#
  108# -> wMinWord16X16 3# 12#
  109# -> wMinWord16X16 3# 13#
  110# -> wMinWord16X16 3# 14#
  111# -> wMinWord16X16 3# 15#
  112# -> wMinWord16X16 3# 16#
  113# -> wMinWord16X16 3# 17#
  114# -> wMinWord16X16 3# 18#
  115# -> wMinWord16X16 3# 19#
  116# -> wMinWord16X16 3# 20#
  117# -> wMinWord16X16 3# 21#
  118# -> wMinWord16X16 3# 22#
  119# -> wMinWord16X16 3# 23#
  120# -> wMinWord16X16 3# 24#
  121# -> wMinWord16X16 3# 25#
  122# -> wMinWord16X16 3# 26#
  123# -> wMinWord16X16 3# 27#
  124# -> wMinWord16X16 3# 28#
  125# -> wMinWord16X16 3# 29#
  126# -> wMinWord16X16 3# 30#
  127# -> wMinWord16X16 3# 31#
  128# -> wMaxWord16X16 0# 0#
  129# -> wMaxWord16X16 0# 1#
  130# -> wMaxWord16X16 0# 2#
  131# -> wMaxWord16X16 0# 3#
  132# -> wMaxWord16X16 0# 4#
  133# -> wMaxWord16X16 0# 5#
  134# -> wMaxWord16X16 0# 6#
  135# -> wMaxWord16X16 0# 7#
  136# -> wMaxWord16X16 0# 8#
  137# -> wMaxWord16X16 0# 9#
  138# -> wMaxWord16X16 0# 10#
  139# -> wMaxWord16X16 0# 11#
  140# -> wMaxWord16X16 0# 12#
  141# -> wMaxWord16X16 0# 13#
  142# -> wMaxWord16X16 0# 14#
  143# -> wMaxWord16X16 0# 15#
  144# -> wMaxWord16X16 0# 16#
  145# -> wMaxWord16X16 0# 17#
  146# -> wMaxWord16X16 0# 18#
  147# -> wMaxWord16X16 0# 19#
  148# -> wMaxWord16X16 0# 20#
  149# -> wMaxWord16X16 0# 21#
  150# -> wMaxWord16X16 0# 22#
  151# -> wMaxWord16X16 0# 23#
  152# -> wMaxWord16X16 0# 24#
  153# -> wMaxWord16X16 0# 25#
  154# -> wMaxWord16X16 0# 26#
  155# -> wMaxWord16X16 0# 27#
  156# -> wMaxWord16X16 0# 28#
  157# -> wMaxWord16X16 0# 29#
  158# -> wMaxWord16X16 0# 30#
  159# -> wMaxWord16X16 0# 31#
  160# -> wMaxWord16X16 1# 0#
  161# -> wMaxWord16X16 1# 1#
  162# -> wMaxWord16X16 1# 2#
  163# -> wMaxWord16X16 1# 3#
  164# -> wMaxWord16X16 1# 4#
  165# -> wMaxWord16X16 1# 5#
  166# -> wMaxWord16X16 1# 6#
  167# -> wMaxWord16X16 1# 7#
  168# -> wMaxWord16X16 1# 8#
  169# -> wMaxWord16X16 1# 9#
  170# -> wMaxWord16X16 1# 10#
  171# -> wMaxWord16X16 1# 11#
  172# -> wMaxWord16X16 1# 12#
  173# -> wMaxWord16X16 1# 13#
  174# -> wMaxWord16X16 1# 14#
  175# -> wMaxWord16X16 1# 15#
  176# -> wMaxWord16X16 1# 16#
  177# -> wMaxWord16X16 1# 17#
  178# -> wMaxWord16X16 1# 18#
  179# -> wMaxWord16X16 1# 19#
  180# -> wMaxWord16X16 1# 20#
  181# -> wMaxWord16X16 1# 21#
  182# -> wMaxWord16X16 1# 22#
  183# -> wMaxWord16X16 1# 23#
  184# -> wMaxWord16X16 1# 24#
  185# -> wMaxWord16X16 1# 25#
  186# -> wMaxWord16X16 1# 26#
  187# -> wMaxWord16X16 1# 27#
  188# -> wMaxWord16X16 1# 28#
  189# -> wMaxWord16X16 1# 29#
  190# -> wMaxWord16X16 1# 30#
  191# -> wMaxWord16X16 1# 31#
  192# -> wMaxWord16X16 2# 0#
  193# -> wMaxWord16X16 2# 1#
  194# -> wMaxWord16X16 2# 2#
  195# -> wMaxWord16X16 2# 3#
  196# -> wMaxWord16X16 2# 4#
  197# -> wMaxWord16X16 2# 5#
  198# -> wMaxWord16X16 2# 6#
  199# -> wMaxWord16X16 2# 7#
  200# -> wMaxWord16X16 2# 8#
  201# -> wMaxWord16X16 2# 9#
  202# -> wMaxWord16X16 2# 10#
  203# -> wMaxWord16X16 2# 11#
  204# -> wMaxWord16X16 2# 12#
  205# -> wMaxWord16X16 2# 13#
  206# -> wMaxWord16X16 2# 14#
  207# -> wMaxWord16X16 2# 15#
  208# -> wMaxWord16X16 2# 16#
  209# -> wMaxWord16X16 2# 17#
  210# -> wMaxWord16X16 2# 18#
  211# -> wMaxWord16X16 2# 19#
  212# -> wMaxWord16X16 2# 20#
  213# -> wMaxWord16X16 2# 21#
  214# -> wMaxWord16X16 2# 22#
  215# -> wMaxWord16X16 2# 23#
  216# -> wMaxWord16X16 2# 24#
  217# -> wMaxWord16X16 2# 25#
  218# -> wMaxWord16X16 2# 26#
  219# -> wMaxWord16X16 2# 27#
  220# -> wMaxWord16X16 2# 28#
  221# -> wMaxWord16X16 2# 29#
  222# -> wMaxWord16X16 2# 30#
  223# -> wMaxWord16X16 2# 31#
  224# -> wMaxWord16X16 3# 0#
  225# -> wMaxWord16X16 3# 1#
  226# -> wMaxWord16X16 3# 2#
  227# -> wMaxWord16X16 3# 3#
  228# -> wMaxWord16X16 3# 4#
  229# -> wMaxWord16X16 3# 5#
  230# -> wMaxWord16X16 3# 6#
  231# -> wMaxWord16X16 3# 7#
  232# -> wMaxWord16X16 3# 8#
  233# -> wMaxWord16X16 3# 9#
  234# -> wMaxWord16X16 3# 10#
  235# -> wMaxWord16X16 3# 11#
  236# -> wMaxWord16X16 3# 12#
  237# -> wMaxWord16X16 3# 13#
  238# -> wMaxWord16X16 3# 14#
  239# -> wMaxWord16X16 3# 15#
  240# -> wMaxWord16X16 3# 16#
  241# -> wMaxWord16X16 3# 17#
  242# -> wMaxWord16X16 3# 18#
  243# -> wMaxWord16X16 3# 19#
  244# -> wMaxWord16X16 3# 20#
  245# -> wMaxWord16X16 3# 21#
  246# -> wMaxWord16X16 3# 22#
  247# -> wMaxWord16X16 3# 23#
  248# -> wMaxWord16X16 3# 24#
  249# -> wMaxWord16X16 3# 25#
  250# -> wMaxWord16X16 3# 26#
  251# -> wMaxWord16X16 3# 27#
  252# -> wMaxWord16X16 3# 28#
  253# -> wMaxWord16X16 3# 29#
  254# -> wMaxWord16X16 3# 30#
  255# -> wMaxWord16X16 3# 31#
  _ -> -1#
