-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 20/30: shape Word32X16 (shape index 20,
-- 16 lanes, 4 cases). Covers full-corpus global rows 6240-6495
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 6240-6367 and
-- 6368-6495; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 20, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl20 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinWord32X16: local cases 0-127 (global 6240-6367)
-- wMaxWord32X16: local cases 128-255 (global 6368-6495)

bSelAWord32X16 :: Int# -> Int# -> Word#
bSelAWord32X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X16 :: Int# -> Int# -> Word#
bSelBWord32X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord32X16 #-}
wMinWord32X16 :: Int# -> Int# -> Int#
wMinWord32X16 c s =
  case unpackWord32X16# (minWord32X16# (packWord32X16# (# wordToWord32# (bSelAWord32X16 c 0#), wordToWord32# (bSelAWord32X16 c 1#), wordToWord32# (bSelAWord32X16 c 2#), wordToWord32# (bSelAWord32X16 c 3#), wordToWord32# (bSelAWord32X16 c 4#), wordToWord32# (bSelAWord32X16 c 5#), wordToWord32# (bSelAWord32X16 c 6#), wordToWord32# (bSelAWord32X16 c 7#), wordToWord32# (bSelAWord32X16 c 8#), wordToWord32# (bSelAWord32X16 c 9#), wordToWord32# (bSelAWord32X16 c 10#), wordToWord32# (bSelAWord32X16 c 11#), wordToWord32# (bSelAWord32X16 c 12#), wordToWord32# (bSelAWord32X16 c 13#), wordToWord32# (bSelAWord32X16 c 14#), wordToWord32# (bSelAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bSelBWord32X16 c 0#), wordToWord32# (bSelBWord32X16 c 1#), wordToWord32# (bSelBWord32X16 c 2#), wordToWord32# (bSelBWord32X16 c 3#), wordToWord32# (bSelBWord32X16 c 4#), wordToWord32# (bSelBWord32X16 c 5#), wordToWord32# (bSelBWord32X16 c 6#), wordToWord32# (bSelBWord32X16 c 7#), wordToWord32# (bSelBWord32X16 c 8#), wordToWord32# (bSelBWord32X16 c 9#), wordToWord32# (bSelBWord32X16 c 10#), wordToWord32# (bSelBWord32X16 c 11#), wordToWord32# (bSelBWord32X16 c 12#), wordToWord32# (bSelBWord32X16 c 13#), wordToWord32# (bSelBWord32X16 c 14#), wordToWord32# (bSelBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word32ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word32ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word32ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word32ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word32ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word32ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word32ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word32ToWord# a15)
        31# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord32X16 #-}
wMaxWord32X16 :: Int# -> Int# -> Int#
wMaxWord32X16 c s =
  case unpackWord32X16# (maxWord32X16# (packWord32X16# (# wordToWord32# (bSelAWord32X16 c 0#), wordToWord32# (bSelAWord32X16 c 1#), wordToWord32# (bSelAWord32X16 c 2#), wordToWord32# (bSelAWord32X16 c 3#), wordToWord32# (bSelAWord32X16 c 4#), wordToWord32# (bSelAWord32X16 c 5#), wordToWord32# (bSelAWord32X16 c 6#), wordToWord32# (bSelAWord32X16 c 7#), wordToWord32# (bSelAWord32X16 c 8#), wordToWord32# (bSelAWord32X16 c 9#), wordToWord32# (bSelAWord32X16 c 10#), wordToWord32# (bSelAWord32X16 c 11#), wordToWord32# (bSelAWord32X16 c 12#), wordToWord32# (bSelAWord32X16 c 13#), wordToWord32# (bSelAWord32X16 c 14#), wordToWord32# (bSelAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bSelBWord32X16 c 0#), wordToWord32# (bSelBWord32X16 c 1#), wordToWord32# (bSelBWord32X16 c 2#), wordToWord32# (bSelBWord32X16 c 3#), wordToWord32# (bSelBWord32X16 c 4#), wordToWord32# (bSelBWord32X16 c 5#), wordToWord32# (bSelBWord32X16 c 6#), wordToWord32# (bSelBWord32X16 c 7#), wordToWord32# (bSelBWord32X16 c 8#), wordToWord32# (bSelBWord32X16 c 9#), wordToWord32# (bSelBWord32X16 c 10#), wordToWord32# (bSelBWord32X16 c 11#), wordToWord32# (bSelBWord32X16 c 12#), wordToWord32# (bSelBWord32X16 c 13#), wordToWord32# (bSelBWord32X16 c 14#), wordToWord32# (bSelBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word32ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word32ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word32ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word32ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word32ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word32ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word32ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word32ToWord# a15)
        31# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord32X16 0# 0#
  1# -> wMinWord32X16 0# 1#
  2# -> wMinWord32X16 0# 2#
  3# -> wMinWord32X16 0# 3#
  4# -> wMinWord32X16 0# 4#
  5# -> wMinWord32X16 0# 5#
  6# -> wMinWord32X16 0# 6#
  7# -> wMinWord32X16 0# 7#
  8# -> wMinWord32X16 0# 8#
  9# -> wMinWord32X16 0# 9#
  10# -> wMinWord32X16 0# 10#
  11# -> wMinWord32X16 0# 11#
  12# -> wMinWord32X16 0# 12#
  13# -> wMinWord32X16 0# 13#
  14# -> wMinWord32X16 0# 14#
  15# -> wMinWord32X16 0# 15#
  16# -> wMinWord32X16 0# 16#
  17# -> wMinWord32X16 0# 17#
  18# -> wMinWord32X16 0# 18#
  19# -> wMinWord32X16 0# 19#
  20# -> wMinWord32X16 0# 20#
  21# -> wMinWord32X16 0# 21#
  22# -> wMinWord32X16 0# 22#
  23# -> wMinWord32X16 0# 23#
  24# -> wMinWord32X16 0# 24#
  25# -> wMinWord32X16 0# 25#
  26# -> wMinWord32X16 0# 26#
  27# -> wMinWord32X16 0# 27#
  28# -> wMinWord32X16 0# 28#
  29# -> wMinWord32X16 0# 29#
  30# -> wMinWord32X16 0# 30#
  31# -> wMinWord32X16 0# 31#
  32# -> wMinWord32X16 1# 0#
  33# -> wMinWord32X16 1# 1#
  34# -> wMinWord32X16 1# 2#
  35# -> wMinWord32X16 1# 3#
  36# -> wMinWord32X16 1# 4#
  37# -> wMinWord32X16 1# 5#
  38# -> wMinWord32X16 1# 6#
  39# -> wMinWord32X16 1# 7#
  40# -> wMinWord32X16 1# 8#
  41# -> wMinWord32X16 1# 9#
  42# -> wMinWord32X16 1# 10#
  43# -> wMinWord32X16 1# 11#
  44# -> wMinWord32X16 1# 12#
  45# -> wMinWord32X16 1# 13#
  46# -> wMinWord32X16 1# 14#
  47# -> wMinWord32X16 1# 15#
  48# -> wMinWord32X16 1# 16#
  49# -> wMinWord32X16 1# 17#
  50# -> wMinWord32X16 1# 18#
  51# -> wMinWord32X16 1# 19#
  52# -> wMinWord32X16 1# 20#
  53# -> wMinWord32X16 1# 21#
  54# -> wMinWord32X16 1# 22#
  55# -> wMinWord32X16 1# 23#
  56# -> wMinWord32X16 1# 24#
  57# -> wMinWord32X16 1# 25#
  58# -> wMinWord32X16 1# 26#
  59# -> wMinWord32X16 1# 27#
  60# -> wMinWord32X16 1# 28#
  61# -> wMinWord32X16 1# 29#
  62# -> wMinWord32X16 1# 30#
  63# -> wMinWord32X16 1# 31#
  64# -> wMinWord32X16 2# 0#
  65# -> wMinWord32X16 2# 1#
  66# -> wMinWord32X16 2# 2#
  67# -> wMinWord32X16 2# 3#
  68# -> wMinWord32X16 2# 4#
  69# -> wMinWord32X16 2# 5#
  70# -> wMinWord32X16 2# 6#
  71# -> wMinWord32X16 2# 7#
  72# -> wMinWord32X16 2# 8#
  73# -> wMinWord32X16 2# 9#
  74# -> wMinWord32X16 2# 10#
  75# -> wMinWord32X16 2# 11#
  76# -> wMinWord32X16 2# 12#
  77# -> wMinWord32X16 2# 13#
  78# -> wMinWord32X16 2# 14#
  79# -> wMinWord32X16 2# 15#
  80# -> wMinWord32X16 2# 16#
  81# -> wMinWord32X16 2# 17#
  82# -> wMinWord32X16 2# 18#
  83# -> wMinWord32X16 2# 19#
  84# -> wMinWord32X16 2# 20#
  85# -> wMinWord32X16 2# 21#
  86# -> wMinWord32X16 2# 22#
  87# -> wMinWord32X16 2# 23#
  88# -> wMinWord32X16 2# 24#
  89# -> wMinWord32X16 2# 25#
  90# -> wMinWord32X16 2# 26#
  91# -> wMinWord32X16 2# 27#
  92# -> wMinWord32X16 2# 28#
  93# -> wMinWord32X16 2# 29#
  94# -> wMinWord32X16 2# 30#
  95# -> wMinWord32X16 2# 31#
  96# -> wMinWord32X16 3# 0#
  97# -> wMinWord32X16 3# 1#
  98# -> wMinWord32X16 3# 2#
  99# -> wMinWord32X16 3# 3#
  100# -> wMinWord32X16 3# 4#
  101# -> wMinWord32X16 3# 5#
  102# -> wMinWord32X16 3# 6#
  103# -> wMinWord32X16 3# 7#
  104# -> wMinWord32X16 3# 8#
  105# -> wMinWord32X16 3# 9#
  106# -> wMinWord32X16 3# 10#
  107# -> wMinWord32X16 3# 11#
  108# -> wMinWord32X16 3# 12#
  109# -> wMinWord32X16 3# 13#
  110# -> wMinWord32X16 3# 14#
  111# -> wMinWord32X16 3# 15#
  112# -> wMinWord32X16 3# 16#
  113# -> wMinWord32X16 3# 17#
  114# -> wMinWord32X16 3# 18#
  115# -> wMinWord32X16 3# 19#
  116# -> wMinWord32X16 3# 20#
  117# -> wMinWord32X16 3# 21#
  118# -> wMinWord32X16 3# 22#
  119# -> wMinWord32X16 3# 23#
  120# -> wMinWord32X16 3# 24#
  121# -> wMinWord32X16 3# 25#
  122# -> wMinWord32X16 3# 26#
  123# -> wMinWord32X16 3# 27#
  124# -> wMinWord32X16 3# 28#
  125# -> wMinWord32X16 3# 29#
  126# -> wMinWord32X16 3# 30#
  127# -> wMinWord32X16 3# 31#
  128# -> wMaxWord32X16 0# 0#
  129# -> wMaxWord32X16 0# 1#
  130# -> wMaxWord32X16 0# 2#
  131# -> wMaxWord32X16 0# 3#
  132# -> wMaxWord32X16 0# 4#
  133# -> wMaxWord32X16 0# 5#
  134# -> wMaxWord32X16 0# 6#
  135# -> wMaxWord32X16 0# 7#
  136# -> wMaxWord32X16 0# 8#
  137# -> wMaxWord32X16 0# 9#
  138# -> wMaxWord32X16 0# 10#
  139# -> wMaxWord32X16 0# 11#
  140# -> wMaxWord32X16 0# 12#
  141# -> wMaxWord32X16 0# 13#
  142# -> wMaxWord32X16 0# 14#
  143# -> wMaxWord32X16 0# 15#
  144# -> wMaxWord32X16 0# 16#
  145# -> wMaxWord32X16 0# 17#
  146# -> wMaxWord32X16 0# 18#
  147# -> wMaxWord32X16 0# 19#
  148# -> wMaxWord32X16 0# 20#
  149# -> wMaxWord32X16 0# 21#
  150# -> wMaxWord32X16 0# 22#
  151# -> wMaxWord32X16 0# 23#
  152# -> wMaxWord32X16 0# 24#
  153# -> wMaxWord32X16 0# 25#
  154# -> wMaxWord32X16 0# 26#
  155# -> wMaxWord32X16 0# 27#
  156# -> wMaxWord32X16 0# 28#
  157# -> wMaxWord32X16 0# 29#
  158# -> wMaxWord32X16 0# 30#
  159# -> wMaxWord32X16 0# 31#
  160# -> wMaxWord32X16 1# 0#
  161# -> wMaxWord32X16 1# 1#
  162# -> wMaxWord32X16 1# 2#
  163# -> wMaxWord32X16 1# 3#
  164# -> wMaxWord32X16 1# 4#
  165# -> wMaxWord32X16 1# 5#
  166# -> wMaxWord32X16 1# 6#
  167# -> wMaxWord32X16 1# 7#
  168# -> wMaxWord32X16 1# 8#
  169# -> wMaxWord32X16 1# 9#
  170# -> wMaxWord32X16 1# 10#
  171# -> wMaxWord32X16 1# 11#
  172# -> wMaxWord32X16 1# 12#
  173# -> wMaxWord32X16 1# 13#
  174# -> wMaxWord32X16 1# 14#
  175# -> wMaxWord32X16 1# 15#
  176# -> wMaxWord32X16 1# 16#
  177# -> wMaxWord32X16 1# 17#
  178# -> wMaxWord32X16 1# 18#
  179# -> wMaxWord32X16 1# 19#
  180# -> wMaxWord32X16 1# 20#
  181# -> wMaxWord32X16 1# 21#
  182# -> wMaxWord32X16 1# 22#
  183# -> wMaxWord32X16 1# 23#
  184# -> wMaxWord32X16 1# 24#
  185# -> wMaxWord32X16 1# 25#
  186# -> wMaxWord32X16 1# 26#
  187# -> wMaxWord32X16 1# 27#
  188# -> wMaxWord32X16 1# 28#
  189# -> wMaxWord32X16 1# 29#
  190# -> wMaxWord32X16 1# 30#
  191# -> wMaxWord32X16 1# 31#
  192# -> wMaxWord32X16 2# 0#
  193# -> wMaxWord32X16 2# 1#
  194# -> wMaxWord32X16 2# 2#
  195# -> wMaxWord32X16 2# 3#
  196# -> wMaxWord32X16 2# 4#
  197# -> wMaxWord32X16 2# 5#
  198# -> wMaxWord32X16 2# 6#
  199# -> wMaxWord32X16 2# 7#
  200# -> wMaxWord32X16 2# 8#
  201# -> wMaxWord32X16 2# 9#
  202# -> wMaxWord32X16 2# 10#
  203# -> wMaxWord32X16 2# 11#
  204# -> wMaxWord32X16 2# 12#
  205# -> wMaxWord32X16 2# 13#
  206# -> wMaxWord32X16 2# 14#
  207# -> wMaxWord32X16 2# 15#
  208# -> wMaxWord32X16 2# 16#
  209# -> wMaxWord32X16 2# 17#
  210# -> wMaxWord32X16 2# 18#
  211# -> wMaxWord32X16 2# 19#
  212# -> wMaxWord32X16 2# 20#
  213# -> wMaxWord32X16 2# 21#
  214# -> wMaxWord32X16 2# 22#
  215# -> wMaxWord32X16 2# 23#
  216# -> wMaxWord32X16 2# 24#
  217# -> wMaxWord32X16 2# 25#
  218# -> wMaxWord32X16 2# 26#
  219# -> wMaxWord32X16 2# 27#
  220# -> wMaxWord32X16 2# 28#
  221# -> wMaxWord32X16 2# 29#
  222# -> wMaxWord32X16 2# 30#
  223# -> wMaxWord32X16 2# 31#
  224# -> wMaxWord32X16 3# 0#
  225# -> wMaxWord32X16 3# 1#
  226# -> wMaxWord32X16 3# 2#
  227# -> wMaxWord32X16 3# 3#
  228# -> wMaxWord32X16 3# 4#
  229# -> wMaxWord32X16 3# 5#
  230# -> wMaxWord32X16 3# 6#
  231# -> wMaxWord32X16 3# 7#
  232# -> wMaxWord32X16 3# 8#
  233# -> wMaxWord32X16 3# 9#
  234# -> wMaxWord32X16 3# 10#
  235# -> wMaxWord32X16 3# 11#
  236# -> wMaxWord32X16 3# 12#
  237# -> wMaxWord32X16 3# 13#
  238# -> wMaxWord32X16 3# 14#
  239# -> wMaxWord32X16 3# 15#
  240# -> wMaxWord32X16 3# 16#
  241# -> wMaxWord32X16 3# 17#
  242# -> wMaxWord32X16 3# 18#
  243# -> wMaxWord32X16 3# 19#
  244# -> wMaxWord32X16 3# 20#
  245# -> wMaxWord32X16 3# 21#
  246# -> wMaxWord32X16 3# 22#
  247# -> wMaxWord32X16 3# 23#
  248# -> wMaxWord32X16 3# 24#
  249# -> wMaxWord32X16 3# 25#
  250# -> wMaxWord32X16 3# 26#
  251# -> wMaxWord32X16 3# 27#
  252# -> wMaxWord32X16 3# 28#
  253# -> wMaxWord32X16 3# 29#
  254# -> wMaxWord32X16 3# 30#
  255# -> wMaxWord32X16 3# 31#
  _ -> -1#
