-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 12/30: shape Word8X16 (shape index 12,
-- 16 lanes, 4 cases). Covers full-corpus global rows 3360-3615
-- (256 vector rows: local 0-255 select min then max exactly as the
-- committed full entry arms for global 3360-3487 and
-- 3488-3615; local 256 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 12, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl12 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 256

-- wMinWord8X16: local cases 0-127 (global 3360-3487)
-- wMaxWord8X16: local cases 128-255 (global 3488-3615)

bSelAWord8X16 :: Int# -> Int# -> Word#
bSelAWord8X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X16 :: Int# -> Int# -> Word#
bSelBWord8X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord8X16 #-}
wMinWord8X16 :: Int# -> Int# -> Int#
wMinWord8X16 c s =
  case unpackWord8X16# (minWord8X16# (packWord8X16# (# wordToWord8# (bSelAWord8X16 c 0#), wordToWord8# (bSelAWord8X16 c 1#), wordToWord8# (bSelAWord8X16 c 2#), wordToWord8# (bSelAWord8X16 c 3#), wordToWord8# (bSelAWord8X16 c 4#), wordToWord8# (bSelAWord8X16 c 5#), wordToWord8# (bSelAWord8X16 c 6#), wordToWord8# (bSelAWord8X16 c 7#), wordToWord8# (bSelAWord8X16 c 8#), wordToWord8# (bSelAWord8X16 c 9#), wordToWord8# (bSelAWord8X16 c 10#), wordToWord8# (bSelAWord8X16 c 11#), wordToWord8# (bSelAWord8X16 c 12#), wordToWord8# (bSelAWord8X16 c 13#), wordToWord8# (bSelAWord8X16 c 14#), wordToWord8# (bSelAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bSelBWord8X16 c 0#), wordToWord8# (bSelBWord8X16 c 1#), wordToWord8# (bSelBWord8X16 c 2#), wordToWord8# (bSelBWord8X16 c 3#), wordToWord8# (bSelBWord8X16 c 4#), wordToWord8# (bSelBWord8X16 c 5#), wordToWord8# (bSelBWord8X16 c 6#), wordToWord8# (bSelBWord8X16 c 7#), wordToWord8# (bSelBWord8X16 c 8#), wordToWord8# (bSelBWord8X16 c 9#), wordToWord8# (bSelBWord8X16 c 10#), wordToWord8# (bSelBWord8X16 c 11#), wordToWord8# (bSelBWord8X16 c 12#), wordToWord8# (bSelBWord8X16 c 13#), wordToWord8# (bSelBWord8X16 c 14#), wordToWord8# (bSelBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord8X16 #-}
wMaxWord8X16 :: Int# -> Int# -> Int#
wMaxWord8X16 c s =
  case unpackWord8X16# (maxWord8X16# (packWord8X16# (# wordToWord8# (bSelAWord8X16 c 0#), wordToWord8# (bSelAWord8X16 c 1#), wordToWord8# (bSelAWord8X16 c 2#), wordToWord8# (bSelAWord8X16 c 3#), wordToWord8# (bSelAWord8X16 c 4#), wordToWord8# (bSelAWord8X16 c 5#), wordToWord8# (bSelAWord8X16 c 6#), wordToWord8# (bSelAWord8X16 c 7#), wordToWord8# (bSelAWord8X16 c 8#), wordToWord8# (bSelAWord8X16 c 9#), wordToWord8# (bSelAWord8X16 c 10#), wordToWord8# (bSelAWord8X16 c 11#), wordToWord8# (bSelAWord8X16 c 12#), wordToWord8# (bSelAWord8X16 c 13#), wordToWord8# (bSelAWord8X16 c 14#), wordToWord8# (bSelAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bSelBWord8X16 c 0#), wordToWord8# (bSelBWord8X16 c 1#), wordToWord8# (bSelBWord8X16 c 2#), wordToWord8# (bSelBWord8X16 c 3#), wordToWord8# (bSelBWord8X16 c 4#), wordToWord8# (bSelBWord8X16 c 5#), wordToWord8# (bSelBWord8X16 c 6#), wordToWord8# (bSelBWord8X16 c 7#), wordToWord8# (bSelBWord8X16 c 8#), wordToWord8# (bSelBWord8X16 c 9#), wordToWord8# (bSelBWord8X16 c 10#), wordToWord8# (bSelBWord8X16 c 11#), wordToWord8# (bSelBWord8X16 c 12#), wordToWord8# (bSelBWord8X16 c 13#), wordToWord8# (bSelBWord8X16 c 14#), wordToWord8# (bSelBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord8X16 0# 0#
  1# -> wMinWord8X16 0# 1#
  2# -> wMinWord8X16 0# 2#
  3# -> wMinWord8X16 0# 3#
  4# -> wMinWord8X16 0# 4#
  5# -> wMinWord8X16 0# 5#
  6# -> wMinWord8X16 0# 6#
  7# -> wMinWord8X16 0# 7#
  8# -> wMinWord8X16 0# 8#
  9# -> wMinWord8X16 0# 9#
  10# -> wMinWord8X16 0# 10#
  11# -> wMinWord8X16 0# 11#
  12# -> wMinWord8X16 0# 12#
  13# -> wMinWord8X16 0# 13#
  14# -> wMinWord8X16 0# 14#
  15# -> wMinWord8X16 0# 15#
  16# -> wMinWord8X16 0# 16#
  17# -> wMinWord8X16 0# 17#
  18# -> wMinWord8X16 0# 18#
  19# -> wMinWord8X16 0# 19#
  20# -> wMinWord8X16 0# 20#
  21# -> wMinWord8X16 0# 21#
  22# -> wMinWord8X16 0# 22#
  23# -> wMinWord8X16 0# 23#
  24# -> wMinWord8X16 0# 24#
  25# -> wMinWord8X16 0# 25#
  26# -> wMinWord8X16 0# 26#
  27# -> wMinWord8X16 0# 27#
  28# -> wMinWord8X16 0# 28#
  29# -> wMinWord8X16 0# 29#
  30# -> wMinWord8X16 0# 30#
  31# -> wMinWord8X16 0# 31#
  32# -> wMinWord8X16 1# 0#
  33# -> wMinWord8X16 1# 1#
  34# -> wMinWord8X16 1# 2#
  35# -> wMinWord8X16 1# 3#
  36# -> wMinWord8X16 1# 4#
  37# -> wMinWord8X16 1# 5#
  38# -> wMinWord8X16 1# 6#
  39# -> wMinWord8X16 1# 7#
  40# -> wMinWord8X16 1# 8#
  41# -> wMinWord8X16 1# 9#
  42# -> wMinWord8X16 1# 10#
  43# -> wMinWord8X16 1# 11#
  44# -> wMinWord8X16 1# 12#
  45# -> wMinWord8X16 1# 13#
  46# -> wMinWord8X16 1# 14#
  47# -> wMinWord8X16 1# 15#
  48# -> wMinWord8X16 1# 16#
  49# -> wMinWord8X16 1# 17#
  50# -> wMinWord8X16 1# 18#
  51# -> wMinWord8X16 1# 19#
  52# -> wMinWord8X16 1# 20#
  53# -> wMinWord8X16 1# 21#
  54# -> wMinWord8X16 1# 22#
  55# -> wMinWord8X16 1# 23#
  56# -> wMinWord8X16 1# 24#
  57# -> wMinWord8X16 1# 25#
  58# -> wMinWord8X16 1# 26#
  59# -> wMinWord8X16 1# 27#
  60# -> wMinWord8X16 1# 28#
  61# -> wMinWord8X16 1# 29#
  62# -> wMinWord8X16 1# 30#
  63# -> wMinWord8X16 1# 31#
  64# -> wMinWord8X16 2# 0#
  65# -> wMinWord8X16 2# 1#
  66# -> wMinWord8X16 2# 2#
  67# -> wMinWord8X16 2# 3#
  68# -> wMinWord8X16 2# 4#
  69# -> wMinWord8X16 2# 5#
  70# -> wMinWord8X16 2# 6#
  71# -> wMinWord8X16 2# 7#
  72# -> wMinWord8X16 2# 8#
  73# -> wMinWord8X16 2# 9#
  74# -> wMinWord8X16 2# 10#
  75# -> wMinWord8X16 2# 11#
  76# -> wMinWord8X16 2# 12#
  77# -> wMinWord8X16 2# 13#
  78# -> wMinWord8X16 2# 14#
  79# -> wMinWord8X16 2# 15#
  80# -> wMinWord8X16 2# 16#
  81# -> wMinWord8X16 2# 17#
  82# -> wMinWord8X16 2# 18#
  83# -> wMinWord8X16 2# 19#
  84# -> wMinWord8X16 2# 20#
  85# -> wMinWord8X16 2# 21#
  86# -> wMinWord8X16 2# 22#
  87# -> wMinWord8X16 2# 23#
  88# -> wMinWord8X16 2# 24#
  89# -> wMinWord8X16 2# 25#
  90# -> wMinWord8X16 2# 26#
  91# -> wMinWord8X16 2# 27#
  92# -> wMinWord8X16 2# 28#
  93# -> wMinWord8X16 2# 29#
  94# -> wMinWord8X16 2# 30#
  95# -> wMinWord8X16 2# 31#
  96# -> wMinWord8X16 3# 0#
  97# -> wMinWord8X16 3# 1#
  98# -> wMinWord8X16 3# 2#
  99# -> wMinWord8X16 3# 3#
  100# -> wMinWord8X16 3# 4#
  101# -> wMinWord8X16 3# 5#
  102# -> wMinWord8X16 3# 6#
  103# -> wMinWord8X16 3# 7#
  104# -> wMinWord8X16 3# 8#
  105# -> wMinWord8X16 3# 9#
  106# -> wMinWord8X16 3# 10#
  107# -> wMinWord8X16 3# 11#
  108# -> wMinWord8X16 3# 12#
  109# -> wMinWord8X16 3# 13#
  110# -> wMinWord8X16 3# 14#
  111# -> wMinWord8X16 3# 15#
  112# -> wMinWord8X16 3# 16#
  113# -> wMinWord8X16 3# 17#
  114# -> wMinWord8X16 3# 18#
  115# -> wMinWord8X16 3# 19#
  116# -> wMinWord8X16 3# 20#
  117# -> wMinWord8X16 3# 21#
  118# -> wMinWord8X16 3# 22#
  119# -> wMinWord8X16 3# 23#
  120# -> wMinWord8X16 3# 24#
  121# -> wMinWord8X16 3# 25#
  122# -> wMinWord8X16 3# 26#
  123# -> wMinWord8X16 3# 27#
  124# -> wMinWord8X16 3# 28#
  125# -> wMinWord8X16 3# 29#
  126# -> wMinWord8X16 3# 30#
  127# -> wMinWord8X16 3# 31#
  128# -> wMaxWord8X16 0# 0#
  129# -> wMaxWord8X16 0# 1#
  130# -> wMaxWord8X16 0# 2#
  131# -> wMaxWord8X16 0# 3#
  132# -> wMaxWord8X16 0# 4#
  133# -> wMaxWord8X16 0# 5#
  134# -> wMaxWord8X16 0# 6#
  135# -> wMaxWord8X16 0# 7#
  136# -> wMaxWord8X16 0# 8#
  137# -> wMaxWord8X16 0# 9#
  138# -> wMaxWord8X16 0# 10#
  139# -> wMaxWord8X16 0# 11#
  140# -> wMaxWord8X16 0# 12#
  141# -> wMaxWord8X16 0# 13#
  142# -> wMaxWord8X16 0# 14#
  143# -> wMaxWord8X16 0# 15#
  144# -> wMaxWord8X16 0# 16#
  145# -> wMaxWord8X16 0# 17#
  146# -> wMaxWord8X16 0# 18#
  147# -> wMaxWord8X16 0# 19#
  148# -> wMaxWord8X16 0# 20#
  149# -> wMaxWord8X16 0# 21#
  150# -> wMaxWord8X16 0# 22#
  151# -> wMaxWord8X16 0# 23#
  152# -> wMaxWord8X16 0# 24#
  153# -> wMaxWord8X16 0# 25#
  154# -> wMaxWord8X16 0# 26#
  155# -> wMaxWord8X16 0# 27#
  156# -> wMaxWord8X16 0# 28#
  157# -> wMaxWord8X16 0# 29#
  158# -> wMaxWord8X16 0# 30#
  159# -> wMaxWord8X16 0# 31#
  160# -> wMaxWord8X16 1# 0#
  161# -> wMaxWord8X16 1# 1#
  162# -> wMaxWord8X16 1# 2#
  163# -> wMaxWord8X16 1# 3#
  164# -> wMaxWord8X16 1# 4#
  165# -> wMaxWord8X16 1# 5#
  166# -> wMaxWord8X16 1# 6#
  167# -> wMaxWord8X16 1# 7#
  168# -> wMaxWord8X16 1# 8#
  169# -> wMaxWord8X16 1# 9#
  170# -> wMaxWord8X16 1# 10#
  171# -> wMaxWord8X16 1# 11#
  172# -> wMaxWord8X16 1# 12#
  173# -> wMaxWord8X16 1# 13#
  174# -> wMaxWord8X16 1# 14#
  175# -> wMaxWord8X16 1# 15#
  176# -> wMaxWord8X16 1# 16#
  177# -> wMaxWord8X16 1# 17#
  178# -> wMaxWord8X16 1# 18#
  179# -> wMaxWord8X16 1# 19#
  180# -> wMaxWord8X16 1# 20#
  181# -> wMaxWord8X16 1# 21#
  182# -> wMaxWord8X16 1# 22#
  183# -> wMaxWord8X16 1# 23#
  184# -> wMaxWord8X16 1# 24#
  185# -> wMaxWord8X16 1# 25#
  186# -> wMaxWord8X16 1# 26#
  187# -> wMaxWord8X16 1# 27#
  188# -> wMaxWord8X16 1# 28#
  189# -> wMaxWord8X16 1# 29#
  190# -> wMaxWord8X16 1# 30#
  191# -> wMaxWord8X16 1# 31#
  192# -> wMaxWord8X16 2# 0#
  193# -> wMaxWord8X16 2# 1#
  194# -> wMaxWord8X16 2# 2#
  195# -> wMaxWord8X16 2# 3#
  196# -> wMaxWord8X16 2# 4#
  197# -> wMaxWord8X16 2# 5#
  198# -> wMaxWord8X16 2# 6#
  199# -> wMaxWord8X16 2# 7#
  200# -> wMaxWord8X16 2# 8#
  201# -> wMaxWord8X16 2# 9#
  202# -> wMaxWord8X16 2# 10#
  203# -> wMaxWord8X16 2# 11#
  204# -> wMaxWord8X16 2# 12#
  205# -> wMaxWord8X16 2# 13#
  206# -> wMaxWord8X16 2# 14#
  207# -> wMaxWord8X16 2# 15#
  208# -> wMaxWord8X16 2# 16#
  209# -> wMaxWord8X16 2# 17#
  210# -> wMaxWord8X16 2# 18#
  211# -> wMaxWord8X16 2# 19#
  212# -> wMaxWord8X16 2# 20#
  213# -> wMaxWord8X16 2# 21#
  214# -> wMaxWord8X16 2# 22#
  215# -> wMaxWord8X16 2# 23#
  216# -> wMaxWord8X16 2# 24#
  217# -> wMaxWord8X16 2# 25#
  218# -> wMaxWord8X16 2# 26#
  219# -> wMaxWord8X16 2# 27#
  220# -> wMaxWord8X16 2# 28#
  221# -> wMaxWord8X16 2# 29#
  222# -> wMaxWord8X16 2# 30#
  223# -> wMaxWord8X16 2# 31#
  224# -> wMaxWord8X16 3# 0#
  225# -> wMaxWord8X16 3# 1#
  226# -> wMaxWord8X16 3# 2#
  227# -> wMaxWord8X16 3# 3#
  228# -> wMaxWord8X16 3# 4#
  229# -> wMaxWord8X16 3# 5#
  230# -> wMaxWord8X16 3# 6#
  231# -> wMaxWord8X16 3# 7#
  232# -> wMaxWord8X16 3# 8#
  233# -> wMaxWord8X16 3# 9#
  234# -> wMaxWord8X16 3# 10#
  235# -> wMaxWord8X16 3# 11#
  236# -> wMaxWord8X16 3# 12#
  237# -> wMaxWord8X16 3# 13#
  238# -> wMaxWord8X16 3# 14#
  239# -> wMaxWord8X16 3# 15#
  240# -> wMaxWord8X16 3# 16#
  241# -> wMaxWord8X16 3# 17#
  242# -> wMaxWord8X16 3# 18#
  243# -> wMaxWord8X16 3# 19#
  244# -> wMaxWord8X16 3# 20#
  245# -> wMaxWord8X16 3# 21#
  246# -> wMaxWord8X16 3# 22#
  247# -> wMaxWord8X16 3# 23#
  248# -> wMaxWord8X16 3# 24#
  249# -> wMaxWord8X16 3# 25#
  250# -> wMaxWord8X16 3# 26#
  251# -> wMaxWord8X16 3# 27#
  252# -> wMaxWord8X16 3# 28#
  253# -> wMaxWord8X16 3# 29#
  254# -> wMaxWord8X16 3# 30#
  255# -> wMaxWord8X16 3# 31#
  _ -> -1#
