-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 17/30: shape Word16X32 (shape index 17,
-- 32 lanes, 4 cases). Covers full-corpus global rows 5536-6047
-- (512 vector rows: local 0-511 select min then max exactly as the
-- committed full entry arms for global 5536-5791 and
-- 5792-6047; local 512 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 17, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl17 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 512

-- wMinWord16X32: local cases 0-255 (global 5536-5791)
-- wMaxWord16X32: local cases 256-511 (global 5792-6047)

bSelAWord16X32 :: Int# -> Int# -> Word#
bSelAWord16X32 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord16X32 :: Int# -> Int# -> Word#
bSelBWord16X32 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord16X32 #-}
wMinWord16X32 :: Int# -> Int# -> Int#
wMinWord16X32 c s =
  case unpackWord16X32# (minWord16X32# (packWord16X32# (# wordToWord16# (bSelAWord16X32 c 0#), wordToWord16# (bSelAWord16X32 c 1#), wordToWord16# (bSelAWord16X32 c 2#), wordToWord16# (bSelAWord16X32 c 3#), wordToWord16# (bSelAWord16X32 c 4#), wordToWord16# (bSelAWord16X32 c 5#), wordToWord16# (bSelAWord16X32 c 6#), wordToWord16# (bSelAWord16X32 c 7#), wordToWord16# (bSelAWord16X32 c 8#), wordToWord16# (bSelAWord16X32 c 9#), wordToWord16# (bSelAWord16X32 c 10#), wordToWord16# (bSelAWord16X32 c 11#), wordToWord16# (bSelAWord16X32 c 12#), wordToWord16# (bSelAWord16X32 c 13#), wordToWord16# (bSelAWord16X32 c 14#), wordToWord16# (bSelAWord16X32 c 15#), wordToWord16# (bSelAWord16X32 c 16#), wordToWord16# (bSelAWord16X32 c 17#), wordToWord16# (bSelAWord16X32 c 18#), wordToWord16# (bSelAWord16X32 c 19#), wordToWord16# (bSelAWord16X32 c 20#), wordToWord16# (bSelAWord16X32 c 21#), wordToWord16# (bSelAWord16X32 c 22#), wordToWord16# (bSelAWord16X32 c 23#), wordToWord16# (bSelAWord16X32 c 24#), wordToWord16# (bSelAWord16X32 c 25#), wordToWord16# (bSelAWord16X32 c 26#), wordToWord16# (bSelAWord16X32 c 27#), wordToWord16# (bSelAWord16X32 c 28#), wordToWord16# (bSelAWord16X32 c 29#), wordToWord16# (bSelAWord16X32 c 30#), wordToWord16# (bSelAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bSelBWord16X32 c 0#), wordToWord16# (bSelBWord16X32 c 1#), wordToWord16# (bSelBWord16X32 c 2#), wordToWord16# (bSelBWord16X32 c 3#), wordToWord16# (bSelBWord16X32 c 4#), wordToWord16# (bSelBWord16X32 c 5#), wordToWord16# (bSelBWord16X32 c 6#), wordToWord16# (bSelBWord16X32 c 7#), wordToWord16# (bSelBWord16X32 c 8#), wordToWord16# (bSelBWord16X32 c 9#), wordToWord16# (bSelBWord16X32 c 10#), wordToWord16# (bSelBWord16X32 c 11#), wordToWord16# (bSelBWord16X32 c 12#), wordToWord16# (bSelBWord16X32 c 13#), wordToWord16# (bSelBWord16X32 c 14#), wordToWord16# (bSelBWord16X32 c 15#), wordToWord16# (bSelBWord16X32 c 16#), wordToWord16# (bSelBWord16X32 c 17#), wordToWord16# (bSelBWord16X32 c 18#), wordToWord16# (bSelBWord16X32 c 19#), wordToWord16# (bSelBWord16X32 c 20#), wordToWord16# (bSelBWord16X32 c 21#), wordToWord16# (bSelBWord16X32 c 22#), wordToWord16# (bSelBWord16X32 c 23#), wordToWord16# (bSelBWord16X32 c 24#), wordToWord16# (bSelBWord16X32 c 25#), wordToWord16# (bSelBWord16X32 c 26#), wordToWord16# (bSelBWord16X32 c 27#), wordToWord16# (bSelBWord16X32 c 28#), wordToWord16# (bSelBWord16X32 c 29#), wordToWord16# (bSelBWord16X32 c 30#), wordToWord16# (bSelBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (word16ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word16ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word16ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word16ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word16ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word16ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word16ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word16ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word16ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word16ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word16ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word16ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word16ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word16ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word16ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word16ToWord# a31)
        63# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord16X32 #-}
wMaxWord16X32 :: Int# -> Int# -> Int#
wMaxWord16X32 c s =
  case unpackWord16X32# (maxWord16X32# (packWord16X32# (# wordToWord16# (bSelAWord16X32 c 0#), wordToWord16# (bSelAWord16X32 c 1#), wordToWord16# (bSelAWord16X32 c 2#), wordToWord16# (bSelAWord16X32 c 3#), wordToWord16# (bSelAWord16X32 c 4#), wordToWord16# (bSelAWord16X32 c 5#), wordToWord16# (bSelAWord16X32 c 6#), wordToWord16# (bSelAWord16X32 c 7#), wordToWord16# (bSelAWord16X32 c 8#), wordToWord16# (bSelAWord16X32 c 9#), wordToWord16# (bSelAWord16X32 c 10#), wordToWord16# (bSelAWord16X32 c 11#), wordToWord16# (bSelAWord16X32 c 12#), wordToWord16# (bSelAWord16X32 c 13#), wordToWord16# (bSelAWord16X32 c 14#), wordToWord16# (bSelAWord16X32 c 15#), wordToWord16# (bSelAWord16X32 c 16#), wordToWord16# (bSelAWord16X32 c 17#), wordToWord16# (bSelAWord16X32 c 18#), wordToWord16# (bSelAWord16X32 c 19#), wordToWord16# (bSelAWord16X32 c 20#), wordToWord16# (bSelAWord16X32 c 21#), wordToWord16# (bSelAWord16X32 c 22#), wordToWord16# (bSelAWord16X32 c 23#), wordToWord16# (bSelAWord16X32 c 24#), wordToWord16# (bSelAWord16X32 c 25#), wordToWord16# (bSelAWord16X32 c 26#), wordToWord16# (bSelAWord16X32 c 27#), wordToWord16# (bSelAWord16X32 c 28#), wordToWord16# (bSelAWord16X32 c 29#), wordToWord16# (bSelAWord16X32 c 30#), wordToWord16# (bSelAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bSelBWord16X32 c 0#), wordToWord16# (bSelBWord16X32 c 1#), wordToWord16# (bSelBWord16X32 c 2#), wordToWord16# (bSelBWord16X32 c 3#), wordToWord16# (bSelBWord16X32 c 4#), wordToWord16# (bSelBWord16X32 c 5#), wordToWord16# (bSelBWord16X32 c 6#), wordToWord16# (bSelBWord16X32 c 7#), wordToWord16# (bSelBWord16X32 c 8#), wordToWord16# (bSelBWord16X32 c 9#), wordToWord16# (bSelBWord16X32 c 10#), wordToWord16# (bSelBWord16X32 c 11#), wordToWord16# (bSelBWord16X32 c 12#), wordToWord16# (bSelBWord16X32 c 13#), wordToWord16# (bSelBWord16X32 c 14#), wordToWord16# (bSelBWord16X32 c 15#), wordToWord16# (bSelBWord16X32 c 16#), wordToWord16# (bSelBWord16X32 c 17#), wordToWord16# (bSelBWord16X32 c 18#), wordToWord16# (bSelBWord16X32 c 19#), wordToWord16# (bSelBWord16X32 c 20#), wordToWord16# (bSelBWord16X32 c 21#), wordToWord16# (bSelBWord16X32 c 22#), wordToWord16# (bSelBWord16X32 c 23#), wordToWord16# (bSelBWord16X32 c 24#), wordToWord16# (bSelBWord16X32 c 25#), wordToWord16# (bSelBWord16X32 c 26#), wordToWord16# (bSelBWord16X32 c 27#), wordToWord16# (bSelBWord16X32 c 28#), wordToWord16# (bSelBWord16X32 c 29#), wordToWord16# (bSelBWord16X32 c 30#), wordToWord16# (bSelBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (word16ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word16ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word16ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word16ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word16ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word16ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word16ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word16ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word16ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word16ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word16ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word16ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word16ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word16ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word16ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word16ToWord# a31)
        63# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord16X32 0# 0#
  1# -> wMinWord16X32 0# 1#
  2# -> wMinWord16X32 0# 2#
  3# -> wMinWord16X32 0# 3#
  4# -> wMinWord16X32 0# 4#
  5# -> wMinWord16X32 0# 5#
  6# -> wMinWord16X32 0# 6#
  7# -> wMinWord16X32 0# 7#
  8# -> wMinWord16X32 0# 8#
  9# -> wMinWord16X32 0# 9#
  10# -> wMinWord16X32 0# 10#
  11# -> wMinWord16X32 0# 11#
  12# -> wMinWord16X32 0# 12#
  13# -> wMinWord16X32 0# 13#
  14# -> wMinWord16X32 0# 14#
  15# -> wMinWord16X32 0# 15#
  16# -> wMinWord16X32 0# 16#
  17# -> wMinWord16X32 0# 17#
  18# -> wMinWord16X32 0# 18#
  19# -> wMinWord16X32 0# 19#
  20# -> wMinWord16X32 0# 20#
  21# -> wMinWord16X32 0# 21#
  22# -> wMinWord16X32 0# 22#
  23# -> wMinWord16X32 0# 23#
  24# -> wMinWord16X32 0# 24#
  25# -> wMinWord16X32 0# 25#
  26# -> wMinWord16X32 0# 26#
  27# -> wMinWord16X32 0# 27#
  28# -> wMinWord16X32 0# 28#
  29# -> wMinWord16X32 0# 29#
  30# -> wMinWord16X32 0# 30#
  31# -> wMinWord16X32 0# 31#
  32# -> wMinWord16X32 0# 32#
  33# -> wMinWord16X32 0# 33#
  34# -> wMinWord16X32 0# 34#
  35# -> wMinWord16X32 0# 35#
  36# -> wMinWord16X32 0# 36#
  37# -> wMinWord16X32 0# 37#
  38# -> wMinWord16X32 0# 38#
  39# -> wMinWord16X32 0# 39#
  40# -> wMinWord16X32 0# 40#
  41# -> wMinWord16X32 0# 41#
  42# -> wMinWord16X32 0# 42#
  43# -> wMinWord16X32 0# 43#
  44# -> wMinWord16X32 0# 44#
  45# -> wMinWord16X32 0# 45#
  46# -> wMinWord16X32 0# 46#
  47# -> wMinWord16X32 0# 47#
  48# -> wMinWord16X32 0# 48#
  49# -> wMinWord16X32 0# 49#
  50# -> wMinWord16X32 0# 50#
  51# -> wMinWord16X32 0# 51#
  52# -> wMinWord16X32 0# 52#
  53# -> wMinWord16X32 0# 53#
  54# -> wMinWord16X32 0# 54#
  55# -> wMinWord16X32 0# 55#
  56# -> wMinWord16X32 0# 56#
  57# -> wMinWord16X32 0# 57#
  58# -> wMinWord16X32 0# 58#
  59# -> wMinWord16X32 0# 59#
  60# -> wMinWord16X32 0# 60#
  61# -> wMinWord16X32 0# 61#
  62# -> wMinWord16X32 0# 62#
  63# -> wMinWord16X32 0# 63#
  64# -> wMinWord16X32 1# 0#
  65# -> wMinWord16X32 1# 1#
  66# -> wMinWord16X32 1# 2#
  67# -> wMinWord16X32 1# 3#
  68# -> wMinWord16X32 1# 4#
  69# -> wMinWord16X32 1# 5#
  70# -> wMinWord16X32 1# 6#
  71# -> wMinWord16X32 1# 7#
  72# -> wMinWord16X32 1# 8#
  73# -> wMinWord16X32 1# 9#
  74# -> wMinWord16X32 1# 10#
  75# -> wMinWord16X32 1# 11#
  76# -> wMinWord16X32 1# 12#
  77# -> wMinWord16X32 1# 13#
  78# -> wMinWord16X32 1# 14#
  79# -> wMinWord16X32 1# 15#
  80# -> wMinWord16X32 1# 16#
  81# -> wMinWord16X32 1# 17#
  82# -> wMinWord16X32 1# 18#
  83# -> wMinWord16X32 1# 19#
  84# -> wMinWord16X32 1# 20#
  85# -> wMinWord16X32 1# 21#
  86# -> wMinWord16X32 1# 22#
  87# -> wMinWord16X32 1# 23#
  88# -> wMinWord16X32 1# 24#
  89# -> wMinWord16X32 1# 25#
  90# -> wMinWord16X32 1# 26#
  91# -> wMinWord16X32 1# 27#
  92# -> wMinWord16X32 1# 28#
  93# -> wMinWord16X32 1# 29#
  94# -> wMinWord16X32 1# 30#
  95# -> wMinWord16X32 1# 31#
  96# -> wMinWord16X32 1# 32#
  97# -> wMinWord16X32 1# 33#
  98# -> wMinWord16X32 1# 34#
  99# -> wMinWord16X32 1# 35#
  100# -> wMinWord16X32 1# 36#
  101# -> wMinWord16X32 1# 37#
  102# -> wMinWord16X32 1# 38#
  103# -> wMinWord16X32 1# 39#
  104# -> wMinWord16X32 1# 40#
  105# -> wMinWord16X32 1# 41#
  106# -> wMinWord16X32 1# 42#
  107# -> wMinWord16X32 1# 43#
  108# -> wMinWord16X32 1# 44#
  109# -> wMinWord16X32 1# 45#
  110# -> wMinWord16X32 1# 46#
  111# -> wMinWord16X32 1# 47#
  112# -> wMinWord16X32 1# 48#
  113# -> wMinWord16X32 1# 49#
  114# -> wMinWord16X32 1# 50#
  115# -> wMinWord16X32 1# 51#
  116# -> wMinWord16X32 1# 52#
  117# -> wMinWord16X32 1# 53#
  118# -> wMinWord16X32 1# 54#
  119# -> wMinWord16X32 1# 55#
  120# -> wMinWord16X32 1# 56#
  121# -> wMinWord16X32 1# 57#
  122# -> wMinWord16X32 1# 58#
  123# -> wMinWord16X32 1# 59#
  124# -> wMinWord16X32 1# 60#
  125# -> wMinWord16X32 1# 61#
  126# -> wMinWord16X32 1# 62#
  127# -> wMinWord16X32 1# 63#
  128# -> wMinWord16X32 2# 0#
  129# -> wMinWord16X32 2# 1#
  130# -> wMinWord16X32 2# 2#
  131# -> wMinWord16X32 2# 3#
  132# -> wMinWord16X32 2# 4#
  133# -> wMinWord16X32 2# 5#
  134# -> wMinWord16X32 2# 6#
  135# -> wMinWord16X32 2# 7#
  136# -> wMinWord16X32 2# 8#
  137# -> wMinWord16X32 2# 9#
  138# -> wMinWord16X32 2# 10#
  139# -> wMinWord16X32 2# 11#
  140# -> wMinWord16X32 2# 12#
  141# -> wMinWord16X32 2# 13#
  142# -> wMinWord16X32 2# 14#
  143# -> wMinWord16X32 2# 15#
  144# -> wMinWord16X32 2# 16#
  145# -> wMinWord16X32 2# 17#
  146# -> wMinWord16X32 2# 18#
  147# -> wMinWord16X32 2# 19#
  148# -> wMinWord16X32 2# 20#
  149# -> wMinWord16X32 2# 21#
  150# -> wMinWord16X32 2# 22#
  151# -> wMinWord16X32 2# 23#
  152# -> wMinWord16X32 2# 24#
  153# -> wMinWord16X32 2# 25#
  154# -> wMinWord16X32 2# 26#
  155# -> wMinWord16X32 2# 27#
  156# -> wMinWord16X32 2# 28#
  157# -> wMinWord16X32 2# 29#
  158# -> wMinWord16X32 2# 30#
  159# -> wMinWord16X32 2# 31#
  160# -> wMinWord16X32 2# 32#
  161# -> wMinWord16X32 2# 33#
  162# -> wMinWord16X32 2# 34#
  163# -> wMinWord16X32 2# 35#
  164# -> wMinWord16X32 2# 36#
  165# -> wMinWord16X32 2# 37#
  166# -> wMinWord16X32 2# 38#
  167# -> wMinWord16X32 2# 39#
  168# -> wMinWord16X32 2# 40#
  169# -> wMinWord16X32 2# 41#
  170# -> wMinWord16X32 2# 42#
  171# -> wMinWord16X32 2# 43#
  172# -> wMinWord16X32 2# 44#
  173# -> wMinWord16X32 2# 45#
  174# -> wMinWord16X32 2# 46#
  175# -> wMinWord16X32 2# 47#
  176# -> wMinWord16X32 2# 48#
  177# -> wMinWord16X32 2# 49#
  178# -> wMinWord16X32 2# 50#
  179# -> wMinWord16X32 2# 51#
  180# -> wMinWord16X32 2# 52#
  181# -> wMinWord16X32 2# 53#
  182# -> wMinWord16X32 2# 54#
  183# -> wMinWord16X32 2# 55#
  184# -> wMinWord16X32 2# 56#
  185# -> wMinWord16X32 2# 57#
  186# -> wMinWord16X32 2# 58#
  187# -> wMinWord16X32 2# 59#
  188# -> wMinWord16X32 2# 60#
  189# -> wMinWord16X32 2# 61#
  190# -> wMinWord16X32 2# 62#
  191# -> wMinWord16X32 2# 63#
  192# -> wMinWord16X32 3# 0#
  193# -> wMinWord16X32 3# 1#
  194# -> wMinWord16X32 3# 2#
  195# -> wMinWord16X32 3# 3#
  196# -> wMinWord16X32 3# 4#
  197# -> wMinWord16X32 3# 5#
  198# -> wMinWord16X32 3# 6#
  199# -> wMinWord16X32 3# 7#
  200# -> wMinWord16X32 3# 8#
  201# -> wMinWord16X32 3# 9#
  202# -> wMinWord16X32 3# 10#
  203# -> wMinWord16X32 3# 11#
  204# -> wMinWord16X32 3# 12#
  205# -> wMinWord16X32 3# 13#
  206# -> wMinWord16X32 3# 14#
  207# -> wMinWord16X32 3# 15#
  208# -> wMinWord16X32 3# 16#
  209# -> wMinWord16X32 3# 17#
  210# -> wMinWord16X32 3# 18#
  211# -> wMinWord16X32 3# 19#
  212# -> wMinWord16X32 3# 20#
  213# -> wMinWord16X32 3# 21#
  214# -> wMinWord16X32 3# 22#
  215# -> wMinWord16X32 3# 23#
  216# -> wMinWord16X32 3# 24#
  217# -> wMinWord16X32 3# 25#
  218# -> wMinWord16X32 3# 26#
  219# -> wMinWord16X32 3# 27#
  220# -> wMinWord16X32 3# 28#
  221# -> wMinWord16X32 3# 29#
  222# -> wMinWord16X32 3# 30#
  223# -> wMinWord16X32 3# 31#
  224# -> wMinWord16X32 3# 32#
  225# -> wMinWord16X32 3# 33#
  226# -> wMinWord16X32 3# 34#
  227# -> wMinWord16X32 3# 35#
  228# -> wMinWord16X32 3# 36#
  229# -> wMinWord16X32 3# 37#
  230# -> wMinWord16X32 3# 38#
  231# -> wMinWord16X32 3# 39#
  232# -> wMinWord16X32 3# 40#
  233# -> wMinWord16X32 3# 41#
  234# -> wMinWord16X32 3# 42#
  235# -> wMinWord16X32 3# 43#
  236# -> wMinWord16X32 3# 44#
  237# -> wMinWord16X32 3# 45#
  238# -> wMinWord16X32 3# 46#
  239# -> wMinWord16X32 3# 47#
  240# -> wMinWord16X32 3# 48#
  241# -> wMinWord16X32 3# 49#
  242# -> wMinWord16X32 3# 50#
  243# -> wMinWord16X32 3# 51#
  244# -> wMinWord16X32 3# 52#
  245# -> wMinWord16X32 3# 53#
  246# -> wMinWord16X32 3# 54#
  247# -> wMinWord16X32 3# 55#
  248# -> wMinWord16X32 3# 56#
  249# -> wMinWord16X32 3# 57#
  250# -> wMinWord16X32 3# 58#
  251# -> wMinWord16X32 3# 59#
  252# -> wMinWord16X32 3# 60#
  253# -> wMinWord16X32 3# 61#
  254# -> wMinWord16X32 3# 62#
  255# -> wMinWord16X32 3# 63#
  256# -> wMaxWord16X32 0# 0#
  257# -> wMaxWord16X32 0# 1#
  258# -> wMaxWord16X32 0# 2#
  259# -> wMaxWord16X32 0# 3#
  260# -> wMaxWord16X32 0# 4#
  261# -> wMaxWord16X32 0# 5#
  262# -> wMaxWord16X32 0# 6#
  263# -> wMaxWord16X32 0# 7#
  264# -> wMaxWord16X32 0# 8#
  265# -> wMaxWord16X32 0# 9#
  266# -> wMaxWord16X32 0# 10#
  267# -> wMaxWord16X32 0# 11#
  268# -> wMaxWord16X32 0# 12#
  269# -> wMaxWord16X32 0# 13#
  270# -> wMaxWord16X32 0# 14#
  271# -> wMaxWord16X32 0# 15#
  272# -> wMaxWord16X32 0# 16#
  273# -> wMaxWord16X32 0# 17#
  274# -> wMaxWord16X32 0# 18#
  275# -> wMaxWord16X32 0# 19#
  276# -> wMaxWord16X32 0# 20#
  277# -> wMaxWord16X32 0# 21#
  278# -> wMaxWord16X32 0# 22#
  279# -> wMaxWord16X32 0# 23#
  280# -> wMaxWord16X32 0# 24#
  281# -> wMaxWord16X32 0# 25#
  282# -> wMaxWord16X32 0# 26#
  283# -> wMaxWord16X32 0# 27#
  284# -> wMaxWord16X32 0# 28#
  285# -> wMaxWord16X32 0# 29#
  286# -> wMaxWord16X32 0# 30#
  287# -> wMaxWord16X32 0# 31#
  288# -> wMaxWord16X32 0# 32#
  289# -> wMaxWord16X32 0# 33#
  290# -> wMaxWord16X32 0# 34#
  291# -> wMaxWord16X32 0# 35#
  292# -> wMaxWord16X32 0# 36#
  293# -> wMaxWord16X32 0# 37#
  294# -> wMaxWord16X32 0# 38#
  295# -> wMaxWord16X32 0# 39#
  296# -> wMaxWord16X32 0# 40#
  297# -> wMaxWord16X32 0# 41#
  298# -> wMaxWord16X32 0# 42#
  299# -> wMaxWord16X32 0# 43#
  300# -> wMaxWord16X32 0# 44#
  301# -> wMaxWord16X32 0# 45#
  302# -> wMaxWord16X32 0# 46#
  303# -> wMaxWord16X32 0# 47#
  304# -> wMaxWord16X32 0# 48#
  305# -> wMaxWord16X32 0# 49#
  306# -> wMaxWord16X32 0# 50#
  307# -> wMaxWord16X32 0# 51#
  308# -> wMaxWord16X32 0# 52#
  309# -> wMaxWord16X32 0# 53#
  310# -> wMaxWord16X32 0# 54#
  311# -> wMaxWord16X32 0# 55#
  312# -> wMaxWord16X32 0# 56#
  313# -> wMaxWord16X32 0# 57#
  314# -> wMaxWord16X32 0# 58#
  315# -> wMaxWord16X32 0# 59#
  316# -> wMaxWord16X32 0# 60#
  317# -> wMaxWord16X32 0# 61#
  318# -> wMaxWord16X32 0# 62#
  319# -> wMaxWord16X32 0# 63#
  320# -> wMaxWord16X32 1# 0#
  321# -> wMaxWord16X32 1# 1#
  322# -> wMaxWord16X32 1# 2#
  323# -> wMaxWord16X32 1# 3#
  324# -> wMaxWord16X32 1# 4#
  325# -> wMaxWord16X32 1# 5#
  326# -> wMaxWord16X32 1# 6#
  327# -> wMaxWord16X32 1# 7#
  328# -> wMaxWord16X32 1# 8#
  329# -> wMaxWord16X32 1# 9#
  330# -> wMaxWord16X32 1# 10#
  331# -> wMaxWord16X32 1# 11#
  332# -> wMaxWord16X32 1# 12#
  333# -> wMaxWord16X32 1# 13#
  334# -> wMaxWord16X32 1# 14#
  335# -> wMaxWord16X32 1# 15#
  336# -> wMaxWord16X32 1# 16#
  337# -> wMaxWord16X32 1# 17#
  338# -> wMaxWord16X32 1# 18#
  339# -> wMaxWord16X32 1# 19#
  340# -> wMaxWord16X32 1# 20#
  341# -> wMaxWord16X32 1# 21#
  342# -> wMaxWord16X32 1# 22#
  343# -> wMaxWord16X32 1# 23#
  344# -> wMaxWord16X32 1# 24#
  345# -> wMaxWord16X32 1# 25#
  346# -> wMaxWord16X32 1# 26#
  347# -> wMaxWord16X32 1# 27#
  348# -> wMaxWord16X32 1# 28#
  349# -> wMaxWord16X32 1# 29#
  350# -> wMaxWord16X32 1# 30#
  351# -> wMaxWord16X32 1# 31#
  352# -> wMaxWord16X32 1# 32#
  353# -> wMaxWord16X32 1# 33#
  354# -> wMaxWord16X32 1# 34#
  355# -> wMaxWord16X32 1# 35#
  356# -> wMaxWord16X32 1# 36#
  357# -> wMaxWord16X32 1# 37#
  358# -> wMaxWord16X32 1# 38#
  359# -> wMaxWord16X32 1# 39#
  360# -> wMaxWord16X32 1# 40#
  361# -> wMaxWord16X32 1# 41#
  362# -> wMaxWord16X32 1# 42#
  363# -> wMaxWord16X32 1# 43#
  364# -> wMaxWord16X32 1# 44#
  365# -> wMaxWord16X32 1# 45#
  366# -> wMaxWord16X32 1# 46#
  367# -> wMaxWord16X32 1# 47#
  368# -> wMaxWord16X32 1# 48#
  369# -> wMaxWord16X32 1# 49#
  370# -> wMaxWord16X32 1# 50#
  371# -> wMaxWord16X32 1# 51#
  372# -> wMaxWord16X32 1# 52#
  373# -> wMaxWord16X32 1# 53#
  374# -> wMaxWord16X32 1# 54#
  375# -> wMaxWord16X32 1# 55#
  376# -> wMaxWord16X32 1# 56#
  377# -> wMaxWord16X32 1# 57#
  378# -> wMaxWord16X32 1# 58#
  379# -> wMaxWord16X32 1# 59#
  380# -> wMaxWord16X32 1# 60#
  381# -> wMaxWord16X32 1# 61#
  382# -> wMaxWord16X32 1# 62#
  383# -> wMaxWord16X32 1# 63#
  384# -> wMaxWord16X32 2# 0#
  385# -> wMaxWord16X32 2# 1#
  386# -> wMaxWord16X32 2# 2#
  387# -> wMaxWord16X32 2# 3#
  388# -> wMaxWord16X32 2# 4#
  389# -> wMaxWord16X32 2# 5#
  390# -> wMaxWord16X32 2# 6#
  391# -> wMaxWord16X32 2# 7#
  392# -> wMaxWord16X32 2# 8#
  393# -> wMaxWord16X32 2# 9#
  394# -> wMaxWord16X32 2# 10#
  395# -> wMaxWord16X32 2# 11#
  396# -> wMaxWord16X32 2# 12#
  397# -> wMaxWord16X32 2# 13#
  398# -> wMaxWord16X32 2# 14#
  399# -> wMaxWord16X32 2# 15#
  400# -> wMaxWord16X32 2# 16#
  401# -> wMaxWord16X32 2# 17#
  402# -> wMaxWord16X32 2# 18#
  403# -> wMaxWord16X32 2# 19#
  404# -> wMaxWord16X32 2# 20#
  405# -> wMaxWord16X32 2# 21#
  406# -> wMaxWord16X32 2# 22#
  407# -> wMaxWord16X32 2# 23#
  408# -> wMaxWord16X32 2# 24#
  409# -> wMaxWord16X32 2# 25#
  410# -> wMaxWord16X32 2# 26#
  411# -> wMaxWord16X32 2# 27#
  412# -> wMaxWord16X32 2# 28#
  413# -> wMaxWord16X32 2# 29#
  414# -> wMaxWord16X32 2# 30#
  415# -> wMaxWord16X32 2# 31#
  416# -> wMaxWord16X32 2# 32#
  417# -> wMaxWord16X32 2# 33#
  418# -> wMaxWord16X32 2# 34#
  419# -> wMaxWord16X32 2# 35#
  420# -> wMaxWord16X32 2# 36#
  421# -> wMaxWord16X32 2# 37#
  422# -> wMaxWord16X32 2# 38#
  423# -> wMaxWord16X32 2# 39#
  424# -> wMaxWord16X32 2# 40#
  425# -> wMaxWord16X32 2# 41#
  426# -> wMaxWord16X32 2# 42#
  427# -> wMaxWord16X32 2# 43#
  428# -> wMaxWord16X32 2# 44#
  429# -> wMaxWord16X32 2# 45#
  430# -> wMaxWord16X32 2# 46#
  431# -> wMaxWord16X32 2# 47#
  432# -> wMaxWord16X32 2# 48#
  433# -> wMaxWord16X32 2# 49#
  434# -> wMaxWord16X32 2# 50#
  435# -> wMaxWord16X32 2# 51#
  436# -> wMaxWord16X32 2# 52#
  437# -> wMaxWord16X32 2# 53#
  438# -> wMaxWord16X32 2# 54#
  439# -> wMaxWord16X32 2# 55#
  440# -> wMaxWord16X32 2# 56#
  441# -> wMaxWord16X32 2# 57#
  442# -> wMaxWord16X32 2# 58#
  443# -> wMaxWord16X32 2# 59#
  444# -> wMaxWord16X32 2# 60#
  445# -> wMaxWord16X32 2# 61#
  446# -> wMaxWord16X32 2# 62#
  447# -> wMaxWord16X32 2# 63#
  448# -> wMaxWord16X32 3# 0#
  449# -> wMaxWord16X32 3# 1#
  450# -> wMaxWord16X32 3# 2#
  451# -> wMaxWord16X32 3# 3#
  452# -> wMaxWord16X32 3# 4#
  453# -> wMaxWord16X32 3# 5#
  454# -> wMaxWord16X32 3# 6#
  455# -> wMaxWord16X32 3# 7#
  456# -> wMaxWord16X32 3# 8#
  457# -> wMaxWord16X32 3# 9#
  458# -> wMaxWord16X32 3# 10#
  459# -> wMaxWord16X32 3# 11#
  460# -> wMaxWord16X32 3# 12#
  461# -> wMaxWord16X32 3# 13#
  462# -> wMaxWord16X32 3# 14#
  463# -> wMaxWord16X32 3# 15#
  464# -> wMaxWord16X32 3# 16#
  465# -> wMaxWord16X32 3# 17#
  466# -> wMaxWord16X32 3# 18#
  467# -> wMaxWord16X32 3# 19#
  468# -> wMaxWord16X32 3# 20#
  469# -> wMaxWord16X32 3# 21#
  470# -> wMaxWord16X32 3# 22#
  471# -> wMaxWord16X32 3# 23#
  472# -> wMaxWord16X32 3# 24#
  473# -> wMaxWord16X32 3# 25#
  474# -> wMaxWord16X32 3# 26#
  475# -> wMaxWord16X32 3# 27#
  476# -> wMaxWord16X32 3# 28#
  477# -> wMaxWord16X32 3# 29#
  478# -> wMaxWord16X32 3# 30#
  479# -> wMaxWord16X32 3# 31#
  480# -> wMaxWord16X32 3# 32#
  481# -> wMaxWord16X32 3# 33#
  482# -> wMaxWord16X32 3# 34#
  483# -> wMaxWord16X32 3# 35#
  484# -> wMaxWord16X32 3# 36#
  485# -> wMaxWord16X32 3# 37#
  486# -> wMaxWord16X32 3# 38#
  487# -> wMaxWord16X32 3# 39#
  488# -> wMaxWord16X32 3# 40#
  489# -> wMaxWord16X32 3# 41#
  490# -> wMaxWord16X32 3# 42#
  491# -> wMaxWord16X32 3# 43#
  492# -> wMaxWord16X32 3# 44#
  493# -> wMaxWord16X32 3# 45#
  494# -> wMaxWord16X32 3# 46#
  495# -> wMaxWord16X32 3# 47#
  496# -> wMaxWord16X32 3# 48#
  497# -> wMaxWord16X32 3# 49#
  498# -> wMaxWord16X32 3# 50#
  499# -> wMaxWord16X32 3# 51#
  500# -> wMaxWord16X32 3# 52#
  501# -> wMaxWord16X32 3# 53#
  502# -> wMaxWord16X32 3# 54#
  503# -> wMaxWord16X32 3# 55#
  504# -> wMaxWord16X32 3# 56#
  505# -> wMaxWord16X32 3# 57#
  506# -> wMaxWord16X32 3# 58#
  507# -> wMaxWord16X32 3# 59#
  508# -> wMaxWord16X32 3# 60#
  509# -> wMaxWord16X32 3# 61#
  510# -> wMaxWord16X32 3# 62#
  511# -> wMaxWord16X32 3# 63#
  _ -> -1#
