-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 13/30: shape Word8X32 (shape index 13,
-- 32 lanes, 4 cases). Covers full-corpus global rows 3616-4127
-- (512 vector rows: local 0-511 select min then max exactly as the
-- committed full entry arms for global 3616-3871 and
-- 3872-4127; local 512 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 13, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl13 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 512

-- wMinWord8X32: local cases 0-255 (global 3616-3871)
-- wMaxWord8X32: local cases 256-511 (global 3872-4127)

bSelAWord8X32 :: Int# -> Int# -> Word#
bSelAWord8X32 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X32 :: Int# -> Int# -> Word#
bSelBWord8X32 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord8X32 #-}
wMinWord8X32 :: Int# -> Int# -> Int#
wMinWord8X32 c s =
  case unpackWord8X32# (minWord8X32# (packWord8X32# (# wordToWord8# (bSelAWord8X32 c 0#), wordToWord8# (bSelAWord8X32 c 1#), wordToWord8# (bSelAWord8X32 c 2#), wordToWord8# (bSelAWord8X32 c 3#), wordToWord8# (bSelAWord8X32 c 4#), wordToWord8# (bSelAWord8X32 c 5#), wordToWord8# (bSelAWord8X32 c 6#), wordToWord8# (bSelAWord8X32 c 7#), wordToWord8# (bSelAWord8X32 c 8#), wordToWord8# (bSelAWord8X32 c 9#), wordToWord8# (bSelAWord8X32 c 10#), wordToWord8# (bSelAWord8X32 c 11#), wordToWord8# (bSelAWord8X32 c 12#), wordToWord8# (bSelAWord8X32 c 13#), wordToWord8# (bSelAWord8X32 c 14#), wordToWord8# (bSelAWord8X32 c 15#), wordToWord8# (bSelAWord8X32 c 16#), wordToWord8# (bSelAWord8X32 c 17#), wordToWord8# (bSelAWord8X32 c 18#), wordToWord8# (bSelAWord8X32 c 19#), wordToWord8# (bSelAWord8X32 c 20#), wordToWord8# (bSelAWord8X32 c 21#), wordToWord8# (bSelAWord8X32 c 22#), wordToWord8# (bSelAWord8X32 c 23#), wordToWord8# (bSelAWord8X32 c 24#), wordToWord8# (bSelAWord8X32 c 25#), wordToWord8# (bSelAWord8X32 c 26#), wordToWord8# (bSelAWord8X32 c 27#), wordToWord8# (bSelAWord8X32 c 28#), wordToWord8# (bSelAWord8X32 c 29#), wordToWord8# (bSelAWord8X32 c 30#), wordToWord8# (bSelAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bSelBWord8X32 c 0#), wordToWord8# (bSelBWord8X32 c 1#), wordToWord8# (bSelBWord8X32 c 2#), wordToWord8# (bSelBWord8X32 c 3#), wordToWord8# (bSelBWord8X32 c 4#), wordToWord8# (bSelBWord8X32 c 5#), wordToWord8# (bSelBWord8X32 c 6#), wordToWord8# (bSelBWord8X32 c 7#), wordToWord8# (bSelBWord8X32 c 8#), wordToWord8# (bSelBWord8X32 c 9#), wordToWord8# (bSelBWord8X32 c 10#), wordToWord8# (bSelBWord8X32 c 11#), wordToWord8# (bSelBWord8X32 c 12#), wordToWord8# (bSelBWord8X32 c 13#), wordToWord8# (bSelBWord8X32 c 14#), wordToWord8# (bSelBWord8X32 c 15#), wordToWord8# (bSelBWord8X32 c 16#), wordToWord8# (bSelBWord8X32 c 17#), wordToWord8# (bSelBWord8X32 c 18#), wordToWord8# (bSelBWord8X32 c 19#), wordToWord8# (bSelBWord8X32 c 20#), wordToWord8# (bSelBWord8X32 c 21#), wordToWord8# (bSelBWord8X32 c 22#), wordToWord8# (bSelBWord8X32 c 23#), wordToWord8# (bSelBWord8X32 c 24#), wordToWord8# (bSelBWord8X32 c 25#), wordToWord8# (bSelBWord8X32 c 26#), wordToWord8# (bSelBWord8X32 c 27#), wordToWord8# (bSelBWord8X32 c 28#), wordToWord8# (bSelBWord8X32 c 29#), wordToWord8# (bSelBWord8X32 c 30#), wordToWord8# (bSelBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord8X32 #-}
wMaxWord8X32 :: Int# -> Int# -> Int#
wMaxWord8X32 c s =
  case unpackWord8X32# (maxWord8X32# (packWord8X32# (# wordToWord8# (bSelAWord8X32 c 0#), wordToWord8# (bSelAWord8X32 c 1#), wordToWord8# (bSelAWord8X32 c 2#), wordToWord8# (bSelAWord8X32 c 3#), wordToWord8# (bSelAWord8X32 c 4#), wordToWord8# (bSelAWord8X32 c 5#), wordToWord8# (bSelAWord8X32 c 6#), wordToWord8# (bSelAWord8X32 c 7#), wordToWord8# (bSelAWord8X32 c 8#), wordToWord8# (bSelAWord8X32 c 9#), wordToWord8# (bSelAWord8X32 c 10#), wordToWord8# (bSelAWord8X32 c 11#), wordToWord8# (bSelAWord8X32 c 12#), wordToWord8# (bSelAWord8X32 c 13#), wordToWord8# (bSelAWord8X32 c 14#), wordToWord8# (bSelAWord8X32 c 15#), wordToWord8# (bSelAWord8X32 c 16#), wordToWord8# (bSelAWord8X32 c 17#), wordToWord8# (bSelAWord8X32 c 18#), wordToWord8# (bSelAWord8X32 c 19#), wordToWord8# (bSelAWord8X32 c 20#), wordToWord8# (bSelAWord8X32 c 21#), wordToWord8# (bSelAWord8X32 c 22#), wordToWord8# (bSelAWord8X32 c 23#), wordToWord8# (bSelAWord8X32 c 24#), wordToWord8# (bSelAWord8X32 c 25#), wordToWord8# (bSelAWord8X32 c 26#), wordToWord8# (bSelAWord8X32 c 27#), wordToWord8# (bSelAWord8X32 c 28#), wordToWord8# (bSelAWord8X32 c 29#), wordToWord8# (bSelAWord8X32 c 30#), wordToWord8# (bSelAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bSelBWord8X32 c 0#), wordToWord8# (bSelBWord8X32 c 1#), wordToWord8# (bSelBWord8X32 c 2#), wordToWord8# (bSelBWord8X32 c 3#), wordToWord8# (bSelBWord8X32 c 4#), wordToWord8# (bSelBWord8X32 c 5#), wordToWord8# (bSelBWord8X32 c 6#), wordToWord8# (bSelBWord8X32 c 7#), wordToWord8# (bSelBWord8X32 c 8#), wordToWord8# (bSelBWord8X32 c 9#), wordToWord8# (bSelBWord8X32 c 10#), wordToWord8# (bSelBWord8X32 c 11#), wordToWord8# (bSelBWord8X32 c 12#), wordToWord8# (bSelBWord8X32 c 13#), wordToWord8# (bSelBWord8X32 c 14#), wordToWord8# (bSelBWord8X32 c 15#), wordToWord8# (bSelBWord8X32 c 16#), wordToWord8# (bSelBWord8X32 c 17#), wordToWord8# (bSelBWord8X32 c 18#), wordToWord8# (bSelBWord8X32 c 19#), wordToWord8# (bSelBWord8X32 c 20#), wordToWord8# (bSelBWord8X32 c 21#), wordToWord8# (bSelBWord8X32 c 22#), wordToWord8# (bSelBWord8X32 c 23#), wordToWord8# (bSelBWord8X32 c 24#), wordToWord8# (bSelBWord8X32 c 25#), wordToWord8# (bSelBWord8X32 c 26#), wordToWord8# (bSelBWord8X32 c 27#), wordToWord8# (bSelBWord8X32 c 28#), wordToWord8# (bSelBWord8X32 c 29#), wordToWord8# (bSelBWord8X32 c 30#), wordToWord8# (bSelBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord8X32 0# 0#
  1# -> wMinWord8X32 0# 1#
  2# -> wMinWord8X32 0# 2#
  3# -> wMinWord8X32 0# 3#
  4# -> wMinWord8X32 0# 4#
  5# -> wMinWord8X32 0# 5#
  6# -> wMinWord8X32 0# 6#
  7# -> wMinWord8X32 0# 7#
  8# -> wMinWord8X32 0# 8#
  9# -> wMinWord8X32 0# 9#
  10# -> wMinWord8X32 0# 10#
  11# -> wMinWord8X32 0# 11#
  12# -> wMinWord8X32 0# 12#
  13# -> wMinWord8X32 0# 13#
  14# -> wMinWord8X32 0# 14#
  15# -> wMinWord8X32 0# 15#
  16# -> wMinWord8X32 0# 16#
  17# -> wMinWord8X32 0# 17#
  18# -> wMinWord8X32 0# 18#
  19# -> wMinWord8X32 0# 19#
  20# -> wMinWord8X32 0# 20#
  21# -> wMinWord8X32 0# 21#
  22# -> wMinWord8X32 0# 22#
  23# -> wMinWord8X32 0# 23#
  24# -> wMinWord8X32 0# 24#
  25# -> wMinWord8X32 0# 25#
  26# -> wMinWord8X32 0# 26#
  27# -> wMinWord8X32 0# 27#
  28# -> wMinWord8X32 0# 28#
  29# -> wMinWord8X32 0# 29#
  30# -> wMinWord8X32 0# 30#
  31# -> wMinWord8X32 0# 31#
  32# -> wMinWord8X32 0# 32#
  33# -> wMinWord8X32 0# 33#
  34# -> wMinWord8X32 0# 34#
  35# -> wMinWord8X32 0# 35#
  36# -> wMinWord8X32 0# 36#
  37# -> wMinWord8X32 0# 37#
  38# -> wMinWord8X32 0# 38#
  39# -> wMinWord8X32 0# 39#
  40# -> wMinWord8X32 0# 40#
  41# -> wMinWord8X32 0# 41#
  42# -> wMinWord8X32 0# 42#
  43# -> wMinWord8X32 0# 43#
  44# -> wMinWord8X32 0# 44#
  45# -> wMinWord8X32 0# 45#
  46# -> wMinWord8X32 0# 46#
  47# -> wMinWord8X32 0# 47#
  48# -> wMinWord8X32 0# 48#
  49# -> wMinWord8X32 0# 49#
  50# -> wMinWord8X32 0# 50#
  51# -> wMinWord8X32 0# 51#
  52# -> wMinWord8X32 0# 52#
  53# -> wMinWord8X32 0# 53#
  54# -> wMinWord8X32 0# 54#
  55# -> wMinWord8X32 0# 55#
  56# -> wMinWord8X32 0# 56#
  57# -> wMinWord8X32 0# 57#
  58# -> wMinWord8X32 0# 58#
  59# -> wMinWord8X32 0# 59#
  60# -> wMinWord8X32 0# 60#
  61# -> wMinWord8X32 0# 61#
  62# -> wMinWord8X32 0# 62#
  63# -> wMinWord8X32 0# 63#
  64# -> wMinWord8X32 1# 0#
  65# -> wMinWord8X32 1# 1#
  66# -> wMinWord8X32 1# 2#
  67# -> wMinWord8X32 1# 3#
  68# -> wMinWord8X32 1# 4#
  69# -> wMinWord8X32 1# 5#
  70# -> wMinWord8X32 1# 6#
  71# -> wMinWord8X32 1# 7#
  72# -> wMinWord8X32 1# 8#
  73# -> wMinWord8X32 1# 9#
  74# -> wMinWord8X32 1# 10#
  75# -> wMinWord8X32 1# 11#
  76# -> wMinWord8X32 1# 12#
  77# -> wMinWord8X32 1# 13#
  78# -> wMinWord8X32 1# 14#
  79# -> wMinWord8X32 1# 15#
  80# -> wMinWord8X32 1# 16#
  81# -> wMinWord8X32 1# 17#
  82# -> wMinWord8X32 1# 18#
  83# -> wMinWord8X32 1# 19#
  84# -> wMinWord8X32 1# 20#
  85# -> wMinWord8X32 1# 21#
  86# -> wMinWord8X32 1# 22#
  87# -> wMinWord8X32 1# 23#
  88# -> wMinWord8X32 1# 24#
  89# -> wMinWord8X32 1# 25#
  90# -> wMinWord8X32 1# 26#
  91# -> wMinWord8X32 1# 27#
  92# -> wMinWord8X32 1# 28#
  93# -> wMinWord8X32 1# 29#
  94# -> wMinWord8X32 1# 30#
  95# -> wMinWord8X32 1# 31#
  96# -> wMinWord8X32 1# 32#
  97# -> wMinWord8X32 1# 33#
  98# -> wMinWord8X32 1# 34#
  99# -> wMinWord8X32 1# 35#
  100# -> wMinWord8X32 1# 36#
  101# -> wMinWord8X32 1# 37#
  102# -> wMinWord8X32 1# 38#
  103# -> wMinWord8X32 1# 39#
  104# -> wMinWord8X32 1# 40#
  105# -> wMinWord8X32 1# 41#
  106# -> wMinWord8X32 1# 42#
  107# -> wMinWord8X32 1# 43#
  108# -> wMinWord8X32 1# 44#
  109# -> wMinWord8X32 1# 45#
  110# -> wMinWord8X32 1# 46#
  111# -> wMinWord8X32 1# 47#
  112# -> wMinWord8X32 1# 48#
  113# -> wMinWord8X32 1# 49#
  114# -> wMinWord8X32 1# 50#
  115# -> wMinWord8X32 1# 51#
  116# -> wMinWord8X32 1# 52#
  117# -> wMinWord8X32 1# 53#
  118# -> wMinWord8X32 1# 54#
  119# -> wMinWord8X32 1# 55#
  120# -> wMinWord8X32 1# 56#
  121# -> wMinWord8X32 1# 57#
  122# -> wMinWord8X32 1# 58#
  123# -> wMinWord8X32 1# 59#
  124# -> wMinWord8X32 1# 60#
  125# -> wMinWord8X32 1# 61#
  126# -> wMinWord8X32 1# 62#
  127# -> wMinWord8X32 1# 63#
  128# -> wMinWord8X32 2# 0#
  129# -> wMinWord8X32 2# 1#
  130# -> wMinWord8X32 2# 2#
  131# -> wMinWord8X32 2# 3#
  132# -> wMinWord8X32 2# 4#
  133# -> wMinWord8X32 2# 5#
  134# -> wMinWord8X32 2# 6#
  135# -> wMinWord8X32 2# 7#
  136# -> wMinWord8X32 2# 8#
  137# -> wMinWord8X32 2# 9#
  138# -> wMinWord8X32 2# 10#
  139# -> wMinWord8X32 2# 11#
  140# -> wMinWord8X32 2# 12#
  141# -> wMinWord8X32 2# 13#
  142# -> wMinWord8X32 2# 14#
  143# -> wMinWord8X32 2# 15#
  144# -> wMinWord8X32 2# 16#
  145# -> wMinWord8X32 2# 17#
  146# -> wMinWord8X32 2# 18#
  147# -> wMinWord8X32 2# 19#
  148# -> wMinWord8X32 2# 20#
  149# -> wMinWord8X32 2# 21#
  150# -> wMinWord8X32 2# 22#
  151# -> wMinWord8X32 2# 23#
  152# -> wMinWord8X32 2# 24#
  153# -> wMinWord8X32 2# 25#
  154# -> wMinWord8X32 2# 26#
  155# -> wMinWord8X32 2# 27#
  156# -> wMinWord8X32 2# 28#
  157# -> wMinWord8X32 2# 29#
  158# -> wMinWord8X32 2# 30#
  159# -> wMinWord8X32 2# 31#
  160# -> wMinWord8X32 2# 32#
  161# -> wMinWord8X32 2# 33#
  162# -> wMinWord8X32 2# 34#
  163# -> wMinWord8X32 2# 35#
  164# -> wMinWord8X32 2# 36#
  165# -> wMinWord8X32 2# 37#
  166# -> wMinWord8X32 2# 38#
  167# -> wMinWord8X32 2# 39#
  168# -> wMinWord8X32 2# 40#
  169# -> wMinWord8X32 2# 41#
  170# -> wMinWord8X32 2# 42#
  171# -> wMinWord8X32 2# 43#
  172# -> wMinWord8X32 2# 44#
  173# -> wMinWord8X32 2# 45#
  174# -> wMinWord8X32 2# 46#
  175# -> wMinWord8X32 2# 47#
  176# -> wMinWord8X32 2# 48#
  177# -> wMinWord8X32 2# 49#
  178# -> wMinWord8X32 2# 50#
  179# -> wMinWord8X32 2# 51#
  180# -> wMinWord8X32 2# 52#
  181# -> wMinWord8X32 2# 53#
  182# -> wMinWord8X32 2# 54#
  183# -> wMinWord8X32 2# 55#
  184# -> wMinWord8X32 2# 56#
  185# -> wMinWord8X32 2# 57#
  186# -> wMinWord8X32 2# 58#
  187# -> wMinWord8X32 2# 59#
  188# -> wMinWord8X32 2# 60#
  189# -> wMinWord8X32 2# 61#
  190# -> wMinWord8X32 2# 62#
  191# -> wMinWord8X32 2# 63#
  192# -> wMinWord8X32 3# 0#
  193# -> wMinWord8X32 3# 1#
  194# -> wMinWord8X32 3# 2#
  195# -> wMinWord8X32 3# 3#
  196# -> wMinWord8X32 3# 4#
  197# -> wMinWord8X32 3# 5#
  198# -> wMinWord8X32 3# 6#
  199# -> wMinWord8X32 3# 7#
  200# -> wMinWord8X32 3# 8#
  201# -> wMinWord8X32 3# 9#
  202# -> wMinWord8X32 3# 10#
  203# -> wMinWord8X32 3# 11#
  204# -> wMinWord8X32 3# 12#
  205# -> wMinWord8X32 3# 13#
  206# -> wMinWord8X32 3# 14#
  207# -> wMinWord8X32 3# 15#
  208# -> wMinWord8X32 3# 16#
  209# -> wMinWord8X32 3# 17#
  210# -> wMinWord8X32 3# 18#
  211# -> wMinWord8X32 3# 19#
  212# -> wMinWord8X32 3# 20#
  213# -> wMinWord8X32 3# 21#
  214# -> wMinWord8X32 3# 22#
  215# -> wMinWord8X32 3# 23#
  216# -> wMinWord8X32 3# 24#
  217# -> wMinWord8X32 3# 25#
  218# -> wMinWord8X32 3# 26#
  219# -> wMinWord8X32 3# 27#
  220# -> wMinWord8X32 3# 28#
  221# -> wMinWord8X32 3# 29#
  222# -> wMinWord8X32 3# 30#
  223# -> wMinWord8X32 3# 31#
  224# -> wMinWord8X32 3# 32#
  225# -> wMinWord8X32 3# 33#
  226# -> wMinWord8X32 3# 34#
  227# -> wMinWord8X32 3# 35#
  228# -> wMinWord8X32 3# 36#
  229# -> wMinWord8X32 3# 37#
  230# -> wMinWord8X32 3# 38#
  231# -> wMinWord8X32 3# 39#
  232# -> wMinWord8X32 3# 40#
  233# -> wMinWord8X32 3# 41#
  234# -> wMinWord8X32 3# 42#
  235# -> wMinWord8X32 3# 43#
  236# -> wMinWord8X32 3# 44#
  237# -> wMinWord8X32 3# 45#
  238# -> wMinWord8X32 3# 46#
  239# -> wMinWord8X32 3# 47#
  240# -> wMinWord8X32 3# 48#
  241# -> wMinWord8X32 3# 49#
  242# -> wMinWord8X32 3# 50#
  243# -> wMinWord8X32 3# 51#
  244# -> wMinWord8X32 3# 52#
  245# -> wMinWord8X32 3# 53#
  246# -> wMinWord8X32 3# 54#
  247# -> wMinWord8X32 3# 55#
  248# -> wMinWord8X32 3# 56#
  249# -> wMinWord8X32 3# 57#
  250# -> wMinWord8X32 3# 58#
  251# -> wMinWord8X32 3# 59#
  252# -> wMinWord8X32 3# 60#
  253# -> wMinWord8X32 3# 61#
  254# -> wMinWord8X32 3# 62#
  255# -> wMinWord8X32 3# 63#
  256# -> wMaxWord8X32 0# 0#
  257# -> wMaxWord8X32 0# 1#
  258# -> wMaxWord8X32 0# 2#
  259# -> wMaxWord8X32 0# 3#
  260# -> wMaxWord8X32 0# 4#
  261# -> wMaxWord8X32 0# 5#
  262# -> wMaxWord8X32 0# 6#
  263# -> wMaxWord8X32 0# 7#
  264# -> wMaxWord8X32 0# 8#
  265# -> wMaxWord8X32 0# 9#
  266# -> wMaxWord8X32 0# 10#
  267# -> wMaxWord8X32 0# 11#
  268# -> wMaxWord8X32 0# 12#
  269# -> wMaxWord8X32 0# 13#
  270# -> wMaxWord8X32 0# 14#
  271# -> wMaxWord8X32 0# 15#
  272# -> wMaxWord8X32 0# 16#
  273# -> wMaxWord8X32 0# 17#
  274# -> wMaxWord8X32 0# 18#
  275# -> wMaxWord8X32 0# 19#
  276# -> wMaxWord8X32 0# 20#
  277# -> wMaxWord8X32 0# 21#
  278# -> wMaxWord8X32 0# 22#
  279# -> wMaxWord8X32 0# 23#
  280# -> wMaxWord8X32 0# 24#
  281# -> wMaxWord8X32 0# 25#
  282# -> wMaxWord8X32 0# 26#
  283# -> wMaxWord8X32 0# 27#
  284# -> wMaxWord8X32 0# 28#
  285# -> wMaxWord8X32 0# 29#
  286# -> wMaxWord8X32 0# 30#
  287# -> wMaxWord8X32 0# 31#
  288# -> wMaxWord8X32 0# 32#
  289# -> wMaxWord8X32 0# 33#
  290# -> wMaxWord8X32 0# 34#
  291# -> wMaxWord8X32 0# 35#
  292# -> wMaxWord8X32 0# 36#
  293# -> wMaxWord8X32 0# 37#
  294# -> wMaxWord8X32 0# 38#
  295# -> wMaxWord8X32 0# 39#
  296# -> wMaxWord8X32 0# 40#
  297# -> wMaxWord8X32 0# 41#
  298# -> wMaxWord8X32 0# 42#
  299# -> wMaxWord8X32 0# 43#
  300# -> wMaxWord8X32 0# 44#
  301# -> wMaxWord8X32 0# 45#
  302# -> wMaxWord8X32 0# 46#
  303# -> wMaxWord8X32 0# 47#
  304# -> wMaxWord8X32 0# 48#
  305# -> wMaxWord8X32 0# 49#
  306# -> wMaxWord8X32 0# 50#
  307# -> wMaxWord8X32 0# 51#
  308# -> wMaxWord8X32 0# 52#
  309# -> wMaxWord8X32 0# 53#
  310# -> wMaxWord8X32 0# 54#
  311# -> wMaxWord8X32 0# 55#
  312# -> wMaxWord8X32 0# 56#
  313# -> wMaxWord8X32 0# 57#
  314# -> wMaxWord8X32 0# 58#
  315# -> wMaxWord8X32 0# 59#
  316# -> wMaxWord8X32 0# 60#
  317# -> wMaxWord8X32 0# 61#
  318# -> wMaxWord8X32 0# 62#
  319# -> wMaxWord8X32 0# 63#
  320# -> wMaxWord8X32 1# 0#
  321# -> wMaxWord8X32 1# 1#
  322# -> wMaxWord8X32 1# 2#
  323# -> wMaxWord8X32 1# 3#
  324# -> wMaxWord8X32 1# 4#
  325# -> wMaxWord8X32 1# 5#
  326# -> wMaxWord8X32 1# 6#
  327# -> wMaxWord8X32 1# 7#
  328# -> wMaxWord8X32 1# 8#
  329# -> wMaxWord8X32 1# 9#
  330# -> wMaxWord8X32 1# 10#
  331# -> wMaxWord8X32 1# 11#
  332# -> wMaxWord8X32 1# 12#
  333# -> wMaxWord8X32 1# 13#
  334# -> wMaxWord8X32 1# 14#
  335# -> wMaxWord8X32 1# 15#
  336# -> wMaxWord8X32 1# 16#
  337# -> wMaxWord8X32 1# 17#
  338# -> wMaxWord8X32 1# 18#
  339# -> wMaxWord8X32 1# 19#
  340# -> wMaxWord8X32 1# 20#
  341# -> wMaxWord8X32 1# 21#
  342# -> wMaxWord8X32 1# 22#
  343# -> wMaxWord8X32 1# 23#
  344# -> wMaxWord8X32 1# 24#
  345# -> wMaxWord8X32 1# 25#
  346# -> wMaxWord8X32 1# 26#
  347# -> wMaxWord8X32 1# 27#
  348# -> wMaxWord8X32 1# 28#
  349# -> wMaxWord8X32 1# 29#
  350# -> wMaxWord8X32 1# 30#
  351# -> wMaxWord8X32 1# 31#
  352# -> wMaxWord8X32 1# 32#
  353# -> wMaxWord8X32 1# 33#
  354# -> wMaxWord8X32 1# 34#
  355# -> wMaxWord8X32 1# 35#
  356# -> wMaxWord8X32 1# 36#
  357# -> wMaxWord8X32 1# 37#
  358# -> wMaxWord8X32 1# 38#
  359# -> wMaxWord8X32 1# 39#
  360# -> wMaxWord8X32 1# 40#
  361# -> wMaxWord8X32 1# 41#
  362# -> wMaxWord8X32 1# 42#
  363# -> wMaxWord8X32 1# 43#
  364# -> wMaxWord8X32 1# 44#
  365# -> wMaxWord8X32 1# 45#
  366# -> wMaxWord8X32 1# 46#
  367# -> wMaxWord8X32 1# 47#
  368# -> wMaxWord8X32 1# 48#
  369# -> wMaxWord8X32 1# 49#
  370# -> wMaxWord8X32 1# 50#
  371# -> wMaxWord8X32 1# 51#
  372# -> wMaxWord8X32 1# 52#
  373# -> wMaxWord8X32 1# 53#
  374# -> wMaxWord8X32 1# 54#
  375# -> wMaxWord8X32 1# 55#
  376# -> wMaxWord8X32 1# 56#
  377# -> wMaxWord8X32 1# 57#
  378# -> wMaxWord8X32 1# 58#
  379# -> wMaxWord8X32 1# 59#
  380# -> wMaxWord8X32 1# 60#
  381# -> wMaxWord8X32 1# 61#
  382# -> wMaxWord8X32 1# 62#
  383# -> wMaxWord8X32 1# 63#
  384# -> wMaxWord8X32 2# 0#
  385# -> wMaxWord8X32 2# 1#
  386# -> wMaxWord8X32 2# 2#
  387# -> wMaxWord8X32 2# 3#
  388# -> wMaxWord8X32 2# 4#
  389# -> wMaxWord8X32 2# 5#
  390# -> wMaxWord8X32 2# 6#
  391# -> wMaxWord8X32 2# 7#
  392# -> wMaxWord8X32 2# 8#
  393# -> wMaxWord8X32 2# 9#
  394# -> wMaxWord8X32 2# 10#
  395# -> wMaxWord8X32 2# 11#
  396# -> wMaxWord8X32 2# 12#
  397# -> wMaxWord8X32 2# 13#
  398# -> wMaxWord8X32 2# 14#
  399# -> wMaxWord8X32 2# 15#
  400# -> wMaxWord8X32 2# 16#
  401# -> wMaxWord8X32 2# 17#
  402# -> wMaxWord8X32 2# 18#
  403# -> wMaxWord8X32 2# 19#
  404# -> wMaxWord8X32 2# 20#
  405# -> wMaxWord8X32 2# 21#
  406# -> wMaxWord8X32 2# 22#
  407# -> wMaxWord8X32 2# 23#
  408# -> wMaxWord8X32 2# 24#
  409# -> wMaxWord8X32 2# 25#
  410# -> wMaxWord8X32 2# 26#
  411# -> wMaxWord8X32 2# 27#
  412# -> wMaxWord8X32 2# 28#
  413# -> wMaxWord8X32 2# 29#
  414# -> wMaxWord8X32 2# 30#
  415# -> wMaxWord8X32 2# 31#
  416# -> wMaxWord8X32 2# 32#
  417# -> wMaxWord8X32 2# 33#
  418# -> wMaxWord8X32 2# 34#
  419# -> wMaxWord8X32 2# 35#
  420# -> wMaxWord8X32 2# 36#
  421# -> wMaxWord8X32 2# 37#
  422# -> wMaxWord8X32 2# 38#
  423# -> wMaxWord8X32 2# 39#
  424# -> wMaxWord8X32 2# 40#
  425# -> wMaxWord8X32 2# 41#
  426# -> wMaxWord8X32 2# 42#
  427# -> wMaxWord8X32 2# 43#
  428# -> wMaxWord8X32 2# 44#
  429# -> wMaxWord8X32 2# 45#
  430# -> wMaxWord8X32 2# 46#
  431# -> wMaxWord8X32 2# 47#
  432# -> wMaxWord8X32 2# 48#
  433# -> wMaxWord8X32 2# 49#
  434# -> wMaxWord8X32 2# 50#
  435# -> wMaxWord8X32 2# 51#
  436# -> wMaxWord8X32 2# 52#
  437# -> wMaxWord8X32 2# 53#
  438# -> wMaxWord8X32 2# 54#
  439# -> wMaxWord8X32 2# 55#
  440# -> wMaxWord8X32 2# 56#
  441# -> wMaxWord8X32 2# 57#
  442# -> wMaxWord8X32 2# 58#
  443# -> wMaxWord8X32 2# 59#
  444# -> wMaxWord8X32 2# 60#
  445# -> wMaxWord8X32 2# 61#
  446# -> wMaxWord8X32 2# 62#
  447# -> wMaxWord8X32 2# 63#
  448# -> wMaxWord8X32 3# 0#
  449# -> wMaxWord8X32 3# 1#
  450# -> wMaxWord8X32 3# 2#
  451# -> wMaxWord8X32 3# 3#
  452# -> wMaxWord8X32 3# 4#
  453# -> wMaxWord8X32 3# 5#
  454# -> wMaxWord8X32 3# 6#
  455# -> wMaxWord8X32 3# 7#
  456# -> wMaxWord8X32 3# 8#
  457# -> wMaxWord8X32 3# 9#
  458# -> wMaxWord8X32 3# 10#
  459# -> wMaxWord8X32 3# 11#
  460# -> wMaxWord8X32 3# 12#
  461# -> wMaxWord8X32 3# 13#
  462# -> wMaxWord8X32 3# 14#
  463# -> wMaxWord8X32 3# 15#
  464# -> wMaxWord8X32 3# 16#
  465# -> wMaxWord8X32 3# 17#
  466# -> wMaxWord8X32 3# 18#
  467# -> wMaxWord8X32 3# 19#
  468# -> wMaxWord8X32 3# 20#
  469# -> wMaxWord8X32 3# 21#
  470# -> wMaxWord8X32 3# 22#
  471# -> wMaxWord8X32 3# 23#
  472# -> wMaxWord8X32 3# 24#
  473# -> wMaxWord8X32 3# 25#
  474# -> wMaxWord8X32 3# 26#
  475# -> wMaxWord8X32 3# 27#
  476# -> wMaxWord8X32 3# 28#
  477# -> wMaxWord8X32 3# 29#
  478# -> wMaxWord8X32 3# 30#
  479# -> wMaxWord8X32 3# 31#
  480# -> wMaxWord8X32 3# 32#
  481# -> wMaxWord8X32 3# 33#
  482# -> wMaxWord8X32 3# 34#
  483# -> wMaxWord8X32 3# 35#
  484# -> wMaxWord8X32 3# 36#
  485# -> wMaxWord8X32 3# 37#
  486# -> wMaxWord8X32 3# 38#
  487# -> wMaxWord8X32 3# 39#
  488# -> wMaxWord8X32 3# 40#
  489# -> wMaxWord8X32 3# 41#
  490# -> wMaxWord8X32 3# 42#
  491# -> wMaxWord8X32 3# 43#
  492# -> wMaxWord8X32 3# 44#
  493# -> wMaxWord8X32 3# 45#
  494# -> wMaxWord8X32 3# 46#
  495# -> wMaxWord8X32 3# 47#
  496# -> wMaxWord8X32 3# 48#
  497# -> wMaxWord8X32 3# 49#
  498# -> wMaxWord8X32 3# 50#
  499# -> wMaxWord8X32 3# 51#
  500# -> wMaxWord8X32 3# 52#
  501# -> wMaxWord8X32 3# 53#
  502# -> wMaxWord8X32 3# 54#
  503# -> wMaxWord8X32 3# 55#
  504# -> wMaxWord8X32 3# 56#
  505# -> wMaxWord8X32 3# 57#
  506# -> wMaxWord8X32 3# 58#
  507# -> wMaxWord8X32 3# 59#
  508# -> wMaxWord8X32 3# 60#
  509# -> wMaxWord8X32 3# 61#
  510# -> wMaxWord8X32 3# 62#
  511# -> wMaxWord8X32 3# 63#
  _ -> -1#
