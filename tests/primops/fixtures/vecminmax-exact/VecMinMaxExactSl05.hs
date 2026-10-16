-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 05/30: shape Int16X32 (shape index 5,
-- 32 lanes, 4 cases). Covers full-corpus global rows 2176-2687
-- (512 vector rows: local 0-511 select min then max exactly as the
-- committed full entry arms for global 2176-2431 and
-- 2432-2687; local 512 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 5, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl05 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 512

-- wMinInt16X32: local cases 0-255 (global 2176-2431)
-- wMaxInt16X32: local cases 256-511 (global 2432-2687)

bSelAInt16X32 :: Int# -> Int# -> Word#
bSelAInt16X32 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt16X32 :: Int# -> Int# -> Word#
bSelBInt16X32 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt16X32 #-}
wMinInt16X32 :: Int# -> Int# -> Int#
wMinInt16X32 c s =
  case unpackInt16X32# (minInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bSelAInt16X32 c 0#)), intToInt16# (word2Int# (bSelAInt16X32 c 1#)), intToInt16# (word2Int# (bSelAInt16X32 c 2#)), intToInt16# (word2Int# (bSelAInt16X32 c 3#)), intToInt16# (word2Int# (bSelAInt16X32 c 4#)), intToInt16# (word2Int# (bSelAInt16X32 c 5#)), intToInt16# (word2Int# (bSelAInt16X32 c 6#)), intToInt16# (word2Int# (bSelAInt16X32 c 7#)), intToInt16# (word2Int# (bSelAInt16X32 c 8#)), intToInt16# (word2Int# (bSelAInt16X32 c 9#)), intToInt16# (word2Int# (bSelAInt16X32 c 10#)), intToInt16# (word2Int# (bSelAInt16X32 c 11#)), intToInt16# (word2Int# (bSelAInt16X32 c 12#)), intToInt16# (word2Int# (bSelAInt16X32 c 13#)), intToInt16# (word2Int# (bSelAInt16X32 c 14#)), intToInt16# (word2Int# (bSelAInt16X32 c 15#)), intToInt16# (word2Int# (bSelAInt16X32 c 16#)), intToInt16# (word2Int# (bSelAInt16X32 c 17#)), intToInt16# (word2Int# (bSelAInt16X32 c 18#)), intToInt16# (word2Int# (bSelAInt16X32 c 19#)), intToInt16# (word2Int# (bSelAInt16X32 c 20#)), intToInt16# (word2Int# (bSelAInt16X32 c 21#)), intToInt16# (word2Int# (bSelAInt16X32 c 22#)), intToInt16# (word2Int# (bSelAInt16X32 c 23#)), intToInt16# (word2Int# (bSelAInt16X32 c 24#)), intToInt16# (word2Int# (bSelAInt16X32 c 25#)), intToInt16# (word2Int# (bSelAInt16X32 c 26#)), intToInt16# (word2Int# (bSelAInt16X32 c 27#)), intToInt16# (word2Int# (bSelAInt16X32 c 28#)), intToInt16# (word2Int# (bSelAInt16X32 c 29#)), intToInt16# (word2Int# (bSelAInt16X32 c 30#)), intToInt16# (word2Int# (bSelAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bSelBInt16X32 c 0#)), intToInt16# (word2Int# (bSelBInt16X32 c 1#)), intToInt16# (word2Int# (bSelBInt16X32 c 2#)), intToInt16# (word2Int# (bSelBInt16X32 c 3#)), intToInt16# (word2Int# (bSelBInt16X32 c 4#)), intToInt16# (word2Int# (bSelBInt16X32 c 5#)), intToInt16# (word2Int# (bSelBInt16X32 c 6#)), intToInt16# (word2Int# (bSelBInt16X32 c 7#)), intToInt16# (word2Int# (bSelBInt16X32 c 8#)), intToInt16# (word2Int# (bSelBInt16X32 c 9#)), intToInt16# (word2Int# (bSelBInt16X32 c 10#)), intToInt16# (word2Int# (bSelBInt16X32 c 11#)), intToInt16# (word2Int# (bSelBInt16X32 c 12#)), intToInt16# (word2Int# (bSelBInt16X32 c 13#)), intToInt16# (word2Int# (bSelBInt16X32 c 14#)), intToInt16# (word2Int# (bSelBInt16X32 c 15#)), intToInt16# (word2Int# (bSelBInt16X32 c 16#)), intToInt16# (word2Int# (bSelBInt16X32 c 17#)), intToInt16# (word2Int# (bSelBInt16X32 c 18#)), intToInt16# (word2Int# (bSelBInt16X32 c 19#)), intToInt16# (word2Int# (bSelBInt16X32 c 20#)), intToInt16# (word2Int# (bSelBInt16X32 c 21#)), intToInt16# (word2Int# (bSelBInt16X32 c 22#)), intToInt16# (word2Int# (bSelBInt16X32 c 23#)), intToInt16# (word2Int# (bSelBInt16X32 c 24#)), intToInt16# (word2Int# (bSelBInt16X32 c 25#)), intToInt16# (word2Int# (bSelBInt16X32 c 26#)), intToInt16# (word2Int# (bSelBInt16X32 c 27#)), intToInt16# (word2Int# (bSelBInt16X32 c 28#)), intToInt16# (word2Int# (bSelBInt16X32 c 29#)), intToInt16# (word2Int# (bSelBInt16X32 c 30#)), intToInt16# (word2Int# (bSelBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int16ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int16ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int16ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int16ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int16ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int16ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int16ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int16ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int16ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int16ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int16ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int16ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int16ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int16ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int16ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int16ToInt# a31))
        63# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt16X32 #-}
wMaxInt16X32 :: Int# -> Int# -> Int#
wMaxInt16X32 c s =
  case unpackInt16X32# (maxInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bSelAInt16X32 c 0#)), intToInt16# (word2Int# (bSelAInt16X32 c 1#)), intToInt16# (word2Int# (bSelAInt16X32 c 2#)), intToInt16# (word2Int# (bSelAInt16X32 c 3#)), intToInt16# (word2Int# (bSelAInt16X32 c 4#)), intToInt16# (word2Int# (bSelAInt16X32 c 5#)), intToInt16# (word2Int# (bSelAInt16X32 c 6#)), intToInt16# (word2Int# (bSelAInt16X32 c 7#)), intToInt16# (word2Int# (bSelAInt16X32 c 8#)), intToInt16# (word2Int# (bSelAInt16X32 c 9#)), intToInt16# (word2Int# (bSelAInt16X32 c 10#)), intToInt16# (word2Int# (bSelAInt16X32 c 11#)), intToInt16# (word2Int# (bSelAInt16X32 c 12#)), intToInt16# (word2Int# (bSelAInt16X32 c 13#)), intToInt16# (word2Int# (bSelAInt16X32 c 14#)), intToInt16# (word2Int# (bSelAInt16X32 c 15#)), intToInt16# (word2Int# (bSelAInt16X32 c 16#)), intToInt16# (word2Int# (bSelAInt16X32 c 17#)), intToInt16# (word2Int# (bSelAInt16X32 c 18#)), intToInt16# (word2Int# (bSelAInt16X32 c 19#)), intToInt16# (word2Int# (bSelAInt16X32 c 20#)), intToInt16# (word2Int# (bSelAInt16X32 c 21#)), intToInt16# (word2Int# (bSelAInt16X32 c 22#)), intToInt16# (word2Int# (bSelAInt16X32 c 23#)), intToInt16# (word2Int# (bSelAInt16X32 c 24#)), intToInt16# (word2Int# (bSelAInt16X32 c 25#)), intToInt16# (word2Int# (bSelAInt16X32 c 26#)), intToInt16# (word2Int# (bSelAInt16X32 c 27#)), intToInt16# (word2Int# (bSelAInt16X32 c 28#)), intToInt16# (word2Int# (bSelAInt16X32 c 29#)), intToInt16# (word2Int# (bSelAInt16X32 c 30#)), intToInt16# (word2Int# (bSelAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bSelBInt16X32 c 0#)), intToInt16# (word2Int# (bSelBInt16X32 c 1#)), intToInt16# (word2Int# (bSelBInt16X32 c 2#)), intToInt16# (word2Int# (bSelBInt16X32 c 3#)), intToInt16# (word2Int# (bSelBInt16X32 c 4#)), intToInt16# (word2Int# (bSelBInt16X32 c 5#)), intToInt16# (word2Int# (bSelBInt16X32 c 6#)), intToInt16# (word2Int# (bSelBInt16X32 c 7#)), intToInt16# (word2Int# (bSelBInt16X32 c 8#)), intToInt16# (word2Int# (bSelBInt16X32 c 9#)), intToInt16# (word2Int# (bSelBInt16X32 c 10#)), intToInt16# (word2Int# (bSelBInt16X32 c 11#)), intToInt16# (word2Int# (bSelBInt16X32 c 12#)), intToInt16# (word2Int# (bSelBInt16X32 c 13#)), intToInt16# (word2Int# (bSelBInt16X32 c 14#)), intToInt16# (word2Int# (bSelBInt16X32 c 15#)), intToInt16# (word2Int# (bSelBInt16X32 c 16#)), intToInt16# (word2Int# (bSelBInt16X32 c 17#)), intToInt16# (word2Int# (bSelBInt16X32 c 18#)), intToInt16# (word2Int# (bSelBInt16X32 c 19#)), intToInt16# (word2Int# (bSelBInt16X32 c 20#)), intToInt16# (word2Int# (bSelBInt16X32 c 21#)), intToInt16# (word2Int# (bSelBInt16X32 c 22#)), intToInt16# (word2Int# (bSelBInt16X32 c 23#)), intToInt16# (word2Int# (bSelBInt16X32 c 24#)), intToInt16# (word2Int# (bSelBInt16X32 c 25#)), intToInt16# (word2Int# (bSelBInt16X32 c 26#)), intToInt16# (word2Int# (bSelBInt16X32 c 27#)), intToInt16# (word2Int# (bSelBInt16X32 c 28#)), intToInt16# (word2Int# (bSelBInt16X32 c 29#)), intToInt16# (word2Int# (bSelBInt16X32 c 30#)), intToInt16# (word2Int# (bSelBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int16ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int16ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int16ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int16ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int16ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int16ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int16ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int16ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int16ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int16ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int16ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int16ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int16ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int16ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int16ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int16ToInt# a31))
        63# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt16X32 0# 0#
  1# -> wMinInt16X32 0# 1#
  2# -> wMinInt16X32 0# 2#
  3# -> wMinInt16X32 0# 3#
  4# -> wMinInt16X32 0# 4#
  5# -> wMinInt16X32 0# 5#
  6# -> wMinInt16X32 0# 6#
  7# -> wMinInt16X32 0# 7#
  8# -> wMinInt16X32 0# 8#
  9# -> wMinInt16X32 0# 9#
  10# -> wMinInt16X32 0# 10#
  11# -> wMinInt16X32 0# 11#
  12# -> wMinInt16X32 0# 12#
  13# -> wMinInt16X32 0# 13#
  14# -> wMinInt16X32 0# 14#
  15# -> wMinInt16X32 0# 15#
  16# -> wMinInt16X32 0# 16#
  17# -> wMinInt16X32 0# 17#
  18# -> wMinInt16X32 0# 18#
  19# -> wMinInt16X32 0# 19#
  20# -> wMinInt16X32 0# 20#
  21# -> wMinInt16X32 0# 21#
  22# -> wMinInt16X32 0# 22#
  23# -> wMinInt16X32 0# 23#
  24# -> wMinInt16X32 0# 24#
  25# -> wMinInt16X32 0# 25#
  26# -> wMinInt16X32 0# 26#
  27# -> wMinInt16X32 0# 27#
  28# -> wMinInt16X32 0# 28#
  29# -> wMinInt16X32 0# 29#
  30# -> wMinInt16X32 0# 30#
  31# -> wMinInt16X32 0# 31#
  32# -> wMinInt16X32 0# 32#
  33# -> wMinInt16X32 0# 33#
  34# -> wMinInt16X32 0# 34#
  35# -> wMinInt16X32 0# 35#
  36# -> wMinInt16X32 0# 36#
  37# -> wMinInt16X32 0# 37#
  38# -> wMinInt16X32 0# 38#
  39# -> wMinInt16X32 0# 39#
  40# -> wMinInt16X32 0# 40#
  41# -> wMinInt16X32 0# 41#
  42# -> wMinInt16X32 0# 42#
  43# -> wMinInt16X32 0# 43#
  44# -> wMinInt16X32 0# 44#
  45# -> wMinInt16X32 0# 45#
  46# -> wMinInt16X32 0# 46#
  47# -> wMinInt16X32 0# 47#
  48# -> wMinInt16X32 0# 48#
  49# -> wMinInt16X32 0# 49#
  50# -> wMinInt16X32 0# 50#
  51# -> wMinInt16X32 0# 51#
  52# -> wMinInt16X32 0# 52#
  53# -> wMinInt16X32 0# 53#
  54# -> wMinInt16X32 0# 54#
  55# -> wMinInt16X32 0# 55#
  56# -> wMinInt16X32 0# 56#
  57# -> wMinInt16X32 0# 57#
  58# -> wMinInt16X32 0# 58#
  59# -> wMinInt16X32 0# 59#
  60# -> wMinInt16X32 0# 60#
  61# -> wMinInt16X32 0# 61#
  62# -> wMinInt16X32 0# 62#
  63# -> wMinInt16X32 0# 63#
  64# -> wMinInt16X32 1# 0#
  65# -> wMinInt16X32 1# 1#
  66# -> wMinInt16X32 1# 2#
  67# -> wMinInt16X32 1# 3#
  68# -> wMinInt16X32 1# 4#
  69# -> wMinInt16X32 1# 5#
  70# -> wMinInt16X32 1# 6#
  71# -> wMinInt16X32 1# 7#
  72# -> wMinInt16X32 1# 8#
  73# -> wMinInt16X32 1# 9#
  74# -> wMinInt16X32 1# 10#
  75# -> wMinInt16X32 1# 11#
  76# -> wMinInt16X32 1# 12#
  77# -> wMinInt16X32 1# 13#
  78# -> wMinInt16X32 1# 14#
  79# -> wMinInt16X32 1# 15#
  80# -> wMinInt16X32 1# 16#
  81# -> wMinInt16X32 1# 17#
  82# -> wMinInt16X32 1# 18#
  83# -> wMinInt16X32 1# 19#
  84# -> wMinInt16X32 1# 20#
  85# -> wMinInt16X32 1# 21#
  86# -> wMinInt16X32 1# 22#
  87# -> wMinInt16X32 1# 23#
  88# -> wMinInt16X32 1# 24#
  89# -> wMinInt16X32 1# 25#
  90# -> wMinInt16X32 1# 26#
  91# -> wMinInt16X32 1# 27#
  92# -> wMinInt16X32 1# 28#
  93# -> wMinInt16X32 1# 29#
  94# -> wMinInt16X32 1# 30#
  95# -> wMinInt16X32 1# 31#
  96# -> wMinInt16X32 1# 32#
  97# -> wMinInt16X32 1# 33#
  98# -> wMinInt16X32 1# 34#
  99# -> wMinInt16X32 1# 35#
  100# -> wMinInt16X32 1# 36#
  101# -> wMinInt16X32 1# 37#
  102# -> wMinInt16X32 1# 38#
  103# -> wMinInt16X32 1# 39#
  104# -> wMinInt16X32 1# 40#
  105# -> wMinInt16X32 1# 41#
  106# -> wMinInt16X32 1# 42#
  107# -> wMinInt16X32 1# 43#
  108# -> wMinInt16X32 1# 44#
  109# -> wMinInt16X32 1# 45#
  110# -> wMinInt16X32 1# 46#
  111# -> wMinInt16X32 1# 47#
  112# -> wMinInt16X32 1# 48#
  113# -> wMinInt16X32 1# 49#
  114# -> wMinInt16X32 1# 50#
  115# -> wMinInt16X32 1# 51#
  116# -> wMinInt16X32 1# 52#
  117# -> wMinInt16X32 1# 53#
  118# -> wMinInt16X32 1# 54#
  119# -> wMinInt16X32 1# 55#
  120# -> wMinInt16X32 1# 56#
  121# -> wMinInt16X32 1# 57#
  122# -> wMinInt16X32 1# 58#
  123# -> wMinInt16X32 1# 59#
  124# -> wMinInt16X32 1# 60#
  125# -> wMinInt16X32 1# 61#
  126# -> wMinInt16X32 1# 62#
  127# -> wMinInt16X32 1# 63#
  128# -> wMinInt16X32 2# 0#
  129# -> wMinInt16X32 2# 1#
  130# -> wMinInt16X32 2# 2#
  131# -> wMinInt16X32 2# 3#
  132# -> wMinInt16X32 2# 4#
  133# -> wMinInt16X32 2# 5#
  134# -> wMinInt16X32 2# 6#
  135# -> wMinInt16X32 2# 7#
  136# -> wMinInt16X32 2# 8#
  137# -> wMinInt16X32 2# 9#
  138# -> wMinInt16X32 2# 10#
  139# -> wMinInt16X32 2# 11#
  140# -> wMinInt16X32 2# 12#
  141# -> wMinInt16X32 2# 13#
  142# -> wMinInt16X32 2# 14#
  143# -> wMinInt16X32 2# 15#
  144# -> wMinInt16X32 2# 16#
  145# -> wMinInt16X32 2# 17#
  146# -> wMinInt16X32 2# 18#
  147# -> wMinInt16X32 2# 19#
  148# -> wMinInt16X32 2# 20#
  149# -> wMinInt16X32 2# 21#
  150# -> wMinInt16X32 2# 22#
  151# -> wMinInt16X32 2# 23#
  152# -> wMinInt16X32 2# 24#
  153# -> wMinInt16X32 2# 25#
  154# -> wMinInt16X32 2# 26#
  155# -> wMinInt16X32 2# 27#
  156# -> wMinInt16X32 2# 28#
  157# -> wMinInt16X32 2# 29#
  158# -> wMinInt16X32 2# 30#
  159# -> wMinInt16X32 2# 31#
  160# -> wMinInt16X32 2# 32#
  161# -> wMinInt16X32 2# 33#
  162# -> wMinInt16X32 2# 34#
  163# -> wMinInt16X32 2# 35#
  164# -> wMinInt16X32 2# 36#
  165# -> wMinInt16X32 2# 37#
  166# -> wMinInt16X32 2# 38#
  167# -> wMinInt16X32 2# 39#
  168# -> wMinInt16X32 2# 40#
  169# -> wMinInt16X32 2# 41#
  170# -> wMinInt16X32 2# 42#
  171# -> wMinInt16X32 2# 43#
  172# -> wMinInt16X32 2# 44#
  173# -> wMinInt16X32 2# 45#
  174# -> wMinInt16X32 2# 46#
  175# -> wMinInt16X32 2# 47#
  176# -> wMinInt16X32 2# 48#
  177# -> wMinInt16X32 2# 49#
  178# -> wMinInt16X32 2# 50#
  179# -> wMinInt16X32 2# 51#
  180# -> wMinInt16X32 2# 52#
  181# -> wMinInt16X32 2# 53#
  182# -> wMinInt16X32 2# 54#
  183# -> wMinInt16X32 2# 55#
  184# -> wMinInt16X32 2# 56#
  185# -> wMinInt16X32 2# 57#
  186# -> wMinInt16X32 2# 58#
  187# -> wMinInt16X32 2# 59#
  188# -> wMinInt16X32 2# 60#
  189# -> wMinInt16X32 2# 61#
  190# -> wMinInt16X32 2# 62#
  191# -> wMinInt16X32 2# 63#
  192# -> wMinInt16X32 3# 0#
  193# -> wMinInt16X32 3# 1#
  194# -> wMinInt16X32 3# 2#
  195# -> wMinInt16X32 3# 3#
  196# -> wMinInt16X32 3# 4#
  197# -> wMinInt16X32 3# 5#
  198# -> wMinInt16X32 3# 6#
  199# -> wMinInt16X32 3# 7#
  200# -> wMinInt16X32 3# 8#
  201# -> wMinInt16X32 3# 9#
  202# -> wMinInt16X32 3# 10#
  203# -> wMinInt16X32 3# 11#
  204# -> wMinInt16X32 3# 12#
  205# -> wMinInt16X32 3# 13#
  206# -> wMinInt16X32 3# 14#
  207# -> wMinInt16X32 3# 15#
  208# -> wMinInt16X32 3# 16#
  209# -> wMinInt16X32 3# 17#
  210# -> wMinInt16X32 3# 18#
  211# -> wMinInt16X32 3# 19#
  212# -> wMinInt16X32 3# 20#
  213# -> wMinInt16X32 3# 21#
  214# -> wMinInt16X32 3# 22#
  215# -> wMinInt16X32 3# 23#
  216# -> wMinInt16X32 3# 24#
  217# -> wMinInt16X32 3# 25#
  218# -> wMinInt16X32 3# 26#
  219# -> wMinInt16X32 3# 27#
  220# -> wMinInt16X32 3# 28#
  221# -> wMinInt16X32 3# 29#
  222# -> wMinInt16X32 3# 30#
  223# -> wMinInt16X32 3# 31#
  224# -> wMinInt16X32 3# 32#
  225# -> wMinInt16X32 3# 33#
  226# -> wMinInt16X32 3# 34#
  227# -> wMinInt16X32 3# 35#
  228# -> wMinInt16X32 3# 36#
  229# -> wMinInt16X32 3# 37#
  230# -> wMinInt16X32 3# 38#
  231# -> wMinInt16X32 3# 39#
  232# -> wMinInt16X32 3# 40#
  233# -> wMinInt16X32 3# 41#
  234# -> wMinInt16X32 3# 42#
  235# -> wMinInt16X32 3# 43#
  236# -> wMinInt16X32 3# 44#
  237# -> wMinInt16X32 3# 45#
  238# -> wMinInt16X32 3# 46#
  239# -> wMinInt16X32 3# 47#
  240# -> wMinInt16X32 3# 48#
  241# -> wMinInt16X32 3# 49#
  242# -> wMinInt16X32 3# 50#
  243# -> wMinInt16X32 3# 51#
  244# -> wMinInt16X32 3# 52#
  245# -> wMinInt16X32 3# 53#
  246# -> wMinInt16X32 3# 54#
  247# -> wMinInt16X32 3# 55#
  248# -> wMinInt16X32 3# 56#
  249# -> wMinInt16X32 3# 57#
  250# -> wMinInt16X32 3# 58#
  251# -> wMinInt16X32 3# 59#
  252# -> wMinInt16X32 3# 60#
  253# -> wMinInt16X32 3# 61#
  254# -> wMinInt16X32 3# 62#
  255# -> wMinInt16X32 3# 63#
  256# -> wMaxInt16X32 0# 0#
  257# -> wMaxInt16X32 0# 1#
  258# -> wMaxInt16X32 0# 2#
  259# -> wMaxInt16X32 0# 3#
  260# -> wMaxInt16X32 0# 4#
  261# -> wMaxInt16X32 0# 5#
  262# -> wMaxInt16X32 0# 6#
  263# -> wMaxInt16X32 0# 7#
  264# -> wMaxInt16X32 0# 8#
  265# -> wMaxInt16X32 0# 9#
  266# -> wMaxInt16X32 0# 10#
  267# -> wMaxInt16X32 0# 11#
  268# -> wMaxInt16X32 0# 12#
  269# -> wMaxInt16X32 0# 13#
  270# -> wMaxInt16X32 0# 14#
  271# -> wMaxInt16X32 0# 15#
  272# -> wMaxInt16X32 0# 16#
  273# -> wMaxInt16X32 0# 17#
  274# -> wMaxInt16X32 0# 18#
  275# -> wMaxInt16X32 0# 19#
  276# -> wMaxInt16X32 0# 20#
  277# -> wMaxInt16X32 0# 21#
  278# -> wMaxInt16X32 0# 22#
  279# -> wMaxInt16X32 0# 23#
  280# -> wMaxInt16X32 0# 24#
  281# -> wMaxInt16X32 0# 25#
  282# -> wMaxInt16X32 0# 26#
  283# -> wMaxInt16X32 0# 27#
  284# -> wMaxInt16X32 0# 28#
  285# -> wMaxInt16X32 0# 29#
  286# -> wMaxInt16X32 0# 30#
  287# -> wMaxInt16X32 0# 31#
  288# -> wMaxInt16X32 0# 32#
  289# -> wMaxInt16X32 0# 33#
  290# -> wMaxInt16X32 0# 34#
  291# -> wMaxInt16X32 0# 35#
  292# -> wMaxInt16X32 0# 36#
  293# -> wMaxInt16X32 0# 37#
  294# -> wMaxInt16X32 0# 38#
  295# -> wMaxInt16X32 0# 39#
  296# -> wMaxInt16X32 0# 40#
  297# -> wMaxInt16X32 0# 41#
  298# -> wMaxInt16X32 0# 42#
  299# -> wMaxInt16X32 0# 43#
  300# -> wMaxInt16X32 0# 44#
  301# -> wMaxInt16X32 0# 45#
  302# -> wMaxInt16X32 0# 46#
  303# -> wMaxInt16X32 0# 47#
  304# -> wMaxInt16X32 0# 48#
  305# -> wMaxInt16X32 0# 49#
  306# -> wMaxInt16X32 0# 50#
  307# -> wMaxInt16X32 0# 51#
  308# -> wMaxInt16X32 0# 52#
  309# -> wMaxInt16X32 0# 53#
  310# -> wMaxInt16X32 0# 54#
  311# -> wMaxInt16X32 0# 55#
  312# -> wMaxInt16X32 0# 56#
  313# -> wMaxInt16X32 0# 57#
  314# -> wMaxInt16X32 0# 58#
  315# -> wMaxInt16X32 0# 59#
  316# -> wMaxInt16X32 0# 60#
  317# -> wMaxInt16X32 0# 61#
  318# -> wMaxInt16X32 0# 62#
  319# -> wMaxInt16X32 0# 63#
  320# -> wMaxInt16X32 1# 0#
  321# -> wMaxInt16X32 1# 1#
  322# -> wMaxInt16X32 1# 2#
  323# -> wMaxInt16X32 1# 3#
  324# -> wMaxInt16X32 1# 4#
  325# -> wMaxInt16X32 1# 5#
  326# -> wMaxInt16X32 1# 6#
  327# -> wMaxInt16X32 1# 7#
  328# -> wMaxInt16X32 1# 8#
  329# -> wMaxInt16X32 1# 9#
  330# -> wMaxInt16X32 1# 10#
  331# -> wMaxInt16X32 1# 11#
  332# -> wMaxInt16X32 1# 12#
  333# -> wMaxInt16X32 1# 13#
  334# -> wMaxInt16X32 1# 14#
  335# -> wMaxInt16X32 1# 15#
  336# -> wMaxInt16X32 1# 16#
  337# -> wMaxInt16X32 1# 17#
  338# -> wMaxInt16X32 1# 18#
  339# -> wMaxInt16X32 1# 19#
  340# -> wMaxInt16X32 1# 20#
  341# -> wMaxInt16X32 1# 21#
  342# -> wMaxInt16X32 1# 22#
  343# -> wMaxInt16X32 1# 23#
  344# -> wMaxInt16X32 1# 24#
  345# -> wMaxInt16X32 1# 25#
  346# -> wMaxInt16X32 1# 26#
  347# -> wMaxInt16X32 1# 27#
  348# -> wMaxInt16X32 1# 28#
  349# -> wMaxInt16X32 1# 29#
  350# -> wMaxInt16X32 1# 30#
  351# -> wMaxInt16X32 1# 31#
  352# -> wMaxInt16X32 1# 32#
  353# -> wMaxInt16X32 1# 33#
  354# -> wMaxInt16X32 1# 34#
  355# -> wMaxInt16X32 1# 35#
  356# -> wMaxInt16X32 1# 36#
  357# -> wMaxInt16X32 1# 37#
  358# -> wMaxInt16X32 1# 38#
  359# -> wMaxInt16X32 1# 39#
  360# -> wMaxInt16X32 1# 40#
  361# -> wMaxInt16X32 1# 41#
  362# -> wMaxInt16X32 1# 42#
  363# -> wMaxInt16X32 1# 43#
  364# -> wMaxInt16X32 1# 44#
  365# -> wMaxInt16X32 1# 45#
  366# -> wMaxInt16X32 1# 46#
  367# -> wMaxInt16X32 1# 47#
  368# -> wMaxInt16X32 1# 48#
  369# -> wMaxInt16X32 1# 49#
  370# -> wMaxInt16X32 1# 50#
  371# -> wMaxInt16X32 1# 51#
  372# -> wMaxInt16X32 1# 52#
  373# -> wMaxInt16X32 1# 53#
  374# -> wMaxInt16X32 1# 54#
  375# -> wMaxInt16X32 1# 55#
  376# -> wMaxInt16X32 1# 56#
  377# -> wMaxInt16X32 1# 57#
  378# -> wMaxInt16X32 1# 58#
  379# -> wMaxInt16X32 1# 59#
  380# -> wMaxInt16X32 1# 60#
  381# -> wMaxInt16X32 1# 61#
  382# -> wMaxInt16X32 1# 62#
  383# -> wMaxInt16X32 1# 63#
  384# -> wMaxInt16X32 2# 0#
  385# -> wMaxInt16X32 2# 1#
  386# -> wMaxInt16X32 2# 2#
  387# -> wMaxInt16X32 2# 3#
  388# -> wMaxInt16X32 2# 4#
  389# -> wMaxInt16X32 2# 5#
  390# -> wMaxInt16X32 2# 6#
  391# -> wMaxInt16X32 2# 7#
  392# -> wMaxInt16X32 2# 8#
  393# -> wMaxInt16X32 2# 9#
  394# -> wMaxInt16X32 2# 10#
  395# -> wMaxInt16X32 2# 11#
  396# -> wMaxInt16X32 2# 12#
  397# -> wMaxInt16X32 2# 13#
  398# -> wMaxInt16X32 2# 14#
  399# -> wMaxInt16X32 2# 15#
  400# -> wMaxInt16X32 2# 16#
  401# -> wMaxInt16X32 2# 17#
  402# -> wMaxInt16X32 2# 18#
  403# -> wMaxInt16X32 2# 19#
  404# -> wMaxInt16X32 2# 20#
  405# -> wMaxInt16X32 2# 21#
  406# -> wMaxInt16X32 2# 22#
  407# -> wMaxInt16X32 2# 23#
  408# -> wMaxInt16X32 2# 24#
  409# -> wMaxInt16X32 2# 25#
  410# -> wMaxInt16X32 2# 26#
  411# -> wMaxInt16X32 2# 27#
  412# -> wMaxInt16X32 2# 28#
  413# -> wMaxInt16X32 2# 29#
  414# -> wMaxInt16X32 2# 30#
  415# -> wMaxInt16X32 2# 31#
  416# -> wMaxInt16X32 2# 32#
  417# -> wMaxInt16X32 2# 33#
  418# -> wMaxInt16X32 2# 34#
  419# -> wMaxInt16X32 2# 35#
  420# -> wMaxInt16X32 2# 36#
  421# -> wMaxInt16X32 2# 37#
  422# -> wMaxInt16X32 2# 38#
  423# -> wMaxInt16X32 2# 39#
  424# -> wMaxInt16X32 2# 40#
  425# -> wMaxInt16X32 2# 41#
  426# -> wMaxInt16X32 2# 42#
  427# -> wMaxInt16X32 2# 43#
  428# -> wMaxInt16X32 2# 44#
  429# -> wMaxInt16X32 2# 45#
  430# -> wMaxInt16X32 2# 46#
  431# -> wMaxInt16X32 2# 47#
  432# -> wMaxInt16X32 2# 48#
  433# -> wMaxInt16X32 2# 49#
  434# -> wMaxInt16X32 2# 50#
  435# -> wMaxInt16X32 2# 51#
  436# -> wMaxInt16X32 2# 52#
  437# -> wMaxInt16X32 2# 53#
  438# -> wMaxInt16X32 2# 54#
  439# -> wMaxInt16X32 2# 55#
  440# -> wMaxInt16X32 2# 56#
  441# -> wMaxInt16X32 2# 57#
  442# -> wMaxInt16X32 2# 58#
  443# -> wMaxInt16X32 2# 59#
  444# -> wMaxInt16X32 2# 60#
  445# -> wMaxInt16X32 2# 61#
  446# -> wMaxInt16X32 2# 62#
  447# -> wMaxInt16X32 2# 63#
  448# -> wMaxInt16X32 3# 0#
  449# -> wMaxInt16X32 3# 1#
  450# -> wMaxInt16X32 3# 2#
  451# -> wMaxInt16X32 3# 3#
  452# -> wMaxInt16X32 3# 4#
  453# -> wMaxInt16X32 3# 5#
  454# -> wMaxInt16X32 3# 6#
  455# -> wMaxInt16X32 3# 7#
  456# -> wMaxInt16X32 3# 8#
  457# -> wMaxInt16X32 3# 9#
  458# -> wMaxInt16X32 3# 10#
  459# -> wMaxInt16X32 3# 11#
  460# -> wMaxInt16X32 3# 12#
  461# -> wMaxInt16X32 3# 13#
  462# -> wMaxInt16X32 3# 14#
  463# -> wMaxInt16X32 3# 15#
  464# -> wMaxInt16X32 3# 16#
  465# -> wMaxInt16X32 3# 17#
  466# -> wMaxInt16X32 3# 18#
  467# -> wMaxInt16X32 3# 19#
  468# -> wMaxInt16X32 3# 20#
  469# -> wMaxInt16X32 3# 21#
  470# -> wMaxInt16X32 3# 22#
  471# -> wMaxInt16X32 3# 23#
  472# -> wMaxInt16X32 3# 24#
  473# -> wMaxInt16X32 3# 25#
  474# -> wMaxInt16X32 3# 26#
  475# -> wMaxInt16X32 3# 27#
  476# -> wMaxInt16X32 3# 28#
  477# -> wMaxInt16X32 3# 29#
  478# -> wMaxInt16X32 3# 30#
  479# -> wMaxInt16X32 3# 31#
  480# -> wMaxInt16X32 3# 32#
  481# -> wMaxInt16X32 3# 33#
  482# -> wMaxInt16X32 3# 34#
  483# -> wMaxInt16X32 3# 35#
  484# -> wMaxInt16X32 3# 36#
  485# -> wMaxInt16X32 3# 37#
  486# -> wMaxInt16X32 3# 38#
  487# -> wMaxInt16X32 3# 39#
  488# -> wMaxInt16X32 3# 40#
  489# -> wMaxInt16X32 3# 41#
  490# -> wMaxInt16X32 3# 42#
  491# -> wMaxInt16X32 3# 43#
  492# -> wMaxInt16X32 3# 44#
  493# -> wMaxInt16X32 3# 45#
  494# -> wMaxInt16X32 3# 46#
  495# -> wMaxInt16X32 3# 47#
  496# -> wMaxInt16X32 3# 48#
  497# -> wMaxInt16X32 3# 49#
  498# -> wMaxInt16X32 3# 50#
  499# -> wMaxInt16X32 3# 51#
  500# -> wMaxInt16X32 3# 52#
  501# -> wMaxInt16X32 3# 53#
  502# -> wMaxInt16X32 3# 54#
  503# -> wMaxInt16X32 3# 55#
  504# -> wMaxInt16X32 3# 56#
  505# -> wMaxInt16X32 3# 57#
  506# -> wMaxInt16X32 3# 58#
  507# -> wMaxInt16X32 3# 59#
  508# -> wMaxInt16X32 3# 60#
  509# -> wMaxInt16X32 3# 61#
  510# -> wMaxInt16X32 3# 62#
  511# -> wMaxInt16X32 3# 63#
  _ -> -1#
