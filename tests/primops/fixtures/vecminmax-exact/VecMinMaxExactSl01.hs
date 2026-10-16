-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 01/30: shape Int8X32 (shape index 1,
-- 32 lanes, 4 cases). Covers full-corpus global rows 256-767
-- (512 vector rows: local 0-511 select min then max exactly as the
-- committed full entry arms for global 256-511 and
-- 512-767; local 512 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 1, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl01 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 512

-- wMinInt8X32: local cases 0-255 (global 256-511)
-- wMaxInt8X32: local cases 256-511 (global 512-767)

bSelAInt8X32 :: Int# -> Int# -> Word#
bSelAInt8X32 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X32 :: Int# -> Int# -> Word#
bSelBInt8X32 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt8X32 #-}
wMinInt8X32 :: Int# -> Int# -> Int#
wMinInt8X32 c s =
  case unpackInt8X32# (minInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bSelAInt8X32 c 0#)), intToInt8# (word2Int# (bSelAInt8X32 c 1#)), intToInt8# (word2Int# (bSelAInt8X32 c 2#)), intToInt8# (word2Int# (bSelAInt8X32 c 3#)), intToInt8# (word2Int# (bSelAInt8X32 c 4#)), intToInt8# (word2Int# (bSelAInt8X32 c 5#)), intToInt8# (word2Int# (bSelAInt8X32 c 6#)), intToInt8# (word2Int# (bSelAInt8X32 c 7#)), intToInt8# (word2Int# (bSelAInt8X32 c 8#)), intToInt8# (word2Int# (bSelAInt8X32 c 9#)), intToInt8# (word2Int# (bSelAInt8X32 c 10#)), intToInt8# (word2Int# (bSelAInt8X32 c 11#)), intToInt8# (word2Int# (bSelAInt8X32 c 12#)), intToInt8# (word2Int# (bSelAInt8X32 c 13#)), intToInt8# (word2Int# (bSelAInt8X32 c 14#)), intToInt8# (word2Int# (bSelAInt8X32 c 15#)), intToInt8# (word2Int# (bSelAInt8X32 c 16#)), intToInt8# (word2Int# (bSelAInt8X32 c 17#)), intToInt8# (word2Int# (bSelAInt8X32 c 18#)), intToInt8# (word2Int# (bSelAInt8X32 c 19#)), intToInt8# (word2Int# (bSelAInt8X32 c 20#)), intToInt8# (word2Int# (bSelAInt8X32 c 21#)), intToInt8# (word2Int# (bSelAInt8X32 c 22#)), intToInt8# (word2Int# (bSelAInt8X32 c 23#)), intToInt8# (word2Int# (bSelAInt8X32 c 24#)), intToInt8# (word2Int# (bSelAInt8X32 c 25#)), intToInt8# (word2Int# (bSelAInt8X32 c 26#)), intToInt8# (word2Int# (bSelAInt8X32 c 27#)), intToInt8# (word2Int# (bSelAInt8X32 c 28#)), intToInt8# (word2Int# (bSelAInt8X32 c 29#)), intToInt8# (word2Int# (bSelAInt8X32 c 30#)), intToInt8# (word2Int# (bSelAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bSelBInt8X32 c 0#)), intToInt8# (word2Int# (bSelBInt8X32 c 1#)), intToInt8# (word2Int# (bSelBInt8X32 c 2#)), intToInt8# (word2Int# (bSelBInt8X32 c 3#)), intToInt8# (word2Int# (bSelBInt8X32 c 4#)), intToInt8# (word2Int# (bSelBInt8X32 c 5#)), intToInt8# (word2Int# (bSelBInt8X32 c 6#)), intToInt8# (word2Int# (bSelBInt8X32 c 7#)), intToInt8# (word2Int# (bSelBInt8X32 c 8#)), intToInt8# (word2Int# (bSelBInt8X32 c 9#)), intToInt8# (word2Int# (bSelBInt8X32 c 10#)), intToInt8# (word2Int# (bSelBInt8X32 c 11#)), intToInt8# (word2Int# (bSelBInt8X32 c 12#)), intToInt8# (word2Int# (bSelBInt8X32 c 13#)), intToInt8# (word2Int# (bSelBInt8X32 c 14#)), intToInt8# (word2Int# (bSelBInt8X32 c 15#)), intToInt8# (word2Int# (bSelBInt8X32 c 16#)), intToInt8# (word2Int# (bSelBInt8X32 c 17#)), intToInt8# (word2Int# (bSelBInt8X32 c 18#)), intToInt8# (word2Int# (bSelBInt8X32 c 19#)), intToInt8# (word2Int# (bSelBInt8X32 c 20#)), intToInt8# (word2Int# (bSelBInt8X32 c 21#)), intToInt8# (word2Int# (bSelBInt8X32 c 22#)), intToInt8# (word2Int# (bSelBInt8X32 c 23#)), intToInt8# (word2Int# (bSelBInt8X32 c 24#)), intToInt8# (word2Int# (bSelBInt8X32 c 25#)), intToInt8# (word2Int# (bSelBInt8X32 c 26#)), intToInt8# (word2Int# (bSelBInt8X32 c 27#)), intToInt8# (word2Int# (bSelBInt8X32 c 28#)), intToInt8# (word2Int# (bSelBInt8X32 c 29#)), intToInt8# (word2Int# (bSelBInt8X32 c 30#)), intToInt8# (word2Int# (bSelBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt8X32 #-}
wMaxInt8X32 :: Int# -> Int# -> Int#
wMaxInt8X32 c s =
  case unpackInt8X32# (maxInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bSelAInt8X32 c 0#)), intToInt8# (word2Int# (bSelAInt8X32 c 1#)), intToInt8# (word2Int# (bSelAInt8X32 c 2#)), intToInt8# (word2Int# (bSelAInt8X32 c 3#)), intToInt8# (word2Int# (bSelAInt8X32 c 4#)), intToInt8# (word2Int# (bSelAInt8X32 c 5#)), intToInt8# (word2Int# (bSelAInt8X32 c 6#)), intToInt8# (word2Int# (bSelAInt8X32 c 7#)), intToInt8# (word2Int# (bSelAInt8X32 c 8#)), intToInt8# (word2Int# (bSelAInt8X32 c 9#)), intToInt8# (word2Int# (bSelAInt8X32 c 10#)), intToInt8# (word2Int# (bSelAInt8X32 c 11#)), intToInt8# (word2Int# (bSelAInt8X32 c 12#)), intToInt8# (word2Int# (bSelAInt8X32 c 13#)), intToInt8# (word2Int# (bSelAInt8X32 c 14#)), intToInt8# (word2Int# (bSelAInt8X32 c 15#)), intToInt8# (word2Int# (bSelAInt8X32 c 16#)), intToInt8# (word2Int# (bSelAInt8X32 c 17#)), intToInt8# (word2Int# (bSelAInt8X32 c 18#)), intToInt8# (word2Int# (bSelAInt8X32 c 19#)), intToInt8# (word2Int# (bSelAInt8X32 c 20#)), intToInt8# (word2Int# (bSelAInt8X32 c 21#)), intToInt8# (word2Int# (bSelAInt8X32 c 22#)), intToInt8# (word2Int# (bSelAInt8X32 c 23#)), intToInt8# (word2Int# (bSelAInt8X32 c 24#)), intToInt8# (word2Int# (bSelAInt8X32 c 25#)), intToInt8# (word2Int# (bSelAInt8X32 c 26#)), intToInt8# (word2Int# (bSelAInt8X32 c 27#)), intToInt8# (word2Int# (bSelAInt8X32 c 28#)), intToInt8# (word2Int# (bSelAInt8X32 c 29#)), intToInt8# (word2Int# (bSelAInt8X32 c 30#)), intToInt8# (word2Int# (bSelAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bSelBInt8X32 c 0#)), intToInt8# (word2Int# (bSelBInt8X32 c 1#)), intToInt8# (word2Int# (bSelBInt8X32 c 2#)), intToInt8# (word2Int# (bSelBInt8X32 c 3#)), intToInt8# (word2Int# (bSelBInt8X32 c 4#)), intToInt8# (word2Int# (bSelBInt8X32 c 5#)), intToInt8# (word2Int# (bSelBInt8X32 c 6#)), intToInt8# (word2Int# (bSelBInt8X32 c 7#)), intToInt8# (word2Int# (bSelBInt8X32 c 8#)), intToInt8# (word2Int# (bSelBInt8X32 c 9#)), intToInt8# (word2Int# (bSelBInt8X32 c 10#)), intToInt8# (word2Int# (bSelBInt8X32 c 11#)), intToInt8# (word2Int# (bSelBInt8X32 c 12#)), intToInt8# (word2Int# (bSelBInt8X32 c 13#)), intToInt8# (word2Int# (bSelBInt8X32 c 14#)), intToInt8# (word2Int# (bSelBInt8X32 c 15#)), intToInt8# (word2Int# (bSelBInt8X32 c 16#)), intToInt8# (word2Int# (bSelBInt8X32 c 17#)), intToInt8# (word2Int# (bSelBInt8X32 c 18#)), intToInt8# (word2Int# (bSelBInt8X32 c 19#)), intToInt8# (word2Int# (bSelBInt8X32 c 20#)), intToInt8# (word2Int# (bSelBInt8X32 c 21#)), intToInt8# (word2Int# (bSelBInt8X32 c 22#)), intToInt8# (word2Int# (bSelBInt8X32 c 23#)), intToInt8# (word2Int# (bSelBInt8X32 c 24#)), intToInt8# (word2Int# (bSelBInt8X32 c 25#)), intToInt8# (word2Int# (bSelBInt8X32 c 26#)), intToInt8# (word2Int# (bSelBInt8X32 c 27#)), intToInt8# (word2Int# (bSelBInt8X32 c 28#)), intToInt8# (word2Int# (bSelBInt8X32 c 29#)), intToInt8# (word2Int# (bSelBInt8X32 c 30#)), intToInt8# (word2Int# (bSelBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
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
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt8X32 0# 0#
  1# -> wMinInt8X32 0# 1#
  2# -> wMinInt8X32 0# 2#
  3# -> wMinInt8X32 0# 3#
  4# -> wMinInt8X32 0# 4#
  5# -> wMinInt8X32 0# 5#
  6# -> wMinInt8X32 0# 6#
  7# -> wMinInt8X32 0# 7#
  8# -> wMinInt8X32 0# 8#
  9# -> wMinInt8X32 0# 9#
  10# -> wMinInt8X32 0# 10#
  11# -> wMinInt8X32 0# 11#
  12# -> wMinInt8X32 0# 12#
  13# -> wMinInt8X32 0# 13#
  14# -> wMinInt8X32 0# 14#
  15# -> wMinInt8X32 0# 15#
  16# -> wMinInt8X32 0# 16#
  17# -> wMinInt8X32 0# 17#
  18# -> wMinInt8X32 0# 18#
  19# -> wMinInt8X32 0# 19#
  20# -> wMinInt8X32 0# 20#
  21# -> wMinInt8X32 0# 21#
  22# -> wMinInt8X32 0# 22#
  23# -> wMinInt8X32 0# 23#
  24# -> wMinInt8X32 0# 24#
  25# -> wMinInt8X32 0# 25#
  26# -> wMinInt8X32 0# 26#
  27# -> wMinInt8X32 0# 27#
  28# -> wMinInt8X32 0# 28#
  29# -> wMinInt8X32 0# 29#
  30# -> wMinInt8X32 0# 30#
  31# -> wMinInt8X32 0# 31#
  32# -> wMinInt8X32 0# 32#
  33# -> wMinInt8X32 0# 33#
  34# -> wMinInt8X32 0# 34#
  35# -> wMinInt8X32 0# 35#
  36# -> wMinInt8X32 0# 36#
  37# -> wMinInt8X32 0# 37#
  38# -> wMinInt8X32 0# 38#
  39# -> wMinInt8X32 0# 39#
  40# -> wMinInt8X32 0# 40#
  41# -> wMinInt8X32 0# 41#
  42# -> wMinInt8X32 0# 42#
  43# -> wMinInt8X32 0# 43#
  44# -> wMinInt8X32 0# 44#
  45# -> wMinInt8X32 0# 45#
  46# -> wMinInt8X32 0# 46#
  47# -> wMinInt8X32 0# 47#
  48# -> wMinInt8X32 0# 48#
  49# -> wMinInt8X32 0# 49#
  50# -> wMinInt8X32 0# 50#
  51# -> wMinInt8X32 0# 51#
  52# -> wMinInt8X32 0# 52#
  53# -> wMinInt8X32 0# 53#
  54# -> wMinInt8X32 0# 54#
  55# -> wMinInt8X32 0# 55#
  56# -> wMinInt8X32 0# 56#
  57# -> wMinInt8X32 0# 57#
  58# -> wMinInt8X32 0# 58#
  59# -> wMinInt8X32 0# 59#
  60# -> wMinInt8X32 0# 60#
  61# -> wMinInt8X32 0# 61#
  62# -> wMinInt8X32 0# 62#
  63# -> wMinInt8X32 0# 63#
  64# -> wMinInt8X32 1# 0#
  65# -> wMinInt8X32 1# 1#
  66# -> wMinInt8X32 1# 2#
  67# -> wMinInt8X32 1# 3#
  68# -> wMinInt8X32 1# 4#
  69# -> wMinInt8X32 1# 5#
  70# -> wMinInt8X32 1# 6#
  71# -> wMinInt8X32 1# 7#
  72# -> wMinInt8X32 1# 8#
  73# -> wMinInt8X32 1# 9#
  74# -> wMinInt8X32 1# 10#
  75# -> wMinInt8X32 1# 11#
  76# -> wMinInt8X32 1# 12#
  77# -> wMinInt8X32 1# 13#
  78# -> wMinInt8X32 1# 14#
  79# -> wMinInt8X32 1# 15#
  80# -> wMinInt8X32 1# 16#
  81# -> wMinInt8X32 1# 17#
  82# -> wMinInt8X32 1# 18#
  83# -> wMinInt8X32 1# 19#
  84# -> wMinInt8X32 1# 20#
  85# -> wMinInt8X32 1# 21#
  86# -> wMinInt8X32 1# 22#
  87# -> wMinInt8X32 1# 23#
  88# -> wMinInt8X32 1# 24#
  89# -> wMinInt8X32 1# 25#
  90# -> wMinInt8X32 1# 26#
  91# -> wMinInt8X32 1# 27#
  92# -> wMinInt8X32 1# 28#
  93# -> wMinInt8X32 1# 29#
  94# -> wMinInt8X32 1# 30#
  95# -> wMinInt8X32 1# 31#
  96# -> wMinInt8X32 1# 32#
  97# -> wMinInt8X32 1# 33#
  98# -> wMinInt8X32 1# 34#
  99# -> wMinInt8X32 1# 35#
  100# -> wMinInt8X32 1# 36#
  101# -> wMinInt8X32 1# 37#
  102# -> wMinInt8X32 1# 38#
  103# -> wMinInt8X32 1# 39#
  104# -> wMinInt8X32 1# 40#
  105# -> wMinInt8X32 1# 41#
  106# -> wMinInt8X32 1# 42#
  107# -> wMinInt8X32 1# 43#
  108# -> wMinInt8X32 1# 44#
  109# -> wMinInt8X32 1# 45#
  110# -> wMinInt8X32 1# 46#
  111# -> wMinInt8X32 1# 47#
  112# -> wMinInt8X32 1# 48#
  113# -> wMinInt8X32 1# 49#
  114# -> wMinInt8X32 1# 50#
  115# -> wMinInt8X32 1# 51#
  116# -> wMinInt8X32 1# 52#
  117# -> wMinInt8X32 1# 53#
  118# -> wMinInt8X32 1# 54#
  119# -> wMinInt8X32 1# 55#
  120# -> wMinInt8X32 1# 56#
  121# -> wMinInt8X32 1# 57#
  122# -> wMinInt8X32 1# 58#
  123# -> wMinInt8X32 1# 59#
  124# -> wMinInt8X32 1# 60#
  125# -> wMinInt8X32 1# 61#
  126# -> wMinInt8X32 1# 62#
  127# -> wMinInt8X32 1# 63#
  128# -> wMinInt8X32 2# 0#
  129# -> wMinInt8X32 2# 1#
  130# -> wMinInt8X32 2# 2#
  131# -> wMinInt8X32 2# 3#
  132# -> wMinInt8X32 2# 4#
  133# -> wMinInt8X32 2# 5#
  134# -> wMinInt8X32 2# 6#
  135# -> wMinInt8X32 2# 7#
  136# -> wMinInt8X32 2# 8#
  137# -> wMinInt8X32 2# 9#
  138# -> wMinInt8X32 2# 10#
  139# -> wMinInt8X32 2# 11#
  140# -> wMinInt8X32 2# 12#
  141# -> wMinInt8X32 2# 13#
  142# -> wMinInt8X32 2# 14#
  143# -> wMinInt8X32 2# 15#
  144# -> wMinInt8X32 2# 16#
  145# -> wMinInt8X32 2# 17#
  146# -> wMinInt8X32 2# 18#
  147# -> wMinInt8X32 2# 19#
  148# -> wMinInt8X32 2# 20#
  149# -> wMinInt8X32 2# 21#
  150# -> wMinInt8X32 2# 22#
  151# -> wMinInt8X32 2# 23#
  152# -> wMinInt8X32 2# 24#
  153# -> wMinInt8X32 2# 25#
  154# -> wMinInt8X32 2# 26#
  155# -> wMinInt8X32 2# 27#
  156# -> wMinInt8X32 2# 28#
  157# -> wMinInt8X32 2# 29#
  158# -> wMinInt8X32 2# 30#
  159# -> wMinInt8X32 2# 31#
  160# -> wMinInt8X32 2# 32#
  161# -> wMinInt8X32 2# 33#
  162# -> wMinInt8X32 2# 34#
  163# -> wMinInt8X32 2# 35#
  164# -> wMinInt8X32 2# 36#
  165# -> wMinInt8X32 2# 37#
  166# -> wMinInt8X32 2# 38#
  167# -> wMinInt8X32 2# 39#
  168# -> wMinInt8X32 2# 40#
  169# -> wMinInt8X32 2# 41#
  170# -> wMinInt8X32 2# 42#
  171# -> wMinInt8X32 2# 43#
  172# -> wMinInt8X32 2# 44#
  173# -> wMinInt8X32 2# 45#
  174# -> wMinInt8X32 2# 46#
  175# -> wMinInt8X32 2# 47#
  176# -> wMinInt8X32 2# 48#
  177# -> wMinInt8X32 2# 49#
  178# -> wMinInt8X32 2# 50#
  179# -> wMinInt8X32 2# 51#
  180# -> wMinInt8X32 2# 52#
  181# -> wMinInt8X32 2# 53#
  182# -> wMinInt8X32 2# 54#
  183# -> wMinInt8X32 2# 55#
  184# -> wMinInt8X32 2# 56#
  185# -> wMinInt8X32 2# 57#
  186# -> wMinInt8X32 2# 58#
  187# -> wMinInt8X32 2# 59#
  188# -> wMinInt8X32 2# 60#
  189# -> wMinInt8X32 2# 61#
  190# -> wMinInt8X32 2# 62#
  191# -> wMinInt8X32 2# 63#
  192# -> wMinInt8X32 3# 0#
  193# -> wMinInt8X32 3# 1#
  194# -> wMinInt8X32 3# 2#
  195# -> wMinInt8X32 3# 3#
  196# -> wMinInt8X32 3# 4#
  197# -> wMinInt8X32 3# 5#
  198# -> wMinInt8X32 3# 6#
  199# -> wMinInt8X32 3# 7#
  200# -> wMinInt8X32 3# 8#
  201# -> wMinInt8X32 3# 9#
  202# -> wMinInt8X32 3# 10#
  203# -> wMinInt8X32 3# 11#
  204# -> wMinInt8X32 3# 12#
  205# -> wMinInt8X32 3# 13#
  206# -> wMinInt8X32 3# 14#
  207# -> wMinInt8X32 3# 15#
  208# -> wMinInt8X32 3# 16#
  209# -> wMinInt8X32 3# 17#
  210# -> wMinInt8X32 3# 18#
  211# -> wMinInt8X32 3# 19#
  212# -> wMinInt8X32 3# 20#
  213# -> wMinInt8X32 3# 21#
  214# -> wMinInt8X32 3# 22#
  215# -> wMinInt8X32 3# 23#
  216# -> wMinInt8X32 3# 24#
  217# -> wMinInt8X32 3# 25#
  218# -> wMinInt8X32 3# 26#
  219# -> wMinInt8X32 3# 27#
  220# -> wMinInt8X32 3# 28#
  221# -> wMinInt8X32 3# 29#
  222# -> wMinInt8X32 3# 30#
  223# -> wMinInt8X32 3# 31#
  224# -> wMinInt8X32 3# 32#
  225# -> wMinInt8X32 3# 33#
  226# -> wMinInt8X32 3# 34#
  227# -> wMinInt8X32 3# 35#
  228# -> wMinInt8X32 3# 36#
  229# -> wMinInt8X32 3# 37#
  230# -> wMinInt8X32 3# 38#
  231# -> wMinInt8X32 3# 39#
  232# -> wMinInt8X32 3# 40#
  233# -> wMinInt8X32 3# 41#
  234# -> wMinInt8X32 3# 42#
  235# -> wMinInt8X32 3# 43#
  236# -> wMinInt8X32 3# 44#
  237# -> wMinInt8X32 3# 45#
  238# -> wMinInt8X32 3# 46#
  239# -> wMinInt8X32 3# 47#
  240# -> wMinInt8X32 3# 48#
  241# -> wMinInt8X32 3# 49#
  242# -> wMinInt8X32 3# 50#
  243# -> wMinInt8X32 3# 51#
  244# -> wMinInt8X32 3# 52#
  245# -> wMinInt8X32 3# 53#
  246# -> wMinInt8X32 3# 54#
  247# -> wMinInt8X32 3# 55#
  248# -> wMinInt8X32 3# 56#
  249# -> wMinInt8X32 3# 57#
  250# -> wMinInt8X32 3# 58#
  251# -> wMinInt8X32 3# 59#
  252# -> wMinInt8X32 3# 60#
  253# -> wMinInt8X32 3# 61#
  254# -> wMinInt8X32 3# 62#
  255# -> wMinInt8X32 3# 63#
  256# -> wMaxInt8X32 0# 0#
  257# -> wMaxInt8X32 0# 1#
  258# -> wMaxInt8X32 0# 2#
  259# -> wMaxInt8X32 0# 3#
  260# -> wMaxInt8X32 0# 4#
  261# -> wMaxInt8X32 0# 5#
  262# -> wMaxInt8X32 0# 6#
  263# -> wMaxInt8X32 0# 7#
  264# -> wMaxInt8X32 0# 8#
  265# -> wMaxInt8X32 0# 9#
  266# -> wMaxInt8X32 0# 10#
  267# -> wMaxInt8X32 0# 11#
  268# -> wMaxInt8X32 0# 12#
  269# -> wMaxInt8X32 0# 13#
  270# -> wMaxInt8X32 0# 14#
  271# -> wMaxInt8X32 0# 15#
  272# -> wMaxInt8X32 0# 16#
  273# -> wMaxInt8X32 0# 17#
  274# -> wMaxInt8X32 0# 18#
  275# -> wMaxInt8X32 0# 19#
  276# -> wMaxInt8X32 0# 20#
  277# -> wMaxInt8X32 0# 21#
  278# -> wMaxInt8X32 0# 22#
  279# -> wMaxInt8X32 0# 23#
  280# -> wMaxInt8X32 0# 24#
  281# -> wMaxInt8X32 0# 25#
  282# -> wMaxInt8X32 0# 26#
  283# -> wMaxInt8X32 0# 27#
  284# -> wMaxInt8X32 0# 28#
  285# -> wMaxInt8X32 0# 29#
  286# -> wMaxInt8X32 0# 30#
  287# -> wMaxInt8X32 0# 31#
  288# -> wMaxInt8X32 0# 32#
  289# -> wMaxInt8X32 0# 33#
  290# -> wMaxInt8X32 0# 34#
  291# -> wMaxInt8X32 0# 35#
  292# -> wMaxInt8X32 0# 36#
  293# -> wMaxInt8X32 0# 37#
  294# -> wMaxInt8X32 0# 38#
  295# -> wMaxInt8X32 0# 39#
  296# -> wMaxInt8X32 0# 40#
  297# -> wMaxInt8X32 0# 41#
  298# -> wMaxInt8X32 0# 42#
  299# -> wMaxInt8X32 0# 43#
  300# -> wMaxInt8X32 0# 44#
  301# -> wMaxInt8X32 0# 45#
  302# -> wMaxInt8X32 0# 46#
  303# -> wMaxInt8X32 0# 47#
  304# -> wMaxInt8X32 0# 48#
  305# -> wMaxInt8X32 0# 49#
  306# -> wMaxInt8X32 0# 50#
  307# -> wMaxInt8X32 0# 51#
  308# -> wMaxInt8X32 0# 52#
  309# -> wMaxInt8X32 0# 53#
  310# -> wMaxInt8X32 0# 54#
  311# -> wMaxInt8X32 0# 55#
  312# -> wMaxInt8X32 0# 56#
  313# -> wMaxInt8X32 0# 57#
  314# -> wMaxInt8X32 0# 58#
  315# -> wMaxInt8X32 0# 59#
  316# -> wMaxInt8X32 0# 60#
  317# -> wMaxInt8X32 0# 61#
  318# -> wMaxInt8X32 0# 62#
  319# -> wMaxInt8X32 0# 63#
  320# -> wMaxInt8X32 1# 0#
  321# -> wMaxInt8X32 1# 1#
  322# -> wMaxInt8X32 1# 2#
  323# -> wMaxInt8X32 1# 3#
  324# -> wMaxInt8X32 1# 4#
  325# -> wMaxInt8X32 1# 5#
  326# -> wMaxInt8X32 1# 6#
  327# -> wMaxInt8X32 1# 7#
  328# -> wMaxInt8X32 1# 8#
  329# -> wMaxInt8X32 1# 9#
  330# -> wMaxInt8X32 1# 10#
  331# -> wMaxInt8X32 1# 11#
  332# -> wMaxInt8X32 1# 12#
  333# -> wMaxInt8X32 1# 13#
  334# -> wMaxInt8X32 1# 14#
  335# -> wMaxInt8X32 1# 15#
  336# -> wMaxInt8X32 1# 16#
  337# -> wMaxInt8X32 1# 17#
  338# -> wMaxInt8X32 1# 18#
  339# -> wMaxInt8X32 1# 19#
  340# -> wMaxInt8X32 1# 20#
  341# -> wMaxInt8X32 1# 21#
  342# -> wMaxInt8X32 1# 22#
  343# -> wMaxInt8X32 1# 23#
  344# -> wMaxInt8X32 1# 24#
  345# -> wMaxInt8X32 1# 25#
  346# -> wMaxInt8X32 1# 26#
  347# -> wMaxInt8X32 1# 27#
  348# -> wMaxInt8X32 1# 28#
  349# -> wMaxInt8X32 1# 29#
  350# -> wMaxInt8X32 1# 30#
  351# -> wMaxInt8X32 1# 31#
  352# -> wMaxInt8X32 1# 32#
  353# -> wMaxInt8X32 1# 33#
  354# -> wMaxInt8X32 1# 34#
  355# -> wMaxInt8X32 1# 35#
  356# -> wMaxInt8X32 1# 36#
  357# -> wMaxInt8X32 1# 37#
  358# -> wMaxInt8X32 1# 38#
  359# -> wMaxInt8X32 1# 39#
  360# -> wMaxInt8X32 1# 40#
  361# -> wMaxInt8X32 1# 41#
  362# -> wMaxInt8X32 1# 42#
  363# -> wMaxInt8X32 1# 43#
  364# -> wMaxInt8X32 1# 44#
  365# -> wMaxInt8X32 1# 45#
  366# -> wMaxInt8X32 1# 46#
  367# -> wMaxInt8X32 1# 47#
  368# -> wMaxInt8X32 1# 48#
  369# -> wMaxInt8X32 1# 49#
  370# -> wMaxInt8X32 1# 50#
  371# -> wMaxInt8X32 1# 51#
  372# -> wMaxInt8X32 1# 52#
  373# -> wMaxInt8X32 1# 53#
  374# -> wMaxInt8X32 1# 54#
  375# -> wMaxInt8X32 1# 55#
  376# -> wMaxInt8X32 1# 56#
  377# -> wMaxInt8X32 1# 57#
  378# -> wMaxInt8X32 1# 58#
  379# -> wMaxInt8X32 1# 59#
  380# -> wMaxInt8X32 1# 60#
  381# -> wMaxInt8X32 1# 61#
  382# -> wMaxInt8X32 1# 62#
  383# -> wMaxInt8X32 1# 63#
  384# -> wMaxInt8X32 2# 0#
  385# -> wMaxInt8X32 2# 1#
  386# -> wMaxInt8X32 2# 2#
  387# -> wMaxInt8X32 2# 3#
  388# -> wMaxInt8X32 2# 4#
  389# -> wMaxInt8X32 2# 5#
  390# -> wMaxInt8X32 2# 6#
  391# -> wMaxInt8X32 2# 7#
  392# -> wMaxInt8X32 2# 8#
  393# -> wMaxInt8X32 2# 9#
  394# -> wMaxInt8X32 2# 10#
  395# -> wMaxInt8X32 2# 11#
  396# -> wMaxInt8X32 2# 12#
  397# -> wMaxInt8X32 2# 13#
  398# -> wMaxInt8X32 2# 14#
  399# -> wMaxInt8X32 2# 15#
  400# -> wMaxInt8X32 2# 16#
  401# -> wMaxInt8X32 2# 17#
  402# -> wMaxInt8X32 2# 18#
  403# -> wMaxInt8X32 2# 19#
  404# -> wMaxInt8X32 2# 20#
  405# -> wMaxInt8X32 2# 21#
  406# -> wMaxInt8X32 2# 22#
  407# -> wMaxInt8X32 2# 23#
  408# -> wMaxInt8X32 2# 24#
  409# -> wMaxInt8X32 2# 25#
  410# -> wMaxInt8X32 2# 26#
  411# -> wMaxInt8X32 2# 27#
  412# -> wMaxInt8X32 2# 28#
  413# -> wMaxInt8X32 2# 29#
  414# -> wMaxInt8X32 2# 30#
  415# -> wMaxInt8X32 2# 31#
  416# -> wMaxInt8X32 2# 32#
  417# -> wMaxInt8X32 2# 33#
  418# -> wMaxInt8X32 2# 34#
  419# -> wMaxInt8X32 2# 35#
  420# -> wMaxInt8X32 2# 36#
  421# -> wMaxInt8X32 2# 37#
  422# -> wMaxInt8X32 2# 38#
  423# -> wMaxInt8X32 2# 39#
  424# -> wMaxInt8X32 2# 40#
  425# -> wMaxInt8X32 2# 41#
  426# -> wMaxInt8X32 2# 42#
  427# -> wMaxInt8X32 2# 43#
  428# -> wMaxInt8X32 2# 44#
  429# -> wMaxInt8X32 2# 45#
  430# -> wMaxInt8X32 2# 46#
  431# -> wMaxInt8X32 2# 47#
  432# -> wMaxInt8X32 2# 48#
  433# -> wMaxInt8X32 2# 49#
  434# -> wMaxInt8X32 2# 50#
  435# -> wMaxInt8X32 2# 51#
  436# -> wMaxInt8X32 2# 52#
  437# -> wMaxInt8X32 2# 53#
  438# -> wMaxInt8X32 2# 54#
  439# -> wMaxInt8X32 2# 55#
  440# -> wMaxInt8X32 2# 56#
  441# -> wMaxInt8X32 2# 57#
  442# -> wMaxInt8X32 2# 58#
  443# -> wMaxInt8X32 2# 59#
  444# -> wMaxInt8X32 2# 60#
  445# -> wMaxInt8X32 2# 61#
  446# -> wMaxInt8X32 2# 62#
  447# -> wMaxInt8X32 2# 63#
  448# -> wMaxInt8X32 3# 0#
  449# -> wMaxInt8X32 3# 1#
  450# -> wMaxInt8X32 3# 2#
  451# -> wMaxInt8X32 3# 3#
  452# -> wMaxInt8X32 3# 4#
  453# -> wMaxInt8X32 3# 5#
  454# -> wMaxInt8X32 3# 6#
  455# -> wMaxInt8X32 3# 7#
  456# -> wMaxInt8X32 3# 8#
  457# -> wMaxInt8X32 3# 9#
  458# -> wMaxInt8X32 3# 10#
  459# -> wMaxInt8X32 3# 11#
  460# -> wMaxInt8X32 3# 12#
  461# -> wMaxInt8X32 3# 13#
  462# -> wMaxInt8X32 3# 14#
  463# -> wMaxInt8X32 3# 15#
  464# -> wMaxInt8X32 3# 16#
  465# -> wMaxInt8X32 3# 17#
  466# -> wMaxInt8X32 3# 18#
  467# -> wMaxInt8X32 3# 19#
  468# -> wMaxInt8X32 3# 20#
  469# -> wMaxInt8X32 3# 21#
  470# -> wMaxInt8X32 3# 22#
  471# -> wMaxInt8X32 3# 23#
  472# -> wMaxInt8X32 3# 24#
  473# -> wMaxInt8X32 3# 25#
  474# -> wMaxInt8X32 3# 26#
  475# -> wMaxInt8X32 3# 27#
  476# -> wMaxInt8X32 3# 28#
  477# -> wMaxInt8X32 3# 29#
  478# -> wMaxInt8X32 3# 30#
  479# -> wMaxInt8X32 3# 31#
  480# -> wMaxInt8X32 3# 32#
  481# -> wMaxInt8X32 3# 33#
  482# -> wMaxInt8X32 3# 34#
  483# -> wMaxInt8X32 3# 35#
  484# -> wMaxInt8X32 3# 36#
  485# -> wMaxInt8X32 3# 37#
  486# -> wMaxInt8X32 3# 38#
  487# -> wMaxInt8X32 3# 39#
  488# -> wMaxInt8X32 3# 40#
  489# -> wMaxInt8X32 3# 41#
  490# -> wMaxInt8X32 3# 42#
  491# -> wMaxInt8X32 3# 43#
  492# -> wMaxInt8X32 3# 44#
  493# -> wMaxInt8X32 3# 45#
  494# -> wMaxInt8X32 3# 46#
  495# -> wMaxInt8X32 3# 47#
  496# -> wMaxInt8X32 3# 48#
  497# -> wMaxInt8X32 3# 49#
  498# -> wMaxInt8X32 3# 50#
  499# -> wMaxInt8X32 3# 51#
  500# -> wMaxInt8X32 3# 52#
  501# -> wMaxInt8X32 3# 53#
  502# -> wMaxInt8X32 3# 54#
  503# -> wMaxInt8X32 3# 55#
  504# -> wMaxInt8X32 3# 56#
  505# -> wMaxInt8X32 3# 57#
  506# -> wMaxInt8X32 3# 58#
  507# -> wMaxInt8X32 3# 59#
  508# -> wMaxInt8X32 3# 60#
  509# -> wMaxInt8X32 3# 61#
  510# -> wMaxInt8X32 3# 62#
  511# -> wMaxInt8X32 3# 63#
  _ -> -1#
