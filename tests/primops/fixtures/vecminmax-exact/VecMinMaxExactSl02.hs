-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 02/30: shape Int8X64 (shape index 2,
-- 64 lanes, 4 cases). Covers full-corpus global rows 768-1791
-- (1024 vector rows: local 0-1023 select min then max exactly as the
-- committed full entry arms for global 768-1279 and
-- 1280-1791; local 1024 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 2, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl02 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 1024

-- wMinInt8X64: local cases 0-511 (global 768-1279)
-- wMaxInt8X64: local cases 512-1023 (global 1280-1791)

bSelAInt8X64 :: Int# -> Int# -> Word#
bSelAInt8X64 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X64 :: Int# -> Int# -> Word#
bSelBInt8X64 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinInt8X64 #-}
wMinInt8X64 :: Int# -> Int# -> Int#
wMinInt8X64 c s =
  case unpackInt8X64# (minInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bSelAInt8X64 c 0#)), intToInt8# (word2Int# (bSelAInt8X64 c 1#)), intToInt8# (word2Int# (bSelAInt8X64 c 2#)), intToInt8# (word2Int# (bSelAInt8X64 c 3#)), intToInt8# (word2Int# (bSelAInt8X64 c 4#)), intToInt8# (word2Int# (bSelAInt8X64 c 5#)), intToInt8# (word2Int# (bSelAInt8X64 c 6#)), intToInt8# (word2Int# (bSelAInt8X64 c 7#)), intToInt8# (word2Int# (bSelAInt8X64 c 8#)), intToInt8# (word2Int# (bSelAInt8X64 c 9#)), intToInt8# (word2Int# (bSelAInt8X64 c 10#)), intToInt8# (word2Int# (bSelAInt8X64 c 11#)), intToInt8# (word2Int# (bSelAInt8X64 c 12#)), intToInt8# (word2Int# (bSelAInt8X64 c 13#)), intToInt8# (word2Int# (bSelAInt8X64 c 14#)), intToInt8# (word2Int# (bSelAInt8X64 c 15#)), intToInt8# (word2Int# (bSelAInt8X64 c 16#)), intToInt8# (word2Int# (bSelAInt8X64 c 17#)), intToInt8# (word2Int# (bSelAInt8X64 c 18#)), intToInt8# (word2Int# (bSelAInt8X64 c 19#)), intToInt8# (word2Int# (bSelAInt8X64 c 20#)), intToInt8# (word2Int# (bSelAInt8X64 c 21#)), intToInt8# (word2Int# (bSelAInt8X64 c 22#)), intToInt8# (word2Int# (bSelAInt8X64 c 23#)), intToInt8# (word2Int# (bSelAInt8X64 c 24#)), intToInt8# (word2Int# (bSelAInt8X64 c 25#)), intToInt8# (word2Int# (bSelAInt8X64 c 26#)), intToInt8# (word2Int# (bSelAInt8X64 c 27#)), intToInt8# (word2Int# (bSelAInt8X64 c 28#)), intToInt8# (word2Int# (bSelAInt8X64 c 29#)), intToInt8# (word2Int# (bSelAInt8X64 c 30#)), intToInt8# (word2Int# (bSelAInt8X64 c 31#)), intToInt8# (word2Int# (bSelAInt8X64 c 32#)), intToInt8# (word2Int# (bSelAInt8X64 c 33#)), intToInt8# (word2Int# (bSelAInt8X64 c 34#)), intToInt8# (word2Int# (bSelAInt8X64 c 35#)), intToInt8# (word2Int# (bSelAInt8X64 c 36#)), intToInt8# (word2Int# (bSelAInt8X64 c 37#)), intToInt8# (word2Int# (bSelAInt8X64 c 38#)), intToInt8# (word2Int# (bSelAInt8X64 c 39#)), intToInt8# (word2Int# (bSelAInt8X64 c 40#)), intToInt8# (word2Int# (bSelAInt8X64 c 41#)), intToInt8# (word2Int# (bSelAInt8X64 c 42#)), intToInt8# (word2Int# (bSelAInt8X64 c 43#)), intToInt8# (word2Int# (bSelAInt8X64 c 44#)), intToInt8# (word2Int# (bSelAInt8X64 c 45#)), intToInt8# (word2Int# (bSelAInt8X64 c 46#)), intToInt8# (word2Int# (bSelAInt8X64 c 47#)), intToInt8# (word2Int# (bSelAInt8X64 c 48#)), intToInt8# (word2Int# (bSelAInt8X64 c 49#)), intToInt8# (word2Int# (bSelAInt8X64 c 50#)), intToInt8# (word2Int# (bSelAInt8X64 c 51#)), intToInt8# (word2Int# (bSelAInt8X64 c 52#)), intToInt8# (word2Int# (bSelAInt8X64 c 53#)), intToInt8# (word2Int# (bSelAInt8X64 c 54#)), intToInt8# (word2Int# (bSelAInt8X64 c 55#)), intToInt8# (word2Int# (bSelAInt8X64 c 56#)), intToInt8# (word2Int# (bSelAInt8X64 c 57#)), intToInt8# (word2Int# (bSelAInt8X64 c 58#)), intToInt8# (word2Int# (bSelAInt8X64 c 59#)), intToInt8# (word2Int# (bSelAInt8X64 c 60#)), intToInt8# (word2Int# (bSelAInt8X64 c 61#)), intToInt8# (word2Int# (bSelAInt8X64 c 62#)), intToInt8# (word2Int# (bSelAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bSelBInt8X64 c 0#)), intToInt8# (word2Int# (bSelBInt8X64 c 1#)), intToInt8# (word2Int# (bSelBInt8X64 c 2#)), intToInt8# (word2Int# (bSelBInt8X64 c 3#)), intToInt8# (word2Int# (bSelBInt8X64 c 4#)), intToInt8# (word2Int# (bSelBInt8X64 c 5#)), intToInt8# (word2Int# (bSelBInt8X64 c 6#)), intToInt8# (word2Int# (bSelBInt8X64 c 7#)), intToInt8# (word2Int# (bSelBInt8X64 c 8#)), intToInt8# (word2Int# (bSelBInt8X64 c 9#)), intToInt8# (word2Int# (bSelBInt8X64 c 10#)), intToInt8# (word2Int# (bSelBInt8X64 c 11#)), intToInt8# (word2Int# (bSelBInt8X64 c 12#)), intToInt8# (word2Int# (bSelBInt8X64 c 13#)), intToInt8# (word2Int# (bSelBInt8X64 c 14#)), intToInt8# (word2Int# (bSelBInt8X64 c 15#)), intToInt8# (word2Int# (bSelBInt8X64 c 16#)), intToInt8# (word2Int# (bSelBInt8X64 c 17#)), intToInt8# (word2Int# (bSelBInt8X64 c 18#)), intToInt8# (word2Int# (bSelBInt8X64 c 19#)), intToInt8# (word2Int# (bSelBInt8X64 c 20#)), intToInt8# (word2Int# (bSelBInt8X64 c 21#)), intToInt8# (word2Int# (bSelBInt8X64 c 22#)), intToInt8# (word2Int# (bSelBInt8X64 c 23#)), intToInt8# (word2Int# (bSelBInt8X64 c 24#)), intToInt8# (word2Int# (bSelBInt8X64 c 25#)), intToInt8# (word2Int# (bSelBInt8X64 c 26#)), intToInt8# (word2Int# (bSelBInt8X64 c 27#)), intToInt8# (word2Int# (bSelBInt8X64 c 28#)), intToInt8# (word2Int# (bSelBInt8X64 c 29#)), intToInt8# (word2Int# (bSelBInt8X64 c 30#)), intToInt8# (word2Int# (bSelBInt8X64 c 31#)), intToInt8# (word2Int# (bSelBInt8X64 c 32#)), intToInt8# (word2Int# (bSelBInt8X64 c 33#)), intToInt8# (word2Int# (bSelBInt8X64 c 34#)), intToInt8# (word2Int# (bSelBInt8X64 c 35#)), intToInt8# (word2Int# (bSelBInt8X64 c 36#)), intToInt8# (word2Int# (bSelBInt8X64 c 37#)), intToInt8# (word2Int# (bSelBInt8X64 c 38#)), intToInt8# (word2Int# (bSelBInt8X64 c 39#)), intToInt8# (word2Int# (bSelBInt8X64 c 40#)), intToInt8# (word2Int# (bSelBInt8X64 c 41#)), intToInt8# (word2Int# (bSelBInt8X64 c 42#)), intToInt8# (word2Int# (bSelBInt8X64 c 43#)), intToInt8# (word2Int# (bSelBInt8X64 c 44#)), intToInt8# (word2Int# (bSelBInt8X64 c 45#)), intToInt8# (word2Int# (bSelBInt8X64 c 46#)), intToInt8# (word2Int# (bSelBInt8X64 c 47#)), intToInt8# (word2Int# (bSelBInt8X64 c 48#)), intToInt8# (word2Int# (bSelBInt8X64 c 49#)), intToInt8# (word2Int# (bSelBInt8X64 c 50#)), intToInt8# (word2Int# (bSelBInt8X64 c 51#)), intToInt8# (word2Int# (bSelBInt8X64 c 52#)), intToInt8# (word2Int# (bSelBInt8X64 c 53#)), intToInt8# (word2Int# (bSelBInt8X64 c 54#)), intToInt8# (word2Int# (bSelBInt8X64 c 55#)), intToInt8# (word2Int# (bSelBInt8X64 c 56#)), intToInt8# (word2Int# (bSelBInt8X64 c 57#)), intToInt8# (word2Int# (bSelBInt8X64 c 58#)), intToInt8# (word2Int# (bSelBInt8X64 c 59#)), intToInt8# (word2Int# (bSelBInt8X64 c 60#)), intToInt8# (word2Int# (bSelBInt8X64 c 61#)), intToInt8# (word2Int# (bSelBInt8X64 c 62#)), intToInt8# (word2Int# (bSelBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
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
        64# -> word2Int# (int2Word# (int8ToInt# a32))
        65# -> 0#
        66# -> word2Int# (int2Word# (int8ToInt# a33))
        67# -> 0#
        68# -> word2Int# (int2Word# (int8ToInt# a34))
        69# -> 0#
        70# -> word2Int# (int2Word# (int8ToInt# a35))
        71# -> 0#
        72# -> word2Int# (int2Word# (int8ToInt# a36))
        73# -> 0#
        74# -> word2Int# (int2Word# (int8ToInt# a37))
        75# -> 0#
        76# -> word2Int# (int2Word# (int8ToInt# a38))
        77# -> 0#
        78# -> word2Int# (int2Word# (int8ToInt# a39))
        79# -> 0#
        80# -> word2Int# (int2Word# (int8ToInt# a40))
        81# -> 0#
        82# -> word2Int# (int2Word# (int8ToInt# a41))
        83# -> 0#
        84# -> word2Int# (int2Word# (int8ToInt# a42))
        85# -> 0#
        86# -> word2Int# (int2Word# (int8ToInt# a43))
        87# -> 0#
        88# -> word2Int# (int2Word# (int8ToInt# a44))
        89# -> 0#
        90# -> word2Int# (int2Word# (int8ToInt# a45))
        91# -> 0#
        92# -> word2Int# (int2Word# (int8ToInt# a46))
        93# -> 0#
        94# -> word2Int# (int2Word# (int8ToInt# a47))
        95# -> 0#
        96# -> word2Int# (int2Word# (int8ToInt# a48))
        97# -> 0#
        98# -> word2Int# (int2Word# (int8ToInt# a49))
        99# -> 0#
        100# -> word2Int# (int2Word# (int8ToInt# a50))
        101# -> 0#
        102# -> word2Int# (int2Word# (int8ToInt# a51))
        103# -> 0#
        104# -> word2Int# (int2Word# (int8ToInt# a52))
        105# -> 0#
        106# -> word2Int# (int2Word# (int8ToInt# a53))
        107# -> 0#
        108# -> word2Int# (int2Word# (int8ToInt# a54))
        109# -> 0#
        110# -> word2Int# (int2Word# (int8ToInt# a55))
        111# -> 0#
        112# -> word2Int# (int2Word# (int8ToInt# a56))
        113# -> 0#
        114# -> word2Int# (int2Word# (int8ToInt# a57))
        115# -> 0#
        116# -> word2Int# (int2Word# (int8ToInt# a58))
        117# -> 0#
        118# -> word2Int# (int2Word# (int8ToInt# a59))
        119# -> 0#
        120# -> word2Int# (int2Word# (int8ToInt# a60))
        121# -> 0#
        122# -> word2Int# (int2Word# (int8ToInt# a61))
        123# -> 0#
        124# -> word2Int# (int2Word# (int8ToInt# a62))
        125# -> 0#
        126# -> word2Int# (int2Word# (int8ToInt# a63))
        127# -> 0#
        _ -> -1#

{-# NOINLINE wMaxInt8X64 #-}
wMaxInt8X64 :: Int# -> Int# -> Int#
wMaxInt8X64 c s =
  case unpackInt8X64# (maxInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bSelAInt8X64 c 0#)), intToInt8# (word2Int# (bSelAInt8X64 c 1#)), intToInt8# (word2Int# (bSelAInt8X64 c 2#)), intToInt8# (word2Int# (bSelAInt8X64 c 3#)), intToInt8# (word2Int# (bSelAInt8X64 c 4#)), intToInt8# (word2Int# (bSelAInt8X64 c 5#)), intToInt8# (word2Int# (bSelAInt8X64 c 6#)), intToInt8# (word2Int# (bSelAInt8X64 c 7#)), intToInt8# (word2Int# (bSelAInt8X64 c 8#)), intToInt8# (word2Int# (bSelAInt8X64 c 9#)), intToInt8# (word2Int# (bSelAInt8X64 c 10#)), intToInt8# (word2Int# (bSelAInt8X64 c 11#)), intToInt8# (word2Int# (bSelAInt8X64 c 12#)), intToInt8# (word2Int# (bSelAInt8X64 c 13#)), intToInt8# (word2Int# (bSelAInt8X64 c 14#)), intToInt8# (word2Int# (bSelAInt8X64 c 15#)), intToInt8# (word2Int# (bSelAInt8X64 c 16#)), intToInt8# (word2Int# (bSelAInt8X64 c 17#)), intToInt8# (word2Int# (bSelAInt8X64 c 18#)), intToInt8# (word2Int# (bSelAInt8X64 c 19#)), intToInt8# (word2Int# (bSelAInt8X64 c 20#)), intToInt8# (word2Int# (bSelAInt8X64 c 21#)), intToInt8# (word2Int# (bSelAInt8X64 c 22#)), intToInt8# (word2Int# (bSelAInt8X64 c 23#)), intToInt8# (word2Int# (bSelAInt8X64 c 24#)), intToInt8# (word2Int# (bSelAInt8X64 c 25#)), intToInt8# (word2Int# (bSelAInt8X64 c 26#)), intToInt8# (word2Int# (bSelAInt8X64 c 27#)), intToInt8# (word2Int# (bSelAInt8X64 c 28#)), intToInt8# (word2Int# (bSelAInt8X64 c 29#)), intToInt8# (word2Int# (bSelAInt8X64 c 30#)), intToInt8# (word2Int# (bSelAInt8X64 c 31#)), intToInt8# (word2Int# (bSelAInt8X64 c 32#)), intToInt8# (word2Int# (bSelAInt8X64 c 33#)), intToInt8# (word2Int# (bSelAInt8X64 c 34#)), intToInt8# (word2Int# (bSelAInt8X64 c 35#)), intToInt8# (word2Int# (bSelAInt8X64 c 36#)), intToInt8# (word2Int# (bSelAInt8X64 c 37#)), intToInt8# (word2Int# (bSelAInt8X64 c 38#)), intToInt8# (word2Int# (bSelAInt8X64 c 39#)), intToInt8# (word2Int# (bSelAInt8X64 c 40#)), intToInt8# (word2Int# (bSelAInt8X64 c 41#)), intToInt8# (word2Int# (bSelAInt8X64 c 42#)), intToInt8# (word2Int# (bSelAInt8X64 c 43#)), intToInt8# (word2Int# (bSelAInt8X64 c 44#)), intToInt8# (word2Int# (bSelAInt8X64 c 45#)), intToInt8# (word2Int# (bSelAInt8X64 c 46#)), intToInt8# (word2Int# (bSelAInt8X64 c 47#)), intToInt8# (word2Int# (bSelAInt8X64 c 48#)), intToInt8# (word2Int# (bSelAInt8X64 c 49#)), intToInt8# (word2Int# (bSelAInt8X64 c 50#)), intToInt8# (word2Int# (bSelAInt8X64 c 51#)), intToInt8# (word2Int# (bSelAInt8X64 c 52#)), intToInt8# (word2Int# (bSelAInt8X64 c 53#)), intToInt8# (word2Int# (bSelAInt8X64 c 54#)), intToInt8# (word2Int# (bSelAInt8X64 c 55#)), intToInt8# (word2Int# (bSelAInt8X64 c 56#)), intToInt8# (word2Int# (bSelAInt8X64 c 57#)), intToInt8# (word2Int# (bSelAInt8X64 c 58#)), intToInt8# (word2Int# (bSelAInt8X64 c 59#)), intToInt8# (word2Int# (bSelAInt8X64 c 60#)), intToInt8# (word2Int# (bSelAInt8X64 c 61#)), intToInt8# (word2Int# (bSelAInt8X64 c 62#)), intToInt8# (word2Int# (bSelAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bSelBInt8X64 c 0#)), intToInt8# (word2Int# (bSelBInt8X64 c 1#)), intToInt8# (word2Int# (bSelBInt8X64 c 2#)), intToInt8# (word2Int# (bSelBInt8X64 c 3#)), intToInt8# (word2Int# (bSelBInt8X64 c 4#)), intToInt8# (word2Int# (bSelBInt8X64 c 5#)), intToInt8# (word2Int# (bSelBInt8X64 c 6#)), intToInt8# (word2Int# (bSelBInt8X64 c 7#)), intToInt8# (word2Int# (bSelBInt8X64 c 8#)), intToInt8# (word2Int# (bSelBInt8X64 c 9#)), intToInt8# (word2Int# (bSelBInt8X64 c 10#)), intToInt8# (word2Int# (bSelBInt8X64 c 11#)), intToInt8# (word2Int# (bSelBInt8X64 c 12#)), intToInt8# (word2Int# (bSelBInt8X64 c 13#)), intToInt8# (word2Int# (bSelBInt8X64 c 14#)), intToInt8# (word2Int# (bSelBInt8X64 c 15#)), intToInt8# (word2Int# (bSelBInt8X64 c 16#)), intToInt8# (word2Int# (bSelBInt8X64 c 17#)), intToInt8# (word2Int# (bSelBInt8X64 c 18#)), intToInt8# (word2Int# (bSelBInt8X64 c 19#)), intToInt8# (word2Int# (bSelBInt8X64 c 20#)), intToInt8# (word2Int# (bSelBInt8X64 c 21#)), intToInt8# (word2Int# (bSelBInt8X64 c 22#)), intToInt8# (word2Int# (bSelBInt8X64 c 23#)), intToInt8# (word2Int# (bSelBInt8X64 c 24#)), intToInt8# (word2Int# (bSelBInt8X64 c 25#)), intToInt8# (word2Int# (bSelBInt8X64 c 26#)), intToInt8# (word2Int# (bSelBInt8X64 c 27#)), intToInt8# (word2Int# (bSelBInt8X64 c 28#)), intToInt8# (word2Int# (bSelBInt8X64 c 29#)), intToInt8# (word2Int# (bSelBInt8X64 c 30#)), intToInt8# (word2Int# (bSelBInt8X64 c 31#)), intToInt8# (word2Int# (bSelBInt8X64 c 32#)), intToInt8# (word2Int# (bSelBInt8X64 c 33#)), intToInt8# (word2Int# (bSelBInt8X64 c 34#)), intToInt8# (word2Int# (bSelBInt8X64 c 35#)), intToInt8# (word2Int# (bSelBInt8X64 c 36#)), intToInt8# (word2Int# (bSelBInt8X64 c 37#)), intToInt8# (word2Int# (bSelBInt8X64 c 38#)), intToInt8# (word2Int# (bSelBInt8X64 c 39#)), intToInt8# (word2Int# (bSelBInt8X64 c 40#)), intToInt8# (word2Int# (bSelBInt8X64 c 41#)), intToInt8# (word2Int# (bSelBInt8X64 c 42#)), intToInt8# (word2Int# (bSelBInt8X64 c 43#)), intToInt8# (word2Int# (bSelBInt8X64 c 44#)), intToInt8# (word2Int# (bSelBInt8X64 c 45#)), intToInt8# (word2Int# (bSelBInt8X64 c 46#)), intToInt8# (word2Int# (bSelBInt8X64 c 47#)), intToInt8# (word2Int# (bSelBInt8X64 c 48#)), intToInt8# (word2Int# (bSelBInt8X64 c 49#)), intToInt8# (word2Int# (bSelBInt8X64 c 50#)), intToInt8# (word2Int# (bSelBInt8X64 c 51#)), intToInt8# (word2Int# (bSelBInt8X64 c 52#)), intToInt8# (word2Int# (bSelBInt8X64 c 53#)), intToInt8# (word2Int# (bSelBInt8X64 c 54#)), intToInt8# (word2Int# (bSelBInt8X64 c 55#)), intToInt8# (word2Int# (bSelBInt8X64 c 56#)), intToInt8# (word2Int# (bSelBInt8X64 c 57#)), intToInt8# (word2Int# (bSelBInt8X64 c 58#)), intToInt8# (word2Int# (bSelBInt8X64 c 59#)), intToInt8# (word2Int# (bSelBInt8X64 c 60#)), intToInt8# (word2Int# (bSelBInt8X64 c 61#)), intToInt8# (word2Int# (bSelBInt8X64 c 62#)), intToInt8# (word2Int# (bSelBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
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
        64# -> word2Int# (int2Word# (int8ToInt# a32))
        65# -> 0#
        66# -> word2Int# (int2Word# (int8ToInt# a33))
        67# -> 0#
        68# -> word2Int# (int2Word# (int8ToInt# a34))
        69# -> 0#
        70# -> word2Int# (int2Word# (int8ToInt# a35))
        71# -> 0#
        72# -> word2Int# (int2Word# (int8ToInt# a36))
        73# -> 0#
        74# -> word2Int# (int2Word# (int8ToInt# a37))
        75# -> 0#
        76# -> word2Int# (int2Word# (int8ToInt# a38))
        77# -> 0#
        78# -> word2Int# (int2Word# (int8ToInt# a39))
        79# -> 0#
        80# -> word2Int# (int2Word# (int8ToInt# a40))
        81# -> 0#
        82# -> word2Int# (int2Word# (int8ToInt# a41))
        83# -> 0#
        84# -> word2Int# (int2Word# (int8ToInt# a42))
        85# -> 0#
        86# -> word2Int# (int2Word# (int8ToInt# a43))
        87# -> 0#
        88# -> word2Int# (int2Word# (int8ToInt# a44))
        89# -> 0#
        90# -> word2Int# (int2Word# (int8ToInt# a45))
        91# -> 0#
        92# -> word2Int# (int2Word# (int8ToInt# a46))
        93# -> 0#
        94# -> word2Int# (int2Word# (int8ToInt# a47))
        95# -> 0#
        96# -> word2Int# (int2Word# (int8ToInt# a48))
        97# -> 0#
        98# -> word2Int# (int2Word# (int8ToInt# a49))
        99# -> 0#
        100# -> word2Int# (int2Word# (int8ToInt# a50))
        101# -> 0#
        102# -> word2Int# (int2Word# (int8ToInt# a51))
        103# -> 0#
        104# -> word2Int# (int2Word# (int8ToInt# a52))
        105# -> 0#
        106# -> word2Int# (int2Word# (int8ToInt# a53))
        107# -> 0#
        108# -> word2Int# (int2Word# (int8ToInt# a54))
        109# -> 0#
        110# -> word2Int# (int2Word# (int8ToInt# a55))
        111# -> 0#
        112# -> word2Int# (int2Word# (int8ToInt# a56))
        113# -> 0#
        114# -> word2Int# (int2Word# (int8ToInt# a57))
        115# -> 0#
        116# -> word2Int# (int2Word# (int8ToInt# a58))
        117# -> 0#
        118# -> word2Int# (int2Word# (int8ToInt# a59))
        119# -> 0#
        120# -> word2Int# (int2Word# (int8ToInt# a60))
        121# -> 0#
        122# -> word2Int# (int2Word# (int8ToInt# a61))
        123# -> 0#
        124# -> word2Int# (int2Word# (int8ToInt# a62))
        125# -> 0#
        126# -> word2Int# (int2Word# (int8ToInt# a63))
        127# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinInt8X64 0# 0#
  1# -> wMinInt8X64 0# 1#
  2# -> wMinInt8X64 0# 2#
  3# -> wMinInt8X64 0# 3#
  4# -> wMinInt8X64 0# 4#
  5# -> wMinInt8X64 0# 5#
  6# -> wMinInt8X64 0# 6#
  7# -> wMinInt8X64 0# 7#
  8# -> wMinInt8X64 0# 8#
  9# -> wMinInt8X64 0# 9#
  10# -> wMinInt8X64 0# 10#
  11# -> wMinInt8X64 0# 11#
  12# -> wMinInt8X64 0# 12#
  13# -> wMinInt8X64 0# 13#
  14# -> wMinInt8X64 0# 14#
  15# -> wMinInt8X64 0# 15#
  16# -> wMinInt8X64 0# 16#
  17# -> wMinInt8X64 0# 17#
  18# -> wMinInt8X64 0# 18#
  19# -> wMinInt8X64 0# 19#
  20# -> wMinInt8X64 0# 20#
  21# -> wMinInt8X64 0# 21#
  22# -> wMinInt8X64 0# 22#
  23# -> wMinInt8X64 0# 23#
  24# -> wMinInt8X64 0# 24#
  25# -> wMinInt8X64 0# 25#
  26# -> wMinInt8X64 0# 26#
  27# -> wMinInt8X64 0# 27#
  28# -> wMinInt8X64 0# 28#
  29# -> wMinInt8X64 0# 29#
  30# -> wMinInt8X64 0# 30#
  31# -> wMinInt8X64 0# 31#
  32# -> wMinInt8X64 0# 32#
  33# -> wMinInt8X64 0# 33#
  34# -> wMinInt8X64 0# 34#
  35# -> wMinInt8X64 0# 35#
  36# -> wMinInt8X64 0# 36#
  37# -> wMinInt8X64 0# 37#
  38# -> wMinInt8X64 0# 38#
  39# -> wMinInt8X64 0# 39#
  40# -> wMinInt8X64 0# 40#
  41# -> wMinInt8X64 0# 41#
  42# -> wMinInt8X64 0# 42#
  43# -> wMinInt8X64 0# 43#
  44# -> wMinInt8X64 0# 44#
  45# -> wMinInt8X64 0# 45#
  46# -> wMinInt8X64 0# 46#
  47# -> wMinInt8X64 0# 47#
  48# -> wMinInt8X64 0# 48#
  49# -> wMinInt8X64 0# 49#
  50# -> wMinInt8X64 0# 50#
  51# -> wMinInt8X64 0# 51#
  52# -> wMinInt8X64 0# 52#
  53# -> wMinInt8X64 0# 53#
  54# -> wMinInt8X64 0# 54#
  55# -> wMinInt8X64 0# 55#
  56# -> wMinInt8X64 0# 56#
  57# -> wMinInt8X64 0# 57#
  58# -> wMinInt8X64 0# 58#
  59# -> wMinInt8X64 0# 59#
  60# -> wMinInt8X64 0# 60#
  61# -> wMinInt8X64 0# 61#
  62# -> wMinInt8X64 0# 62#
  63# -> wMinInt8X64 0# 63#
  64# -> wMinInt8X64 0# 64#
  65# -> wMinInt8X64 0# 65#
  66# -> wMinInt8X64 0# 66#
  67# -> wMinInt8X64 0# 67#
  68# -> wMinInt8X64 0# 68#
  69# -> wMinInt8X64 0# 69#
  70# -> wMinInt8X64 0# 70#
  71# -> wMinInt8X64 0# 71#
  72# -> wMinInt8X64 0# 72#
  73# -> wMinInt8X64 0# 73#
  74# -> wMinInt8X64 0# 74#
  75# -> wMinInt8X64 0# 75#
  76# -> wMinInt8X64 0# 76#
  77# -> wMinInt8X64 0# 77#
  78# -> wMinInt8X64 0# 78#
  79# -> wMinInt8X64 0# 79#
  80# -> wMinInt8X64 0# 80#
  81# -> wMinInt8X64 0# 81#
  82# -> wMinInt8X64 0# 82#
  83# -> wMinInt8X64 0# 83#
  84# -> wMinInt8X64 0# 84#
  85# -> wMinInt8X64 0# 85#
  86# -> wMinInt8X64 0# 86#
  87# -> wMinInt8X64 0# 87#
  88# -> wMinInt8X64 0# 88#
  89# -> wMinInt8X64 0# 89#
  90# -> wMinInt8X64 0# 90#
  91# -> wMinInt8X64 0# 91#
  92# -> wMinInt8X64 0# 92#
  93# -> wMinInt8X64 0# 93#
  94# -> wMinInt8X64 0# 94#
  95# -> wMinInt8X64 0# 95#
  96# -> wMinInt8X64 0# 96#
  97# -> wMinInt8X64 0# 97#
  98# -> wMinInt8X64 0# 98#
  99# -> wMinInt8X64 0# 99#
  100# -> wMinInt8X64 0# 100#
  101# -> wMinInt8X64 0# 101#
  102# -> wMinInt8X64 0# 102#
  103# -> wMinInt8X64 0# 103#
  104# -> wMinInt8X64 0# 104#
  105# -> wMinInt8X64 0# 105#
  106# -> wMinInt8X64 0# 106#
  107# -> wMinInt8X64 0# 107#
  108# -> wMinInt8X64 0# 108#
  109# -> wMinInt8X64 0# 109#
  110# -> wMinInt8X64 0# 110#
  111# -> wMinInt8X64 0# 111#
  112# -> wMinInt8X64 0# 112#
  113# -> wMinInt8X64 0# 113#
  114# -> wMinInt8X64 0# 114#
  115# -> wMinInt8X64 0# 115#
  116# -> wMinInt8X64 0# 116#
  117# -> wMinInt8X64 0# 117#
  118# -> wMinInt8X64 0# 118#
  119# -> wMinInt8X64 0# 119#
  120# -> wMinInt8X64 0# 120#
  121# -> wMinInt8X64 0# 121#
  122# -> wMinInt8X64 0# 122#
  123# -> wMinInt8X64 0# 123#
  124# -> wMinInt8X64 0# 124#
  125# -> wMinInt8X64 0# 125#
  126# -> wMinInt8X64 0# 126#
  127# -> wMinInt8X64 0# 127#
  128# -> wMinInt8X64 1# 0#
  129# -> wMinInt8X64 1# 1#
  130# -> wMinInt8X64 1# 2#
  131# -> wMinInt8X64 1# 3#
  132# -> wMinInt8X64 1# 4#
  133# -> wMinInt8X64 1# 5#
  134# -> wMinInt8X64 1# 6#
  135# -> wMinInt8X64 1# 7#
  136# -> wMinInt8X64 1# 8#
  137# -> wMinInt8X64 1# 9#
  138# -> wMinInt8X64 1# 10#
  139# -> wMinInt8X64 1# 11#
  140# -> wMinInt8X64 1# 12#
  141# -> wMinInt8X64 1# 13#
  142# -> wMinInt8X64 1# 14#
  143# -> wMinInt8X64 1# 15#
  144# -> wMinInt8X64 1# 16#
  145# -> wMinInt8X64 1# 17#
  146# -> wMinInt8X64 1# 18#
  147# -> wMinInt8X64 1# 19#
  148# -> wMinInt8X64 1# 20#
  149# -> wMinInt8X64 1# 21#
  150# -> wMinInt8X64 1# 22#
  151# -> wMinInt8X64 1# 23#
  152# -> wMinInt8X64 1# 24#
  153# -> wMinInt8X64 1# 25#
  154# -> wMinInt8X64 1# 26#
  155# -> wMinInt8X64 1# 27#
  156# -> wMinInt8X64 1# 28#
  157# -> wMinInt8X64 1# 29#
  158# -> wMinInt8X64 1# 30#
  159# -> wMinInt8X64 1# 31#
  160# -> wMinInt8X64 1# 32#
  161# -> wMinInt8X64 1# 33#
  162# -> wMinInt8X64 1# 34#
  163# -> wMinInt8X64 1# 35#
  164# -> wMinInt8X64 1# 36#
  165# -> wMinInt8X64 1# 37#
  166# -> wMinInt8X64 1# 38#
  167# -> wMinInt8X64 1# 39#
  168# -> wMinInt8X64 1# 40#
  169# -> wMinInt8X64 1# 41#
  170# -> wMinInt8X64 1# 42#
  171# -> wMinInt8X64 1# 43#
  172# -> wMinInt8X64 1# 44#
  173# -> wMinInt8X64 1# 45#
  174# -> wMinInt8X64 1# 46#
  175# -> wMinInt8X64 1# 47#
  176# -> wMinInt8X64 1# 48#
  177# -> wMinInt8X64 1# 49#
  178# -> wMinInt8X64 1# 50#
  179# -> wMinInt8X64 1# 51#
  180# -> wMinInt8X64 1# 52#
  181# -> wMinInt8X64 1# 53#
  182# -> wMinInt8X64 1# 54#
  183# -> wMinInt8X64 1# 55#
  184# -> wMinInt8X64 1# 56#
  185# -> wMinInt8X64 1# 57#
  186# -> wMinInt8X64 1# 58#
  187# -> wMinInt8X64 1# 59#
  188# -> wMinInt8X64 1# 60#
  189# -> wMinInt8X64 1# 61#
  190# -> wMinInt8X64 1# 62#
  191# -> wMinInt8X64 1# 63#
  192# -> wMinInt8X64 1# 64#
  193# -> wMinInt8X64 1# 65#
  194# -> wMinInt8X64 1# 66#
  195# -> wMinInt8X64 1# 67#
  196# -> wMinInt8X64 1# 68#
  197# -> wMinInt8X64 1# 69#
  198# -> wMinInt8X64 1# 70#
  199# -> wMinInt8X64 1# 71#
  200# -> wMinInt8X64 1# 72#
  201# -> wMinInt8X64 1# 73#
  202# -> wMinInt8X64 1# 74#
  203# -> wMinInt8X64 1# 75#
  204# -> wMinInt8X64 1# 76#
  205# -> wMinInt8X64 1# 77#
  206# -> wMinInt8X64 1# 78#
  207# -> wMinInt8X64 1# 79#
  208# -> wMinInt8X64 1# 80#
  209# -> wMinInt8X64 1# 81#
  210# -> wMinInt8X64 1# 82#
  211# -> wMinInt8X64 1# 83#
  212# -> wMinInt8X64 1# 84#
  213# -> wMinInt8X64 1# 85#
  214# -> wMinInt8X64 1# 86#
  215# -> wMinInt8X64 1# 87#
  216# -> wMinInt8X64 1# 88#
  217# -> wMinInt8X64 1# 89#
  218# -> wMinInt8X64 1# 90#
  219# -> wMinInt8X64 1# 91#
  220# -> wMinInt8X64 1# 92#
  221# -> wMinInt8X64 1# 93#
  222# -> wMinInt8X64 1# 94#
  223# -> wMinInt8X64 1# 95#
  224# -> wMinInt8X64 1# 96#
  225# -> wMinInt8X64 1# 97#
  226# -> wMinInt8X64 1# 98#
  227# -> wMinInt8X64 1# 99#
  228# -> wMinInt8X64 1# 100#
  229# -> wMinInt8X64 1# 101#
  230# -> wMinInt8X64 1# 102#
  231# -> wMinInt8X64 1# 103#
  232# -> wMinInt8X64 1# 104#
  233# -> wMinInt8X64 1# 105#
  234# -> wMinInt8X64 1# 106#
  235# -> wMinInt8X64 1# 107#
  236# -> wMinInt8X64 1# 108#
  237# -> wMinInt8X64 1# 109#
  238# -> wMinInt8X64 1# 110#
  239# -> wMinInt8X64 1# 111#
  240# -> wMinInt8X64 1# 112#
  241# -> wMinInt8X64 1# 113#
  242# -> wMinInt8X64 1# 114#
  243# -> wMinInt8X64 1# 115#
  244# -> wMinInt8X64 1# 116#
  245# -> wMinInt8X64 1# 117#
  246# -> wMinInt8X64 1# 118#
  247# -> wMinInt8X64 1# 119#
  248# -> wMinInt8X64 1# 120#
  249# -> wMinInt8X64 1# 121#
  250# -> wMinInt8X64 1# 122#
  251# -> wMinInt8X64 1# 123#
  252# -> wMinInt8X64 1# 124#
  253# -> wMinInt8X64 1# 125#
  254# -> wMinInt8X64 1# 126#
  255# -> wMinInt8X64 1# 127#
  256# -> wMinInt8X64 2# 0#
  257# -> wMinInt8X64 2# 1#
  258# -> wMinInt8X64 2# 2#
  259# -> wMinInt8X64 2# 3#
  260# -> wMinInt8X64 2# 4#
  261# -> wMinInt8X64 2# 5#
  262# -> wMinInt8X64 2# 6#
  263# -> wMinInt8X64 2# 7#
  264# -> wMinInt8X64 2# 8#
  265# -> wMinInt8X64 2# 9#
  266# -> wMinInt8X64 2# 10#
  267# -> wMinInt8X64 2# 11#
  268# -> wMinInt8X64 2# 12#
  269# -> wMinInt8X64 2# 13#
  270# -> wMinInt8X64 2# 14#
  271# -> wMinInt8X64 2# 15#
  272# -> wMinInt8X64 2# 16#
  273# -> wMinInt8X64 2# 17#
  274# -> wMinInt8X64 2# 18#
  275# -> wMinInt8X64 2# 19#
  276# -> wMinInt8X64 2# 20#
  277# -> wMinInt8X64 2# 21#
  278# -> wMinInt8X64 2# 22#
  279# -> wMinInt8X64 2# 23#
  280# -> wMinInt8X64 2# 24#
  281# -> wMinInt8X64 2# 25#
  282# -> wMinInt8X64 2# 26#
  283# -> wMinInt8X64 2# 27#
  284# -> wMinInt8X64 2# 28#
  285# -> wMinInt8X64 2# 29#
  286# -> wMinInt8X64 2# 30#
  287# -> wMinInt8X64 2# 31#
  288# -> wMinInt8X64 2# 32#
  289# -> wMinInt8X64 2# 33#
  290# -> wMinInt8X64 2# 34#
  291# -> wMinInt8X64 2# 35#
  292# -> wMinInt8X64 2# 36#
  293# -> wMinInt8X64 2# 37#
  294# -> wMinInt8X64 2# 38#
  295# -> wMinInt8X64 2# 39#
  296# -> wMinInt8X64 2# 40#
  297# -> wMinInt8X64 2# 41#
  298# -> wMinInt8X64 2# 42#
  299# -> wMinInt8X64 2# 43#
  300# -> wMinInt8X64 2# 44#
  301# -> wMinInt8X64 2# 45#
  302# -> wMinInt8X64 2# 46#
  303# -> wMinInt8X64 2# 47#
  304# -> wMinInt8X64 2# 48#
  305# -> wMinInt8X64 2# 49#
  306# -> wMinInt8X64 2# 50#
  307# -> wMinInt8X64 2# 51#
  308# -> wMinInt8X64 2# 52#
  309# -> wMinInt8X64 2# 53#
  310# -> wMinInt8X64 2# 54#
  311# -> wMinInt8X64 2# 55#
  312# -> wMinInt8X64 2# 56#
  313# -> wMinInt8X64 2# 57#
  314# -> wMinInt8X64 2# 58#
  315# -> wMinInt8X64 2# 59#
  316# -> wMinInt8X64 2# 60#
  317# -> wMinInt8X64 2# 61#
  318# -> wMinInt8X64 2# 62#
  319# -> wMinInt8X64 2# 63#
  320# -> wMinInt8X64 2# 64#
  321# -> wMinInt8X64 2# 65#
  322# -> wMinInt8X64 2# 66#
  323# -> wMinInt8X64 2# 67#
  324# -> wMinInt8X64 2# 68#
  325# -> wMinInt8X64 2# 69#
  326# -> wMinInt8X64 2# 70#
  327# -> wMinInt8X64 2# 71#
  328# -> wMinInt8X64 2# 72#
  329# -> wMinInt8X64 2# 73#
  330# -> wMinInt8X64 2# 74#
  331# -> wMinInt8X64 2# 75#
  332# -> wMinInt8X64 2# 76#
  333# -> wMinInt8X64 2# 77#
  334# -> wMinInt8X64 2# 78#
  335# -> wMinInt8X64 2# 79#
  336# -> wMinInt8X64 2# 80#
  337# -> wMinInt8X64 2# 81#
  338# -> wMinInt8X64 2# 82#
  339# -> wMinInt8X64 2# 83#
  340# -> wMinInt8X64 2# 84#
  341# -> wMinInt8X64 2# 85#
  342# -> wMinInt8X64 2# 86#
  343# -> wMinInt8X64 2# 87#
  344# -> wMinInt8X64 2# 88#
  345# -> wMinInt8X64 2# 89#
  346# -> wMinInt8X64 2# 90#
  347# -> wMinInt8X64 2# 91#
  348# -> wMinInt8X64 2# 92#
  349# -> wMinInt8X64 2# 93#
  350# -> wMinInt8X64 2# 94#
  351# -> wMinInt8X64 2# 95#
  352# -> wMinInt8X64 2# 96#
  353# -> wMinInt8X64 2# 97#
  354# -> wMinInt8X64 2# 98#
  355# -> wMinInt8X64 2# 99#
  356# -> wMinInt8X64 2# 100#
  357# -> wMinInt8X64 2# 101#
  358# -> wMinInt8X64 2# 102#
  359# -> wMinInt8X64 2# 103#
  360# -> wMinInt8X64 2# 104#
  361# -> wMinInt8X64 2# 105#
  362# -> wMinInt8X64 2# 106#
  363# -> wMinInt8X64 2# 107#
  364# -> wMinInt8X64 2# 108#
  365# -> wMinInt8X64 2# 109#
  366# -> wMinInt8X64 2# 110#
  367# -> wMinInt8X64 2# 111#
  368# -> wMinInt8X64 2# 112#
  369# -> wMinInt8X64 2# 113#
  370# -> wMinInt8X64 2# 114#
  371# -> wMinInt8X64 2# 115#
  372# -> wMinInt8X64 2# 116#
  373# -> wMinInt8X64 2# 117#
  374# -> wMinInt8X64 2# 118#
  375# -> wMinInt8X64 2# 119#
  376# -> wMinInt8X64 2# 120#
  377# -> wMinInt8X64 2# 121#
  378# -> wMinInt8X64 2# 122#
  379# -> wMinInt8X64 2# 123#
  380# -> wMinInt8X64 2# 124#
  381# -> wMinInt8X64 2# 125#
  382# -> wMinInt8X64 2# 126#
  383# -> wMinInt8X64 2# 127#
  384# -> wMinInt8X64 3# 0#
  385# -> wMinInt8X64 3# 1#
  386# -> wMinInt8X64 3# 2#
  387# -> wMinInt8X64 3# 3#
  388# -> wMinInt8X64 3# 4#
  389# -> wMinInt8X64 3# 5#
  390# -> wMinInt8X64 3# 6#
  391# -> wMinInt8X64 3# 7#
  392# -> wMinInt8X64 3# 8#
  393# -> wMinInt8X64 3# 9#
  394# -> wMinInt8X64 3# 10#
  395# -> wMinInt8X64 3# 11#
  396# -> wMinInt8X64 3# 12#
  397# -> wMinInt8X64 3# 13#
  398# -> wMinInt8X64 3# 14#
  399# -> wMinInt8X64 3# 15#
  400# -> wMinInt8X64 3# 16#
  401# -> wMinInt8X64 3# 17#
  402# -> wMinInt8X64 3# 18#
  403# -> wMinInt8X64 3# 19#
  404# -> wMinInt8X64 3# 20#
  405# -> wMinInt8X64 3# 21#
  406# -> wMinInt8X64 3# 22#
  407# -> wMinInt8X64 3# 23#
  408# -> wMinInt8X64 3# 24#
  409# -> wMinInt8X64 3# 25#
  410# -> wMinInt8X64 3# 26#
  411# -> wMinInt8X64 3# 27#
  412# -> wMinInt8X64 3# 28#
  413# -> wMinInt8X64 3# 29#
  414# -> wMinInt8X64 3# 30#
  415# -> wMinInt8X64 3# 31#
  416# -> wMinInt8X64 3# 32#
  417# -> wMinInt8X64 3# 33#
  418# -> wMinInt8X64 3# 34#
  419# -> wMinInt8X64 3# 35#
  420# -> wMinInt8X64 3# 36#
  421# -> wMinInt8X64 3# 37#
  422# -> wMinInt8X64 3# 38#
  423# -> wMinInt8X64 3# 39#
  424# -> wMinInt8X64 3# 40#
  425# -> wMinInt8X64 3# 41#
  426# -> wMinInt8X64 3# 42#
  427# -> wMinInt8X64 3# 43#
  428# -> wMinInt8X64 3# 44#
  429# -> wMinInt8X64 3# 45#
  430# -> wMinInt8X64 3# 46#
  431# -> wMinInt8X64 3# 47#
  432# -> wMinInt8X64 3# 48#
  433# -> wMinInt8X64 3# 49#
  434# -> wMinInt8X64 3# 50#
  435# -> wMinInt8X64 3# 51#
  436# -> wMinInt8X64 3# 52#
  437# -> wMinInt8X64 3# 53#
  438# -> wMinInt8X64 3# 54#
  439# -> wMinInt8X64 3# 55#
  440# -> wMinInt8X64 3# 56#
  441# -> wMinInt8X64 3# 57#
  442# -> wMinInt8X64 3# 58#
  443# -> wMinInt8X64 3# 59#
  444# -> wMinInt8X64 3# 60#
  445# -> wMinInt8X64 3# 61#
  446# -> wMinInt8X64 3# 62#
  447# -> wMinInt8X64 3# 63#
  448# -> wMinInt8X64 3# 64#
  449# -> wMinInt8X64 3# 65#
  450# -> wMinInt8X64 3# 66#
  451# -> wMinInt8X64 3# 67#
  452# -> wMinInt8X64 3# 68#
  453# -> wMinInt8X64 3# 69#
  454# -> wMinInt8X64 3# 70#
  455# -> wMinInt8X64 3# 71#
  456# -> wMinInt8X64 3# 72#
  457# -> wMinInt8X64 3# 73#
  458# -> wMinInt8X64 3# 74#
  459# -> wMinInt8X64 3# 75#
  460# -> wMinInt8X64 3# 76#
  461# -> wMinInt8X64 3# 77#
  462# -> wMinInt8X64 3# 78#
  463# -> wMinInt8X64 3# 79#
  464# -> wMinInt8X64 3# 80#
  465# -> wMinInt8X64 3# 81#
  466# -> wMinInt8X64 3# 82#
  467# -> wMinInt8X64 3# 83#
  468# -> wMinInt8X64 3# 84#
  469# -> wMinInt8X64 3# 85#
  470# -> wMinInt8X64 3# 86#
  471# -> wMinInt8X64 3# 87#
  472# -> wMinInt8X64 3# 88#
  473# -> wMinInt8X64 3# 89#
  474# -> wMinInt8X64 3# 90#
  475# -> wMinInt8X64 3# 91#
  476# -> wMinInt8X64 3# 92#
  477# -> wMinInt8X64 3# 93#
  478# -> wMinInt8X64 3# 94#
  479# -> wMinInt8X64 3# 95#
  480# -> wMinInt8X64 3# 96#
  481# -> wMinInt8X64 3# 97#
  482# -> wMinInt8X64 3# 98#
  483# -> wMinInt8X64 3# 99#
  484# -> wMinInt8X64 3# 100#
  485# -> wMinInt8X64 3# 101#
  486# -> wMinInt8X64 3# 102#
  487# -> wMinInt8X64 3# 103#
  488# -> wMinInt8X64 3# 104#
  489# -> wMinInt8X64 3# 105#
  490# -> wMinInt8X64 3# 106#
  491# -> wMinInt8X64 3# 107#
  492# -> wMinInt8X64 3# 108#
  493# -> wMinInt8X64 3# 109#
  494# -> wMinInt8X64 3# 110#
  495# -> wMinInt8X64 3# 111#
  496# -> wMinInt8X64 3# 112#
  497# -> wMinInt8X64 3# 113#
  498# -> wMinInt8X64 3# 114#
  499# -> wMinInt8X64 3# 115#
  500# -> wMinInt8X64 3# 116#
  501# -> wMinInt8X64 3# 117#
  502# -> wMinInt8X64 3# 118#
  503# -> wMinInt8X64 3# 119#
  504# -> wMinInt8X64 3# 120#
  505# -> wMinInt8X64 3# 121#
  506# -> wMinInt8X64 3# 122#
  507# -> wMinInt8X64 3# 123#
  508# -> wMinInt8X64 3# 124#
  509# -> wMinInt8X64 3# 125#
  510# -> wMinInt8X64 3# 126#
  511# -> wMinInt8X64 3# 127#
  512# -> wMaxInt8X64 0# 0#
  513# -> wMaxInt8X64 0# 1#
  514# -> wMaxInt8X64 0# 2#
  515# -> wMaxInt8X64 0# 3#
  516# -> wMaxInt8X64 0# 4#
  517# -> wMaxInt8X64 0# 5#
  518# -> wMaxInt8X64 0# 6#
  519# -> wMaxInt8X64 0# 7#
  520# -> wMaxInt8X64 0# 8#
  521# -> wMaxInt8X64 0# 9#
  522# -> wMaxInt8X64 0# 10#
  523# -> wMaxInt8X64 0# 11#
  524# -> wMaxInt8X64 0# 12#
  525# -> wMaxInt8X64 0# 13#
  526# -> wMaxInt8X64 0# 14#
  527# -> wMaxInt8X64 0# 15#
  528# -> wMaxInt8X64 0# 16#
  529# -> wMaxInt8X64 0# 17#
  530# -> wMaxInt8X64 0# 18#
  531# -> wMaxInt8X64 0# 19#
  532# -> wMaxInt8X64 0# 20#
  533# -> wMaxInt8X64 0# 21#
  534# -> wMaxInt8X64 0# 22#
  535# -> wMaxInt8X64 0# 23#
  536# -> wMaxInt8X64 0# 24#
  537# -> wMaxInt8X64 0# 25#
  538# -> wMaxInt8X64 0# 26#
  539# -> wMaxInt8X64 0# 27#
  540# -> wMaxInt8X64 0# 28#
  541# -> wMaxInt8X64 0# 29#
  542# -> wMaxInt8X64 0# 30#
  543# -> wMaxInt8X64 0# 31#
  544# -> wMaxInt8X64 0# 32#
  545# -> wMaxInt8X64 0# 33#
  546# -> wMaxInt8X64 0# 34#
  547# -> wMaxInt8X64 0# 35#
  548# -> wMaxInt8X64 0# 36#
  549# -> wMaxInt8X64 0# 37#
  550# -> wMaxInt8X64 0# 38#
  551# -> wMaxInt8X64 0# 39#
  552# -> wMaxInt8X64 0# 40#
  553# -> wMaxInt8X64 0# 41#
  554# -> wMaxInt8X64 0# 42#
  555# -> wMaxInt8X64 0# 43#
  556# -> wMaxInt8X64 0# 44#
  557# -> wMaxInt8X64 0# 45#
  558# -> wMaxInt8X64 0# 46#
  559# -> wMaxInt8X64 0# 47#
  560# -> wMaxInt8X64 0# 48#
  561# -> wMaxInt8X64 0# 49#
  562# -> wMaxInt8X64 0# 50#
  563# -> wMaxInt8X64 0# 51#
  564# -> wMaxInt8X64 0# 52#
  565# -> wMaxInt8X64 0# 53#
  566# -> wMaxInt8X64 0# 54#
  567# -> wMaxInt8X64 0# 55#
  568# -> wMaxInt8X64 0# 56#
  569# -> wMaxInt8X64 0# 57#
  570# -> wMaxInt8X64 0# 58#
  571# -> wMaxInt8X64 0# 59#
  572# -> wMaxInt8X64 0# 60#
  573# -> wMaxInt8X64 0# 61#
  574# -> wMaxInt8X64 0# 62#
  575# -> wMaxInt8X64 0# 63#
  576# -> wMaxInt8X64 0# 64#
  577# -> wMaxInt8X64 0# 65#
  578# -> wMaxInt8X64 0# 66#
  579# -> wMaxInt8X64 0# 67#
  580# -> wMaxInt8X64 0# 68#
  581# -> wMaxInt8X64 0# 69#
  582# -> wMaxInt8X64 0# 70#
  583# -> wMaxInt8X64 0# 71#
  584# -> wMaxInt8X64 0# 72#
  585# -> wMaxInt8X64 0# 73#
  586# -> wMaxInt8X64 0# 74#
  587# -> wMaxInt8X64 0# 75#
  588# -> wMaxInt8X64 0# 76#
  589# -> wMaxInt8X64 0# 77#
  590# -> wMaxInt8X64 0# 78#
  591# -> wMaxInt8X64 0# 79#
  592# -> wMaxInt8X64 0# 80#
  593# -> wMaxInt8X64 0# 81#
  594# -> wMaxInt8X64 0# 82#
  595# -> wMaxInt8X64 0# 83#
  596# -> wMaxInt8X64 0# 84#
  597# -> wMaxInt8X64 0# 85#
  598# -> wMaxInt8X64 0# 86#
  599# -> wMaxInt8X64 0# 87#
  600# -> wMaxInt8X64 0# 88#
  601# -> wMaxInt8X64 0# 89#
  602# -> wMaxInt8X64 0# 90#
  603# -> wMaxInt8X64 0# 91#
  604# -> wMaxInt8X64 0# 92#
  605# -> wMaxInt8X64 0# 93#
  606# -> wMaxInt8X64 0# 94#
  607# -> wMaxInt8X64 0# 95#
  608# -> wMaxInt8X64 0# 96#
  609# -> wMaxInt8X64 0# 97#
  610# -> wMaxInt8X64 0# 98#
  611# -> wMaxInt8X64 0# 99#
  612# -> wMaxInt8X64 0# 100#
  613# -> wMaxInt8X64 0# 101#
  614# -> wMaxInt8X64 0# 102#
  615# -> wMaxInt8X64 0# 103#
  616# -> wMaxInt8X64 0# 104#
  617# -> wMaxInt8X64 0# 105#
  618# -> wMaxInt8X64 0# 106#
  619# -> wMaxInt8X64 0# 107#
  620# -> wMaxInt8X64 0# 108#
  621# -> wMaxInt8X64 0# 109#
  622# -> wMaxInt8X64 0# 110#
  623# -> wMaxInt8X64 0# 111#
  624# -> wMaxInt8X64 0# 112#
  625# -> wMaxInt8X64 0# 113#
  626# -> wMaxInt8X64 0# 114#
  627# -> wMaxInt8X64 0# 115#
  628# -> wMaxInt8X64 0# 116#
  629# -> wMaxInt8X64 0# 117#
  630# -> wMaxInt8X64 0# 118#
  631# -> wMaxInt8X64 0# 119#
  632# -> wMaxInt8X64 0# 120#
  633# -> wMaxInt8X64 0# 121#
  634# -> wMaxInt8X64 0# 122#
  635# -> wMaxInt8X64 0# 123#
  636# -> wMaxInt8X64 0# 124#
  637# -> wMaxInt8X64 0# 125#
  638# -> wMaxInt8X64 0# 126#
  639# -> wMaxInt8X64 0# 127#
  640# -> wMaxInt8X64 1# 0#
  641# -> wMaxInt8X64 1# 1#
  642# -> wMaxInt8X64 1# 2#
  643# -> wMaxInt8X64 1# 3#
  644# -> wMaxInt8X64 1# 4#
  645# -> wMaxInt8X64 1# 5#
  646# -> wMaxInt8X64 1# 6#
  647# -> wMaxInt8X64 1# 7#
  648# -> wMaxInt8X64 1# 8#
  649# -> wMaxInt8X64 1# 9#
  650# -> wMaxInt8X64 1# 10#
  651# -> wMaxInt8X64 1# 11#
  652# -> wMaxInt8X64 1# 12#
  653# -> wMaxInt8X64 1# 13#
  654# -> wMaxInt8X64 1# 14#
  655# -> wMaxInt8X64 1# 15#
  656# -> wMaxInt8X64 1# 16#
  657# -> wMaxInt8X64 1# 17#
  658# -> wMaxInt8X64 1# 18#
  659# -> wMaxInt8X64 1# 19#
  660# -> wMaxInt8X64 1# 20#
  661# -> wMaxInt8X64 1# 21#
  662# -> wMaxInt8X64 1# 22#
  663# -> wMaxInt8X64 1# 23#
  664# -> wMaxInt8X64 1# 24#
  665# -> wMaxInt8X64 1# 25#
  666# -> wMaxInt8X64 1# 26#
  667# -> wMaxInt8X64 1# 27#
  668# -> wMaxInt8X64 1# 28#
  669# -> wMaxInt8X64 1# 29#
  670# -> wMaxInt8X64 1# 30#
  671# -> wMaxInt8X64 1# 31#
  672# -> wMaxInt8X64 1# 32#
  673# -> wMaxInt8X64 1# 33#
  674# -> wMaxInt8X64 1# 34#
  675# -> wMaxInt8X64 1# 35#
  676# -> wMaxInt8X64 1# 36#
  677# -> wMaxInt8X64 1# 37#
  678# -> wMaxInt8X64 1# 38#
  679# -> wMaxInt8X64 1# 39#
  680# -> wMaxInt8X64 1# 40#
  681# -> wMaxInt8X64 1# 41#
  682# -> wMaxInt8X64 1# 42#
  683# -> wMaxInt8X64 1# 43#
  684# -> wMaxInt8X64 1# 44#
  685# -> wMaxInt8X64 1# 45#
  686# -> wMaxInt8X64 1# 46#
  687# -> wMaxInt8X64 1# 47#
  688# -> wMaxInt8X64 1# 48#
  689# -> wMaxInt8X64 1# 49#
  690# -> wMaxInt8X64 1# 50#
  691# -> wMaxInt8X64 1# 51#
  692# -> wMaxInt8X64 1# 52#
  693# -> wMaxInt8X64 1# 53#
  694# -> wMaxInt8X64 1# 54#
  695# -> wMaxInt8X64 1# 55#
  696# -> wMaxInt8X64 1# 56#
  697# -> wMaxInt8X64 1# 57#
  698# -> wMaxInt8X64 1# 58#
  699# -> wMaxInt8X64 1# 59#
  700# -> wMaxInt8X64 1# 60#
  701# -> wMaxInt8X64 1# 61#
  702# -> wMaxInt8X64 1# 62#
  703# -> wMaxInt8X64 1# 63#
  704# -> wMaxInt8X64 1# 64#
  705# -> wMaxInt8X64 1# 65#
  706# -> wMaxInt8X64 1# 66#
  707# -> wMaxInt8X64 1# 67#
  708# -> wMaxInt8X64 1# 68#
  709# -> wMaxInt8X64 1# 69#
  710# -> wMaxInt8X64 1# 70#
  711# -> wMaxInt8X64 1# 71#
  712# -> wMaxInt8X64 1# 72#
  713# -> wMaxInt8X64 1# 73#
  714# -> wMaxInt8X64 1# 74#
  715# -> wMaxInt8X64 1# 75#
  716# -> wMaxInt8X64 1# 76#
  717# -> wMaxInt8X64 1# 77#
  718# -> wMaxInt8X64 1# 78#
  719# -> wMaxInt8X64 1# 79#
  720# -> wMaxInt8X64 1# 80#
  721# -> wMaxInt8X64 1# 81#
  722# -> wMaxInt8X64 1# 82#
  723# -> wMaxInt8X64 1# 83#
  724# -> wMaxInt8X64 1# 84#
  725# -> wMaxInt8X64 1# 85#
  726# -> wMaxInt8X64 1# 86#
  727# -> wMaxInt8X64 1# 87#
  728# -> wMaxInt8X64 1# 88#
  729# -> wMaxInt8X64 1# 89#
  730# -> wMaxInt8X64 1# 90#
  731# -> wMaxInt8X64 1# 91#
  732# -> wMaxInt8X64 1# 92#
  733# -> wMaxInt8X64 1# 93#
  734# -> wMaxInt8X64 1# 94#
  735# -> wMaxInt8X64 1# 95#
  736# -> wMaxInt8X64 1# 96#
  737# -> wMaxInt8X64 1# 97#
  738# -> wMaxInt8X64 1# 98#
  739# -> wMaxInt8X64 1# 99#
  740# -> wMaxInt8X64 1# 100#
  741# -> wMaxInt8X64 1# 101#
  742# -> wMaxInt8X64 1# 102#
  743# -> wMaxInt8X64 1# 103#
  744# -> wMaxInt8X64 1# 104#
  745# -> wMaxInt8X64 1# 105#
  746# -> wMaxInt8X64 1# 106#
  747# -> wMaxInt8X64 1# 107#
  748# -> wMaxInt8X64 1# 108#
  749# -> wMaxInt8X64 1# 109#
  750# -> wMaxInt8X64 1# 110#
  751# -> wMaxInt8X64 1# 111#
  752# -> wMaxInt8X64 1# 112#
  753# -> wMaxInt8X64 1# 113#
  754# -> wMaxInt8X64 1# 114#
  755# -> wMaxInt8X64 1# 115#
  756# -> wMaxInt8X64 1# 116#
  757# -> wMaxInt8X64 1# 117#
  758# -> wMaxInt8X64 1# 118#
  759# -> wMaxInt8X64 1# 119#
  760# -> wMaxInt8X64 1# 120#
  761# -> wMaxInt8X64 1# 121#
  762# -> wMaxInt8X64 1# 122#
  763# -> wMaxInt8X64 1# 123#
  764# -> wMaxInt8X64 1# 124#
  765# -> wMaxInt8X64 1# 125#
  766# -> wMaxInt8X64 1# 126#
  767# -> wMaxInt8X64 1# 127#
  768# -> wMaxInt8X64 2# 0#
  769# -> wMaxInt8X64 2# 1#
  770# -> wMaxInt8X64 2# 2#
  771# -> wMaxInt8X64 2# 3#
  772# -> wMaxInt8X64 2# 4#
  773# -> wMaxInt8X64 2# 5#
  774# -> wMaxInt8X64 2# 6#
  775# -> wMaxInt8X64 2# 7#
  776# -> wMaxInt8X64 2# 8#
  777# -> wMaxInt8X64 2# 9#
  778# -> wMaxInt8X64 2# 10#
  779# -> wMaxInt8X64 2# 11#
  780# -> wMaxInt8X64 2# 12#
  781# -> wMaxInt8X64 2# 13#
  782# -> wMaxInt8X64 2# 14#
  783# -> wMaxInt8X64 2# 15#
  784# -> wMaxInt8X64 2# 16#
  785# -> wMaxInt8X64 2# 17#
  786# -> wMaxInt8X64 2# 18#
  787# -> wMaxInt8X64 2# 19#
  788# -> wMaxInt8X64 2# 20#
  789# -> wMaxInt8X64 2# 21#
  790# -> wMaxInt8X64 2# 22#
  791# -> wMaxInt8X64 2# 23#
  792# -> wMaxInt8X64 2# 24#
  793# -> wMaxInt8X64 2# 25#
  794# -> wMaxInt8X64 2# 26#
  795# -> wMaxInt8X64 2# 27#
  796# -> wMaxInt8X64 2# 28#
  797# -> wMaxInt8X64 2# 29#
  798# -> wMaxInt8X64 2# 30#
  799# -> wMaxInt8X64 2# 31#
  800# -> wMaxInt8X64 2# 32#
  801# -> wMaxInt8X64 2# 33#
  802# -> wMaxInt8X64 2# 34#
  803# -> wMaxInt8X64 2# 35#
  804# -> wMaxInt8X64 2# 36#
  805# -> wMaxInt8X64 2# 37#
  806# -> wMaxInt8X64 2# 38#
  807# -> wMaxInt8X64 2# 39#
  808# -> wMaxInt8X64 2# 40#
  809# -> wMaxInt8X64 2# 41#
  810# -> wMaxInt8X64 2# 42#
  811# -> wMaxInt8X64 2# 43#
  812# -> wMaxInt8X64 2# 44#
  813# -> wMaxInt8X64 2# 45#
  814# -> wMaxInt8X64 2# 46#
  815# -> wMaxInt8X64 2# 47#
  816# -> wMaxInt8X64 2# 48#
  817# -> wMaxInt8X64 2# 49#
  818# -> wMaxInt8X64 2# 50#
  819# -> wMaxInt8X64 2# 51#
  820# -> wMaxInt8X64 2# 52#
  821# -> wMaxInt8X64 2# 53#
  822# -> wMaxInt8X64 2# 54#
  823# -> wMaxInt8X64 2# 55#
  824# -> wMaxInt8X64 2# 56#
  825# -> wMaxInt8X64 2# 57#
  826# -> wMaxInt8X64 2# 58#
  827# -> wMaxInt8X64 2# 59#
  828# -> wMaxInt8X64 2# 60#
  829# -> wMaxInt8X64 2# 61#
  830# -> wMaxInt8X64 2# 62#
  831# -> wMaxInt8X64 2# 63#
  832# -> wMaxInt8X64 2# 64#
  833# -> wMaxInt8X64 2# 65#
  834# -> wMaxInt8X64 2# 66#
  835# -> wMaxInt8X64 2# 67#
  836# -> wMaxInt8X64 2# 68#
  837# -> wMaxInt8X64 2# 69#
  838# -> wMaxInt8X64 2# 70#
  839# -> wMaxInt8X64 2# 71#
  840# -> wMaxInt8X64 2# 72#
  841# -> wMaxInt8X64 2# 73#
  842# -> wMaxInt8X64 2# 74#
  843# -> wMaxInt8X64 2# 75#
  844# -> wMaxInt8X64 2# 76#
  845# -> wMaxInt8X64 2# 77#
  846# -> wMaxInt8X64 2# 78#
  847# -> wMaxInt8X64 2# 79#
  848# -> wMaxInt8X64 2# 80#
  849# -> wMaxInt8X64 2# 81#
  850# -> wMaxInt8X64 2# 82#
  851# -> wMaxInt8X64 2# 83#
  852# -> wMaxInt8X64 2# 84#
  853# -> wMaxInt8X64 2# 85#
  854# -> wMaxInt8X64 2# 86#
  855# -> wMaxInt8X64 2# 87#
  856# -> wMaxInt8X64 2# 88#
  857# -> wMaxInt8X64 2# 89#
  858# -> wMaxInt8X64 2# 90#
  859# -> wMaxInt8X64 2# 91#
  860# -> wMaxInt8X64 2# 92#
  861# -> wMaxInt8X64 2# 93#
  862# -> wMaxInt8X64 2# 94#
  863# -> wMaxInt8X64 2# 95#
  864# -> wMaxInt8X64 2# 96#
  865# -> wMaxInt8X64 2# 97#
  866# -> wMaxInt8X64 2# 98#
  867# -> wMaxInt8X64 2# 99#
  868# -> wMaxInt8X64 2# 100#
  869# -> wMaxInt8X64 2# 101#
  870# -> wMaxInt8X64 2# 102#
  871# -> wMaxInt8X64 2# 103#
  872# -> wMaxInt8X64 2# 104#
  873# -> wMaxInt8X64 2# 105#
  874# -> wMaxInt8X64 2# 106#
  875# -> wMaxInt8X64 2# 107#
  876# -> wMaxInt8X64 2# 108#
  877# -> wMaxInt8X64 2# 109#
  878# -> wMaxInt8X64 2# 110#
  879# -> wMaxInt8X64 2# 111#
  880# -> wMaxInt8X64 2# 112#
  881# -> wMaxInt8X64 2# 113#
  882# -> wMaxInt8X64 2# 114#
  883# -> wMaxInt8X64 2# 115#
  884# -> wMaxInt8X64 2# 116#
  885# -> wMaxInt8X64 2# 117#
  886# -> wMaxInt8X64 2# 118#
  887# -> wMaxInt8X64 2# 119#
  888# -> wMaxInt8X64 2# 120#
  889# -> wMaxInt8X64 2# 121#
  890# -> wMaxInt8X64 2# 122#
  891# -> wMaxInt8X64 2# 123#
  892# -> wMaxInt8X64 2# 124#
  893# -> wMaxInt8X64 2# 125#
  894# -> wMaxInt8X64 2# 126#
  895# -> wMaxInt8X64 2# 127#
  896# -> wMaxInt8X64 3# 0#
  897# -> wMaxInt8X64 3# 1#
  898# -> wMaxInt8X64 3# 2#
  899# -> wMaxInt8X64 3# 3#
  900# -> wMaxInt8X64 3# 4#
  901# -> wMaxInt8X64 3# 5#
  902# -> wMaxInt8X64 3# 6#
  903# -> wMaxInt8X64 3# 7#
  904# -> wMaxInt8X64 3# 8#
  905# -> wMaxInt8X64 3# 9#
  906# -> wMaxInt8X64 3# 10#
  907# -> wMaxInt8X64 3# 11#
  908# -> wMaxInt8X64 3# 12#
  909# -> wMaxInt8X64 3# 13#
  910# -> wMaxInt8X64 3# 14#
  911# -> wMaxInt8X64 3# 15#
  912# -> wMaxInt8X64 3# 16#
  913# -> wMaxInt8X64 3# 17#
  914# -> wMaxInt8X64 3# 18#
  915# -> wMaxInt8X64 3# 19#
  916# -> wMaxInt8X64 3# 20#
  917# -> wMaxInt8X64 3# 21#
  918# -> wMaxInt8X64 3# 22#
  919# -> wMaxInt8X64 3# 23#
  920# -> wMaxInt8X64 3# 24#
  921# -> wMaxInt8X64 3# 25#
  922# -> wMaxInt8X64 3# 26#
  923# -> wMaxInt8X64 3# 27#
  924# -> wMaxInt8X64 3# 28#
  925# -> wMaxInt8X64 3# 29#
  926# -> wMaxInt8X64 3# 30#
  927# -> wMaxInt8X64 3# 31#
  928# -> wMaxInt8X64 3# 32#
  929# -> wMaxInt8X64 3# 33#
  930# -> wMaxInt8X64 3# 34#
  931# -> wMaxInt8X64 3# 35#
  932# -> wMaxInt8X64 3# 36#
  933# -> wMaxInt8X64 3# 37#
  934# -> wMaxInt8X64 3# 38#
  935# -> wMaxInt8X64 3# 39#
  936# -> wMaxInt8X64 3# 40#
  937# -> wMaxInt8X64 3# 41#
  938# -> wMaxInt8X64 3# 42#
  939# -> wMaxInt8X64 3# 43#
  940# -> wMaxInt8X64 3# 44#
  941# -> wMaxInt8X64 3# 45#
  942# -> wMaxInt8X64 3# 46#
  943# -> wMaxInt8X64 3# 47#
  944# -> wMaxInt8X64 3# 48#
  945# -> wMaxInt8X64 3# 49#
  946# -> wMaxInt8X64 3# 50#
  947# -> wMaxInt8X64 3# 51#
  948# -> wMaxInt8X64 3# 52#
  949# -> wMaxInt8X64 3# 53#
  950# -> wMaxInt8X64 3# 54#
  951# -> wMaxInt8X64 3# 55#
  952# -> wMaxInt8X64 3# 56#
  953# -> wMaxInt8X64 3# 57#
  954# -> wMaxInt8X64 3# 58#
  955# -> wMaxInt8X64 3# 59#
  956# -> wMaxInt8X64 3# 60#
  957# -> wMaxInt8X64 3# 61#
  958# -> wMaxInt8X64 3# 62#
  959# -> wMaxInt8X64 3# 63#
  960# -> wMaxInt8X64 3# 64#
  961# -> wMaxInt8X64 3# 65#
  962# -> wMaxInt8X64 3# 66#
  963# -> wMaxInt8X64 3# 67#
  964# -> wMaxInt8X64 3# 68#
  965# -> wMaxInt8X64 3# 69#
  966# -> wMaxInt8X64 3# 70#
  967# -> wMaxInt8X64 3# 71#
  968# -> wMaxInt8X64 3# 72#
  969# -> wMaxInt8X64 3# 73#
  970# -> wMaxInt8X64 3# 74#
  971# -> wMaxInt8X64 3# 75#
  972# -> wMaxInt8X64 3# 76#
  973# -> wMaxInt8X64 3# 77#
  974# -> wMaxInt8X64 3# 78#
  975# -> wMaxInt8X64 3# 79#
  976# -> wMaxInt8X64 3# 80#
  977# -> wMaxInt8X64 3# 81#
  978# -> wMaxInt8X64 3# 82#
  979# -> wMaxInt8X64 3# 83#
  980# -> wMaxInt8X64 3# 84#
  981# -> wMaxInt8X64 3# 85#
  982# -> wMaxInt8X64 3# 86#
  983# -> wMaxInt8X64 3# 87#
  984# -> wMaxInt8X64 3# 88#
  985# -> wMaxInt8X64 3# 89#
  986# -> wMaxInt8X64 3# 90#
  987# -> wMaxInt8X64 3# 91#
  988# -> wMaxInt8X64 3# 92#
  989# -> wMaxInt8X64 3# 93#
  990# -> wMaxInt8X64 3# 94#
  991# -> wMaxInt8X64 3# 95#
  992# -> wMaxInt8X64 3# 96#
  993# -> wMaxInt8X64 3# 97#
  994# -> wMaxInt8X64 3# 98#
  995# -> wMaxInt8X64 3# 99#
  996# -> wMaxInt8X64 3# 100#
  997# -> wMaxInt8X64 3# 101#
  998# -> wMaxInt8X64 3# 102#
  999# -> wMaxInt8X64 3# 103#
  1000# -> wMaxInt8X64 3# 104#
  1001# -> wMaxInt8X64 3# 105#
  1002# -> wMaxInt8X64 3# 106#
  1003# -> wMaxInt8X64 3# 107#
  1004# -> wMaxInt8X64 3# 108#
  1005# -> wMaxInt8X64 3# 109#
  1006# -> wMaxInt8X64 3# 110#
  1007# -> wMaxInt8X64 3# 111#
  1008# -> wMaxInt8X64 3# 112#
  1009# -> wMaxInt8X64 3# 113#
  1010# -> wMaxInt8X64 3# 114#
  1011# -> wMaxInt8X64 3# 115#
  1012# -> wMaxInt8X64 3# 116#
  1013# -> wMaxInt8X64 3# 117#
  1014# -> wMaxInt8X64 3# 118#
  1015# -> wMaxInt8X64 3# 119#
  1016# -> wMaxInt8X64 3# 120#
  1017# -> wMaxInt8X64 3# 121#
  1018# -> wMaxInt8X64 3# 122#
  1019# -> wMaxInt8X64 3# 123#
  1020# -> wMaxInt8X64 3# 124#
  1021# -> wMaxInt8X64 3# 125#
  1022# -> wMaxInt8X64 3# 126#
  1023# -> wMaxInt8X64 3# 127#
  _ -> -1#
