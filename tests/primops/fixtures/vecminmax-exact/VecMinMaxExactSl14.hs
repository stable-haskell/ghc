-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact acceptance slice 14/30: shape Word8X64 (shape index 14,
-- 64 lanes, 4 cases). Covers full-corpus global rows 4128-5151
-- (1024 vector rows: local 0-1023 select min then max exactly as the
-- committed full entry arms for global 4128-4639 and
-- 4640-5151; local 1024 is the committed
-- default-arm probe). The two workers/builders below are byte-verbatim
-- copies of the committed VecMinMaxSelected arms (shared by construction);
-- expectations come from the UNCHANGED VecMinMaxExactCheck oracle
-- (shape 14, both ops). MINMAX-FP-001 preserved exactly. No
-- native-vector-parity claim: FP zero/NaN rows are target-defined legs.
-- This slice qualifies its rows ONLY; the 30 slices sum to the full 8064.
module VecMinMaxExactSl14 (slEntry, slCaseCount) where

import GHC.Exts
import GHC.Prim

slCaseCount :: Int
slCaseCount = 1024

-- wMinWord8X64: local cases 0-511 (global 4128-4639)
-- wMaxWord8X64: local cases 512-1023 (global 4640-5151)

bSelAWord8X64 :: Int# -> Int# -> Word#
bSelAWord8X64 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X64 :: Int# -> Int# -> Word#
bSelBWord8X64 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE wMinWord8X64 #-}
wMinWord8X64 :: Int# -> Int# -> Int#
wMinWord8X64 c s =
  case unpackWord8X64# (minWord8X64# (packWord8X64# (# wordToWord8# (bSelAWord8X64 c 0#), wordToWord8# (bSelAWord8X64 c 1#), wordToWord8# (bSelAWord8X64 c 2#), wordToWord8# (bSelAWord8X64 c 3#), wordToWord8# (bSelAWord8X64 c 4#), wordToWord8# (bSelAWord8X64 c 5#), wordToWord8# (bSelAWord8X64 c 6#), wordToWord8# (bSelAWord8X64 c 7#), wordToWord8# (bSelAWord8X64 c 8#), wordToWord8# (bSelAWord8X64 c 9#), wordToWord8# (bSelAWord8X64 c 10#), wordToWord8# (bSelAWord8X64 c 11#), wordToWord8# (bSelAWord8X64 c 12#), wordToWord8# (bSelAWord8X64 c 13#), wordToWord8# (bSelAWord8X64 c 14#), wordToWord8# (bSelAWord8X64 c 15#), wordToWord8# (bSelAWord8X64 c 16#), wordToWord8# (bSelAWord8X64 c 17#), wordToWord8# (bSelAWord8X64 c 18#), wordToWord8# (bSelAWord8X64 c 19#), wordToWord8# (bSelAWord8X64 c 20#), wordToWord8# (bSelAWord8X64 c 21#), wordToWord8# (bSelAWord8X64 c 22#), wordToWord8# (bSelAWord8X64 c 23#), wordToWord8# (bSelAWord8X64 c 24#), wordToWord8# (bSelAWord8X64 c 25#), wordToWord8# (bSelAWord8X64 c 26#), wordToWord8# (bSelAWord8X64 c 27#), wordToWord8# (bSelAWord8X64 c 28#), wordToWord8# (bSelAWord8X64 c 29#), wordToWord8# (bSelAWord8X64 c 30#), wordToWord8# (bSelAWord8X64 c 31#), wordToWord8# (bSelAWord8X64 c 32#), wordToWord8# (bSelAWord8X64 c 33#), wordToWord8# (bSelAWord8X64 c 34#), wordToWord8# (bSelAWord8X64 c 35#), wordToWord8# (bSelAWord8X64 c 36#), wordToWord8# (bSelAWord8X64 c 37#), wordToWord8# (bSelAWord8X64 c 38#), wordToWord8# (bSelAWord8X64 c 39#), wordToWord8# (bSelAWord8X64 c 40#), wordToWord8# (bSelAWord8X64 c 41#), wordToWord8# (bSelAWord8X64 c 42#), wordToWord8# (bSelAWord8X64 c 43#), wordToWord8# (bSelAWord8X64 c 44#), wordToWord8# (bSelAWord8X64 c 45#), wordToWord8# (bSelAWord8X64 c 46#), wordToWord8# (bSelAWord8X64 c 47#), wordToWord8# (bSelAWord8X64 c 48#), wordToWord8# (bSelAWord8X64 c 49#), wordToWord8# (bSelAWord8X64 c 50#), wordToWord8# (bSelAWord8X64 c 51#), wordToWord8# (bSelAWord8X64 c 52#), wordToWord8# (bSelAWord8X64 c 53#), wordToWord8# (bSelAWord8X64 c 54#), wordToWord8# (bSelAWord8X64 c 55#), wordToWord8# (bSelAWord8X64 c 56#), wordToWord8# (bSelAWord8X64 c 57#), wordToWord8# (bSelAWord8X64 c 58#), wordToWord8# (bSelAWord8X64 c 59#), wordToWord8# (bSelAWord8X64 c 60#), wordToWord8# (bSelAWord8X64 c 61#), wordToWord8# (bSelAWord8X64 c 62#), wordToWord8# (bSelAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bSelBWord8X64 c 0#), wordToWord8# (bSelBWord8X64 c 1#), wordToWord8# (bSelBWord8X64 c 2#), wordToWord8# (bSelBWord8X64 c 3#), wordToWord8# (bSelBWord8X64 c 4#), wordToWord8# (bSelBWord8X64 c 5#), wordToWord8# (bSelBWord8X64 c 6#), wordToWord8# (bSelBWord8X64 c 7#), wordToWord8# (bSelBWord8X64 c 8#), wordToWord8# (bSelBWord8X64 c 9#), wordToWord8# (bSelBWord8X64 c 10#), wordToWord8# (bSelBWord8X64 c 11#), wordToWord8# (bSelBWord8X64 c 12#), wordToWord8# (bSelBWord8X64 c 13#), wordToWord8# (bSelBWord8X64 c 14#), wordToWord8# (bSelBWord8X64 c 15#), wordToWord8# (bSelBWord8X64 c 16#), wordToWord8# (bSelBWord8X64 c 17#), wordToWord8# (bSelBWord8X64 c 18#), wordToWord8# (bSelBWord8X64 c 19#), wordToWord8# (bSelBWord8X64 c 20#), wordToWord8# (bSelBWord8X64 c 21#), wordToWord8# (bSelBWord8X64 c 22#), wordToWord8# (bSelBWord8X64 c 23#), wordToWord8# (bSelBWord8X64 c 24#), wordToWord8# (bSelBWord8X64 c 25#), wordToWord8# (bSelBWord8X64 c 26#), wordToWord8# (bSelBWord8X64 c 27#), wordToWord8# (bSelBWord8X64 c 28#), wordToWord8# (bSelBWord8X64 c 29#), wordToWord8# (bSelBWord8X64 c 30#), wordToWord8# (bSelBWord8X64 c 31#), wordToWord8# (bSelBWord8X64 c 32#), wordToWord8# (bSelBWord8X64 c 33#), wordToWord8# (bSelBWord8X64 c 34#), wordToWord8# (bSelBWord8X64 c 35#), wordToWord8# (bSelBWord8X64 c 36#), wordToWord8# (bSelBWord8X64 c 37#), wordToWord8# (bSelBWord8X64 c 38#), wordToWord8# (bSelBWord8X64 c 39#), wordToWord8# (bSelBWord8X64 c 40#), wordToWord8# (bSelBWord8X64 c 41#), wordToWord8# (bSelBWord8X64 c 42#), wordToWord8# (bSelBWord8X64 c 43#), wordToWord8# (bSelBWord8X64 c 44#), wordToWord8# (bSelBWord8X64 c 45#), wordToWord8# (bSelBWord8X64 c 46#), wordToWord8# (bSelBWord8X64 c 47#), wordToWord8# (bSelBWord8X64 c 48#), wordToWord8# (bSelBWord8X64 c 49#), wordToWord8# (bSelBWord8X64 c 50#), wordToWord8# (bSelBWord8X64 c 51#), wordToWord8# (bSelBWord8X64 c 52#), wordToWord8# (bSelBWord8X64 c 53#), wordToWord8# (bSelBWord8X64 c 54#), wordToWord8# (bSelBWord8X64 c 55#), wordToWord8# (bSelBWord8X64 c 56#), wordToWord8# (bSelBWord8X64 c 57#), wordToWord8# (bSelBWord8X64 c 58#), wordToWord8# (bSelBWord8X64 c 59#), wordToWord8# (bSelBWord8X64 c 60#), wordToWord8# (bSelBWord8X64 c 61#), wordToWord8# (bSelBWord8X64 c 62#), wordToWord8# (bSelBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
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
        64# -> word2Int# (word8ToWord# a32)
        65# -> 0#
        66# -> word2Int# (word8ToWord# a33)
        67# -> 0#
        68# -> word2Int# (word8ToWord# a34)
        69# -> 0#
        70# -> word2Int# (word8ToWord# a35)
        71# -> 0#
        72# -> word2Int# (word8ToWord# a36)
        73# -> 0#
        74# -> word2Int# (word8ToWord# a37)
        75# -> 0#
        76# -> word2Int# (word8ToWord# a38)
        77# -> 0#
        78# -> word2Int# (word8ToWord# a39)
        79# -> 0#
        80# -> word2Int# (word8ToWord# a40)
        81# -> 0#
        82# -> word2Int# (word8ToWord# a41)
        83# -> 0#
        84# -> word2Int# (word8ToWord# a42)
        85# -> 0#
        86# -> word2Int# (word8ToWord# a43)
        87# -> 0#
        88# -> word2Int# (word8ToWord# a44)
        89# -> 0#
        90# -> word2Int# (word8ToWord# a45)
        91# -> 0#
        92# -> word2Int# (word8ToWord# a46)
        93# -> 0#
        94# -> word2Int# (word8ToWord# a47)
        95# -> 0#
        96# -> word2Int# (word8ToWord# a48)
        97# -> 0#
        98# -> word2Int# (word8ToWord# a49)
        99# -> 0#
        100# -> word2Int# (word8ToWord# a50)
        101# -> 0#
        102# -> word2Int# (word8ToWord# a51)
        103# -> 0#
        104# -> word2Int# (word8ToWord# a52)
        105# -> 0#
        106# -> word2Int# (word8ToWord# a53)
        107# -> 0#
        108# -> word2Int# (word8ToWord# a54)
        109# -> 0#
        110# -> word2Int# (word8ToWord# a55)
        111# -> 0#
        112# -> word2Int# (word8ToWord# a56)
        113# -> 0#
        114# -> word2Int# (word8ToWord# a57)
        115# -> 0#
        116# -> word2Int# (word8ToWord# a58)
        117# -> 0#
        118# -> word2Int# (word8ToWord# a59)
        119# -> 0#
        120# -> word2Int# (word8ToWord# a60)
        121# -> 0#
        122# -> word2Int# (word8ToWord# a61)
        123# -> 0#
        124# -> word2Int# (word8ToWord# a62)
        125# -> 0#
        126# -> word2Int# (word8ToWord# a63)
        127# -> 0#
        _ -> -1#

{-# NOINLINE wMaxWord8X64 #-}
wMaxWord8X64 :: Int# -> Int# -> Int#
wMaxWord8X64 c s =
  case unpackWord8X64# (maxWord8X64# (packWord8X64# (# wordToWord8# (bSelAWord8X64 c 0#), wordToWord8# (bSelAWord8X64 c 1#), wordToWord8# (bSelAWord8X64 c 2#), wordToWord8# (bSelAWord8X64 c 3#), wordToWord8# (bSelAWord8X64 c 4#), wordToWord8# (bSelAWord8X64 c 5#), wordToWord8# (bSelAWord8X64 c 6#), wordToWord8# (bSelAWord8X64 c 7#), wordToWord8# (bSelAWord8X64 c 8#), wordToWord8# (bSelAWord8X64 c 9#), wordToWord8# (bSelAWord8X64 c 10#), wordToWord8# (bSelAWord8X64 c 11#), wordToWord8# (bSelAWord8X64 c 12#), wordToWord8# (bSelAWord8X64 c 13#), wordToWord8# (bSelAWord8X64 c 14#), wordToWord8# (bSelAWord8X64 c 15#), wordToWord8# (bSelAWord8X64 c 16#), wordToWord8# (bSelAWord8X64 c 17#), wordToWord8# (bSelAWord8X64 c 18#), wordToWord8# (bSelAWord8X64 c 19#), wordToWord8# (bSelAWord8X64 c 20#), wordToWord8# (bSelAWord8X64 c 21#), wordToWord8# (bSelAWord8X64 c 22#), wordToWord8# (bSelAWord8X64 c 23#), wordToWord8# (bSelAWord8X64 c 24#), wordToWord8# (bSelAWord8X64 c 25#), wordToWord8# (bSelAWord8X64 c 26#), wordToWord8# (bSelAWord8X64 c 27#), wordToWord8# (bSelAWord8X64 c 28#), wordToWord8# (bSelAWord8X64 c 29#), wordToWord8# (bSelAWord8X64 c 30#), wordToWord8# (bSelAWord8X64 c 31#), wordToWord8# (bSelAWord8X64 c 32#), wordToWord8# (bSelAWord8X64 c 33#), wordToWord8# (bSelAWord8X64 c 34#), wordToWord8# (bSelAWord8X64 c 35#), wordToWord8# (bSelAWord8X64 c 36#), wordToWord8# (bSelAWord8X64 c 37#), wordToWord8# (bSelAWord8X64 c 38#), wordToWord8# (bSelAWord8X64 c 39#), wordToWord8# (bSelAWord8X64 c 40#), wordToWord8# (bSelAWord8X64 c 41#), wordToWord8# (bSelAWord8X64 c 42#), wordToWord8# (bSelAWord8X64 c 43#), wordToWord8# (bSelAWord8X64 c 44#), wordToWord8# (bSelAWord8X64 c 45#), wordToWord8# (bSelAWord8X64 c 46#), wordToWord8# (bSelAWord8X64 c 47#), wordToWord8# (bSelAWord8X64 c 48#), wordToWord8# (bSelAWord8X64 c 49#), wordToWord8# (bSelAWord8X64 c 50#), wordToWord8# (bSelAWord8X64 c 51#), wordToWord8# (bSelAWord8X64 c 52#), wordToWord8# (bSelAWord8X64 c 53#), wordToWord8# (bSelAWord8X64 c 54#), wordToWord8# (bSelAWord8X64 c 55#), wordToWord8# (bSelAWord8X64 c 56#), wordToWord8# (bSelAWord8X64 c 57#), wordToWord8# (bSelAWord8X64 c 58#), wordToWord8# (bSelAWord8X64 c 59#), wordToWord8# (bSelAWord8X64 c 60#), wordToWord8# (bSelAWord8X64 c 61#), wordToWord8# (bSelAWord8X64 c 62#), wordToWord8# (bSelAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bSelBWord8X64 c 0#), wordToWord8# (bSelBWord8X64 c 1#), wordToWord8# (bSelBWord8X64 c 2#), wordToWord8# (bSelBWord8X64 c 3#), wordToWord8# (bSelBWord8X64 c 4#), wordToWord8# (bSelBWord8X64 c 5#), wordToWord8# (bSelBWord8X64 c 6#), wordToWord8# (bSelBWord8X64 c 7#), wordToWord8# (bSelBWord8X64 c 8#), wordToWord8# (bSelBWord8X64 c 9#), wordToWord8# (bSelBWord8X64 c 10#), wordToWord8# (bSelBWord8X64 c 11#), wordToWord8# (bSelBWord8X64 c 12#), wordToWord8# (bSelBWord8X64 c 13#), wordToWord8# (bSelBWord8X64 c 14#), wordToWord8# (bSelBWord8X64 c 15#), wordToWord8# (bSelBWord8X64 c 16#), wordToWord8# (bSelBWord8X64 c 17#), wordToWord8# (bSelBWord8X64 c 18#), wordToWord8# (bSelBWord8X64 c 19#), wordToWord8# (bSelBWord8X64 c 20#), wordToWord8# (bSelBWord8X64 c 21#), wordToWord8# (bSelBWord8X64 c 22#), wordToWord8# (bSelBWord8X64 c 23#), wordToWord8# (bSelBWord8X64 c 24#), wordToWord8# (bSelBWord8X64 c 25#), wordToWord8# (bSelBWord8X64 c 26#), wordToWord8# (bSelBWord8X64 c 27#), wordToWord8# (bSelBWord8X64 c 28#), wordToWord8# (bSelBWord8X64 c 29#), wordToWord8# (bSelBWord8X64 c 30#), wordToWord8# (bSelBWord8X64 c 31#), wordToWord8# (bSelBWord8X64 c 32#), wordToWord8# (bSelBWord8X64 c 33#), wordToWord8# (bSelBWord8X64 c 34#), wordToWord8# (bSelBWord8X64 c 35#), wordToWord8# (bSelBWord8X64 c 36#), wordToWord8# (bSelBWord8X64 c 37#), wordToWord8# (bSelBWord8X64 c 38#), wordToWord8# (bSelBWord8X64 c 39#), wordToWord8# (bSelBWord8X64 c 40#), wordToWord8# (bSelBWord8X64 c 41#), wordToWord8# (bSelBWord8X64 c 42#), wordToWord8# (bSelBWord8X64 c 43#), wordToWord8# (bSelBWord8X64 c 44#), wordToWord8# (bSelBWord8X64 c 45#), wordToWord8# (bSelBWord8X64 c 46#), wordToWord8# (bSelBWord8X64 c 47#), wordToWord8# (bSelBWord8X64 c 48#), wordToWord8# (bSelBWord8X64 c 49#), wordToWord8# (bSelBWord8X64 c 50#), wordToWord8# (bSelBWord8X64 c 51#), wordToWord8# (bSelBWord8X64 c 52#), wordToWord8# (bSelBWord8X64 c 53#), wordToWord8# (bSelBWord8X64 c 54#), wordToWord8# (bSelBWord8X64 c 55#), wordToWord8# (bSelBWord8X64 c 56#), wordToWord8# (bSelBWord8X64 c 57#), wordToWord8# (bSelBWord8X64 c 58#), wordToWord8# (bSelBWord8X64 c 59#), wordToWord8# (bSelBWord8X64 c 60#), wordToWord8# (bSelBWord8X64 c 61#), wordToWord8# (bSelBWord8X64 c 62#), wordToWord8# (bSelBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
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
        64# -> word2Int# (word8ToWord# a32)
        65# -> 0#
        66# -> word2Int# (word8ToWord# a33)
        67# -> 0#
        68# -> word2Int# (word8ToWord# a34)
        69# -> 0#
        70# -> word2Int# (word8ToWord# a35)
        71# -> 0#
        72# -> word2Int# (word8ToWord# a36)
        73# -> 0#
        74# -> word2Int# (word8ToWord# a37)
        75# -> 0#
        76# -> word2Int# (word8ToWord# a38)
        77# -> 0#
        78# -> word2Int# (word8ToWord# a39)
        79# -> 0#
        80# -> word2Int# (word8ToWord# a40)
        81# -> 0#
        82# -> word2Int# (word8ToWord# a41)
        83# -> 0#
        84# -> word2Int# (word8ToWord# a42)
        85# -> 0#
        86# -> word2Int# (word8ToWord# a43)
        87# -> 0#
        88# -> word2Int# (word8ToWord# a44)
        89# -> 0#
        90# -> word2Int# (word8ToWord# a45)
        91# -> 0#
        92# -> word2Int# (word8ToWord# a46)
        93# -> 0#
        94# -> word2Int# (word8ToWord# a47)
        95# -> 0#
        96# -> word2Int# (word8ToWord# a48)
        97# -> 0#
        98# -> word2Int# (word8ToWord# a49)
        99# -> 0#
        100# -> word2Int# (word8ToWord# a50)
        101# -> 0#
        102# -> word2Int# (word8ToWord# a51)
        103# -> 0#
        104# -> word2Int# (word8ToWord# a52)
        105# -> 0#
        106# -> word2Int# (word8ToWord# a53)
        107# -> 0#
        108# -> word2Int# (word8ToWord# a54)
        109# -> 0#
        110# -> word2Int# (word8ToWord# a55)
        111# -> 0#
        112# -> word2Int# (word8ToWord# a56)
        113# -> 0#
        114# -> word2Int# (word8ToWord# a57)
        115# -> 0#
        116# -> word2Int# (word8ToWord# a58)
        117# -> 0#
        118# -> word2Int# (word8ToWord# a59)
        119# -> 0#
        120# -> word2Int# (word8ToWord# a60)
        121# -> 0#
        122# -> word2Int# (word8ToWord# a61)
        123# -> 0#
        124# -> word2Int# (word8ToWord# a62)
        125# -> 0#
        126# -> word2Int# (word8ToWord# a63)
        127# -> 0#
        _ -> -1#

slEntry :: Int# -> Int#
slEntry n = case n of
  0# -> wMinWord8X64 0# 0#
  1# -> wMinWord8X64 0# 1#
  2# -> wMinWord8X64 0# 2#
  3# -> wMinWord8X64 0# 3#
  4# -> wMinWord8X64 0# 4#
  5# -> wMinWord8X64 0# 5#
  6# -> wMinWord8X64 0# 6#
  7# -> wMinWord8X64 0# 7#
  8# -> wMinWord8X64 0# 8#
  9# -> wMinWord8X64 0# 9#
  10# -> wMinWord8X64 0# 10#
  11# -> wMinWord8X64 0# 11#
  12# -> wMinWord8X64 0# 12#
  13# -> wMinWord8X64 0# 13#
  14# -> wMinWord8X64 0# 14#
  15# -> wMinWord8X64 0# 15#
  16# -> wMinWord8X64 0# 16#
  17# -> wMinWord8X64 0# 17#
  18# -> wMinWord8X64 0# 18#
  19# -> wMinWord8X64 0# 19#
  20# -> wMinWord8X64 0# 20#
  21# -> wMinWord8X64 0# 21#
  22# -> wMinWord8X64 0# 22#
  23# -> wMinWord8X64 0# 23#
  24# -> wMinWord8X64 0# 24#
  25# -> wMinWord8X64 0# 25#
  26# -> wMinWord8X64 0# 26#
  27# -> wMinWord8X64 0# 27#
  28# -> wMinWord8X64 0# 28#
  29# -> wMinWord8X64 0# 29#
  30# -> wMinWord8X64 0# 30#
  31# -> wMinWord8X64 0# 31#
  32# -> wMinWord8X64 0# 32#
  33# -> wMinWord8X64 0# 33#
  34# -> wMinWord8X64 0# 34#
  35# -> wMinWord8X64 0# 35#
  36# -> wMinWord8X64 0# 36#
  37# -> wMinWord8X64 0# 37#
  38# -> wMinWord8X64 0# 38#
  39# -> wMinWord8X64 0# 39#
  40# -> wMinWord8X64 0# 40#
  41# -> wMinWord8X64 0# 41#
  42# -> wMinWord8X64 0# 42#
  43# -> wMinWord8X64 0# 43#
  44# -> wMinWord8X64 0# 44#
  45# -> wMinWord8X64 0# 45#
  46# -> wMinWord8X64 0# 46#
  47# -> wMinWord8X64 0# 47#
  48# -> wMinWord8X64 0# 48#
  49# -> wMinWord8X64 0# 49#
  50# -> wMinWord8X64 0# 50#
  51# -> wMinWord8X64 0# 51#
  52# -> wMinWord8X64 0# 52#
  53# -> wMinWord8X64 0# 53#
  54# -> wMinWord8X64 0# 54#
  55# -> wMinWord8X64 0# 55#
  56# -> wMinWord8X64 0# 56#
  57# -> wMinWord8X64 0# 57#
  58# -> wMinWord8X64 0# 58#
  59# -> wMinWord8X64 0# 59#
  60# -> wMinWord8X64 0# 60#
  61# -> wMinWord8X64 0# 61#
  62# -> wMinWord8X64 0# 62#
  63# -> wMinWord8X64 0# 63#
  64# -> wMinWord8X64 0# 64#
  65# -> wMinWord8X64 0# 65#
  66# -> wMinWord8X64 0# 66#
  67# -> wMinWord8X64 0# 67#
  68# -> wMinWord8X64 0# 68#
  69# -> wMinWord8X64 0# 69#
  70# -> wMinWord8X64 0# 70#
  71# -> wMinWord8X64 0# 71#
  72# -> wMinWord8X64 0# 72#
  73# -> wMinWord8X64 0# 73#
  74# -> wMinWord8X64 0# 74#
  75# -> wMinWord8X64 0# 75#
  76# -> wMinWord8X64 0# 76#
  77# -> wMinWord8X64 0# 77#
  78# -> wMinWord8X64 0# 78#
  79# -> wMinWord8X64 0# 79#
  80# -> wMinWord8X64 0# 80#
  81# -> wMinWord8X64 0# 81#
  82# -> wMinWord8X64 0# 82#
  83# -> wMinWord8X64 0# 83#
  84# -> wMinWord8X64 0# 84#
  85# -> wMinWord8X64 0# 85#
  86# -> wMinWord8X64 0# 86#
  87# -> wMinWord8X64 0# 87#
  88# -> wMinWord8X64 0# 88#
  89# -> wMinWord8X64 0# 89#
  90# -> wMinWord8X64 0# 90#
  91# -> wMinWord8X64 0# 91#
  92# -> wMinWord8X64 0# 92#
  93# -> wMinWord8X64 0# 93#
  94# -> wMinWord8X64 0# 94#
  95# -> wMinWord8X64 0# 95#
  96# -> wMinWord8X64 0# 96#
  97# -> wMinWord8X64 0# 97#
  98# -> wMinWord8X64 0# 98#
  99# -> wMinWord8X64 0# 99#
  100# -> wMinWord8X64 0# 100#
  101# -> wMinWord8X64 0# 101#
  102# -> wMinWord8X64 0# 102#
  103# -> wMinWord8X64 0# 103#
  104# -> wMinWord8X64 0# 104#
  105# -> wMinWord8X64 0# 105#
  106# -> wMinWord8X64 0# 106#
  107# -> wMinWord8X64 0# 107#
  108# -> wMinWord8X64 0# 108#
  109# -> wMinWord8X64 0# 109#
  110# -> wMinWord8X64 0# 110#
  111# -> wMinWord8X64 0# 111#
  112# -> wMinWord8X64 0# 112#
  113# -> wMinWord8X64 0# 113#
  114# -> wMinWord8X64 0# 114#
  115# -> wMinWord8X64 0# 115#
  116# -> wMinWord8X64 0# 116#
  117# -> wMinWord8X64 0# 117#
  118# -> wMinWord8X64 0# 118#
  119# -> wMinWord8X64 0# 119#
  120# -> wMinWord8X64 0# 120#
  121# -> wMinWord8X64 0# 121#
  122# -> wMinWord8X64 0# 122#
  123# -> wMinWord8X64 0# 123#
  124# -> wMinWord8X64 0# 124#
  125# -> wMinWord8X64 0# 125#
  126# -> wMinWord8X64 0# 126#
  127# -> wMinWord8X64 0# 127#
  128# -> wMinWord8X64 1# 0#
  129# -> wMinWord8X64 1# 1#
  130# -> wMinWord8X64 1# 2#
  131# -> wMinWord8X64 1# 3#
  132# -> wMinWord8X64 1# 4#
  133# -> wMinWord8X64 1# 5#
  134# -> wMinWord8X64 1# 6#
  135# -> wMinWord8X64 1# 7#
  136# -> wMinWord8X64 1# 8#
  137# -> wMinWord8X64 1# 9#
  138# -> wMinWord8X64 1# 10#
  139# -> wMinWord8X64 1# 11#
  140# -> wMinWord8X64 1# 12#
  141# -> wMinWord8X64 1# 13#
  142# -> wMinWord8X64 1# 14#
  143# -> wMinWord8X64 1# 15#
  144# -> wMinWord8X64 1# 16#
  145# -> wMinWord8X64 1# 17#
  146# -> wMinWord8X64 1# 18#
  147# -> wMinWord8X64 1# 19#
  148# -> wMinWord8X64 1# 20#
  149# -> wMinWord8X64 1# 21#
  150# -> wMinWord8X64 1# 22#
  151# -> wMinWord8X64 1# 23#
  152# -> wMinWord8X64 1# 24#
  153# -> wMinWord8X64 1# 25#
  154# -> wMinWord8X64 1# 26#
  155# -> wMinWord8X64 1# 27#
  156# -> wMinWord8X64 1# 28#
  157# -> wMinWord8X64 1# 29#
  158# -> wMinWord8X64 1# 30#
  159# -> wMinWord8X64 1# 31#
  160# -> wMinWord8X64 1# 32#
  161# -> wMinWord8X64 1# 33#
  162# -> wMinWord8X64 1# 34#
  163# -> wMinWord8X64 1# 35#
  164# -> wMinWord8X64 1# 36#
  165# -> wMinWord8X64 1# 37#
  166# -> wMinWord8X64 1# 38#
  167# -> wMinWord8X64 1# 39#
  168# -> wMinWord8X64 1# 40#
  169# -> wMinWord8X64 1# 41#
  170# -> wMinWord8X64 1# 42#
  171# -> wMinWord8X64 1# 43#
  172# -> wMinWord8X64 1# 44#
  173# -> wMinWord8X64 1# 45#
  174# -> wMinWord8X64 1# 46#
  175# -> wMinWord8X64 1# 47#
  176# -> wMinWord8X64 1# 48#
  177# -> wMinWord8X64 1# 49#
  178# -> wMinWord8X64 1# 50#
  179# -> wMinWord8X64 1# 51#
  180# -> wMinWord8X64 1# 52#
  181# -> wMinWord8X64 1# 53#
  182# -> wMinWord8X64 1# 54#
  183# -> wMinWord8X64 1# 55#
  184# -> wMinWord8X64 1# 56#
  185# -> wMinWord8X64 1# 57#
  186# -> wMinWord8X64 1# 58#
  187# -> wMinWord8X64 1# 59#
  188# -> wMinWord8X64 1# 60#
  189# -> wMinWord8X64 1# 61#
  190# -> wMinWord8X64 1# 62#
  191# -> wMinWord8X64 1# 63#
  192# -> wMinWord8X64 1# 64#
  193# -> wMinWord8X64 1# 65#
  194# -> wMinWord8X64 1# 66#
  195# -> wMinWord8X64 1# 67#
  196# -> wMinWord8X64 1# 68#
  197# -> wMinWord8X64 1# 69#
  198# -> wMinWord8X64 1# 70#
  199# -> wMinWord8X64 1# 71#
  200# -> wMinWord8X64 1# 72#
  201# -> wMinWord8X64 1# 73#
  202# -> wMinWord8X64 1# 74#
  203# -> wMinWord8X64 1# 75#
  204# -> wMinWord8X64 1# 76#
  205# -> wMinWord8X64 1# 77#
  206# -> wMinWord8X64 1# 78#
  207# -> wMinWord8X64 1# 79#
  208# -> wMinWord8X64 1# 80#
  209# -> wMinWord8X64 1# 81#
  210# -> wMinWord8X64 1# 82#
  211# -> wMinWord8X64 1# 83#
  212# -> wMinWord8X64 1# 84#
  213# -> wMinWord8X64 1# 85#
  214# -> wMinWord8X64 1# 86#
  215# -> wMinWord8X64 1# 87#
  216# -> wMinWord8X64 1# 88#
  217# -> wMinWord8X64 1# 89#
  218# -> wMinWord8X64 1# 90#
  219# -> wMinWord8X64 1# 91#
  220# -> wMinWord8X64 1# 92#
  221# -> wMinWord8X64 1# 93#
  222# -> wMinWord8X64 1# 94#
  223# -> wMinWord8X64 1# 95#
  224# -> wMinWord8X64 1# 96#
  225# -> wMinWord8X64 1# 97#
  226# -> wMinWord8X64 1# 98#
  227# -> wMinWord8X64 1# 99#
  228# -> wMinWord8X64 1# 100#
  229# -> wMinWord8X64 1# 101#
  230# -> wMinWord8X64 1# 102#
  231# -> wMinWord8X64 1# 103#
  232# -> wMinWord8X64 1# 104#
  233# -> wMinWord8X64 1# 105#
  234# -> wMinWord8X64 1# 106#
  235# -> wMinWord8X64 1# 107#
  236# -> wMinWord8X64 1# 108#
  237# -> wMinWord8X64 1# 109#
  238# -> wMinWord8X64 1# 110#
  239# -> wMinWord8X64 1# 111#
  240# -> wMinWord8X64 1# 112#
  241# -> wMinWord8X64 1# 113#
  242# -> wMinWord8X64 1# 114#
  243# -> wMinWord8X64 1# 115#
  244# -> wMinWord8X64 1# 116#
  245# -> wMinWord8X64 1# 117#
  246# -> wMinWord8X64 1# 118#
  247# -> wMinWord8X64 1# 119#
  248# -> wMinWord8X64 1# 120#
  249# -> wMinWord8X64 1# 121#
  250# -> wMinWord8X64 1# 122#
  251# -> wMinWord8X64 1# 123#
  252# -> wMinWord8X64 1# 124#
  253# -> wMinWord8X64 1# 125#
  254# -> wMinWord8X64 1# 126#
  255# -> wMinWord8X64 1# 127#
  256# -> wMinWord8X64 2# 0#
  257# -> wMinWord8X64 2# 1#
  258# -> wMinWord8X64 2# 2#
  259# -> wMinWord8X64 2# 3#
  260# -> wMinWord8X64 2# 4#
  261# -> wMinWord8X64 2# 5#
  262# -> wMinWord8X64 2# 6#
  263# -> wMinWord8X64 2# 7#
  264# -> wMinWord8X64 2# 8#
  265# -> wMinWord8X64 2# 9#
  266# -> wMinWord8X64 2# 10#
  267# -> wMinWord8X64 2# 11#
  268# -> wMinWord8X64 2# 12#
  269# -> wMinWord8X64 2# 13#
  270# -> wMinWord8X64 2# 14#
  271# -> wMinWord8X64 2# 15#
  272# -> wMinWord8X64 2# 16#
  273# -> wMinWord8X64 2# 17#
  274# -> wMinWord8X64 2# 18#
  275# -> wMinWord8X64 2# 19#
  276# -> wMinWord8X64 2# 20#
  277# -> wMinWord8X64 2# 21#
  278# -> wMinWord8X64 2# 22#
  279# -> wMinWord8X64 2# 23#
  280# -> wMinWord8X64 2# 24#
  281# -> wMinWord8X64 2# 25#
  282# -> wMinWord8X64 2# 26#
  283# -> wMinWord8X64 2# 27#
  284# -> wMinWord8X64 2# 28#
  285# -> wMinWord8X64 2# 29#
  286# -> wMinWord8X64 2# 30#
  287# -> wMinWord8X64 2# 31#
  288# -> wMinWord8X64 2# 32#
  289# -> wMinWord8X64 2# 33#
  290# -> wMinWord8X64 2# 34#
  291# -> wMinWord8X64 2# 35#
  292# -> wMinWord8X64 2# 36#
  293# -> wMinWord8X64 2# 37#
  294# -> wMinWord8X64 2# 38#
  295# -> wMinWord8X64 2# 39#
  296# -> wMinWord8X64 2# 40#
  297# -> wMinWord8X64 2# 41#
  298# -> wMinWord8X64 2# 42#
  299# -> wMinWord8X64 2# 43#
  300# -> wMinWord8X64 2# 44#
  301# -> wMinWord8X64 2# 45#
  302# -> wMinWord8X64 2# 46#
  303# -> wMinWord8X64 2# 47#
  304# -> wMinWord8X64 2# 48#
  305# -> wMinWord8X64 2# 49#
  306# -> wMinWord8X64 2# 50#
  307# -> wMinWord8X64 2# 51#
  308# -> wMinWord8X64 2# 52#
  309# -> wMinWord8X64 2# 53#
  310# -> wMinWord8X64 2# 54#
  311# -> wMinWord8X64 2# 55#
  312# -> wMinWord8X64 2# 56#
  313# -> wMinWord8X64 2# 57#
  314# -> wMinWord8X64 2# 58#
  315# -> wMinWord8X64 2# 59#
  316# -> wMinWord8X64 2# 60#
  317# -> wMinWord8X64 2# 61#
  318# -> wMinWord8X64 2# 62#
  319# -> wMinWord8X64 2# 63#
  320# -> wMinWord8X64 2# 64#
  321# -> wMinWord8X64 2# 65#
  322# -> wMinWord8X64 2# 66#
  323# -> wMinWord8X64 2# 67#
  324# -> wMinWord8X64 2# 68#
  325# -> wMinWord8X64 2# 69#
  326# -> wMinWord8X64 2# 70#
  327# -> wMinWord8X64 2# 71#
  328# -> wMinWord8X64 2# 72#
  329# -> wMinWord8X64 2# 73#
  330# -> wMinWord8X64 2# 74#
  331# -> wMinWord8X64 2# 75#
  332# -> wMinWord8X64 2# 76#
  333# -> wMinWord8X64 2# 77#
  334# -> wMinWord8X64 2# 78#
  335# -> wMinWord8X64 2# 79#
  336# -> wMinWord8X64 2# 80#
  337# -> wMinWord8X64 2# 81#
  338# -> wMinWord8X64 2# 82#
  339# -> wMinWord8X64 2# 83#
  340# -> wMinWord8X64 2# 84#
  341# -> wMinWord8X64 2# 85#
  342# -> wMinWord8X64 2# 86#
  343# -> wMinWord8X64 2# 87#
  344# -> wMinWord8X64 2# 88#
  345# -> wMinWord8X64 2# 89#
  346# -> wMinWord8X64 2# 90#
  347# -> wMinWord8X64 2# 91#
  348# -> wMinWord8X64 2# 92#
  349# -> wMinWord8X64 2# 93#
  350# -> wMinWord8X64 2# 94#
  351# -> wMinWord8X64 2# 95#
  352# -> wMinWord8X64 2# 96#
  353# -> wMinWord8X64 2# 97#
  354# -> wMinWord8X64 2# 98#
  355# -> wMinWord8X64 2# 99#
  356# -> wMinWord8X64 2# 100#
  357# -> wMinWord8X64 2# 101#
  358# -> wMinWord8X64 2# 102#
  359# -> wMinWord8X64 2# 103#
  360# -> wMinWord8X64 2# 104#
  361# -> wMinWord8X64 2# 105#
  362# -> wMinWord8X64 2# 106#
  363# -> wMinWord8X64 2# 107#
  364# -> wMinWord8X64 2# 108#
  365# -> wMinWord8X64 2# 109#
  366# -> wMinWord8X64 2# 110#
  367# -> wMinWord8X64 2# 111#
  368# -> wMinWord8X64 2# 112#
  369# -> wMinWord8X64 2# 113#
  370# -> wMinWord8X64 2# 114#
  371# -> wMinWord8X64 2# 115#
  372# -> wMinWord8X64 2# 116#
  373# -> wMinWord8X64 2# 117#
  374# -> wMinWord8X64 2# 118#
  375# -> wMinWord8X64 2# 119#
  376# -> wMinWord8X64 2# 120#
  377# -> wMinWord8X64 2# 121#
  378# -> wMinWord8X64 2# 122#
  379# -> wMinWord8X64 2# 123#
  380# -> wMinWord8X64 2# 124#
  381# -> wMinWord8X64 2# 125#
  382# -> wMinWord8X64 2# 126#
  383# -> wMinWord8X64 2# 127#
  384# -> wMinWord8X64 3# 0#
  385# -> wMinWord8X64 3# 1#
  386# -> wMinWord8X64 3# 2#
  387# -> wMinWord8X64 3# 3#
  388# -> wMinWord8X64 3# 4#
  389# -> wMinWord8X64 3# 5#
  390# -> wMinWord8X64 3# 6#
  391# -> wMinWord8X64 3# 7#
  392# -> wMinWord8X64 3# 8#
  393# -> wMinWord8X64 3# 9#
  394# -> wMinWord8X64 3# 10#
  395# -> wMinWord8X64 3# 11#
  396# -> wMinWord8X64 3# 12#
  397# -> wMinWord8X64 3# 13#
  398# -> wMinWord8X64 3# 14#
  399# -> wMinWord8X64 3# 15#
  400# -> wMinWord8X64 3# 16#
  401# -> wMinWord8X64 3# 17#
  402# -> wMinWord8X64 3# 18#
  403# -> wMinWord8X64 3# 19#
  404# -> wMinWord8X64 3# 20#
  405# -> wMinWord8X64 3# 21#
  406# -> wMinWord8X64 3# 22#
  407# -> wMinWord8X64 3# 23#
  408# -> wMinWord8X64 3# 24#
  409# -> wMinWord8X64 3# 25#
  410# -> wMinWord8X64 3# 26#
  411# -> wMinWord8X64 3# 27#
  412# -> wMinWord8X64 3# 28#
  413# -> wMinWord8X64 3# 29#
  414# -> wMinWord8X64 3# 30#
  415# -> wMinWord8X64 3# 31#
  416# -> wMinWord8X64 3# 32#
  417# -> wMinWord8X64 3# 33#
  418# -> wMinWord8X64 3# 34#
  419# -> wMinWord8X64 3# 35#
  420# -> wMinWord8X64 3# 36#
  421# -> wMinWord8X64 3# 37#
  422# -> wMinWord8X64 3# 38#
  423# -> wMinWord8X64 3# 39#
  424# -> wMinWord8X64 3# 40#
  425# -> wMinWord8X64 3# 41#
  426# -> wMinWord8X64 3# 42#
  427# -> wMinWord8X64 3# 43#
  428# -> wMinWord8X64 3# 44#
  429# -> wMinWord8X64 3# 45#
  430# -> wMinWord8X64 3# 46#
  431# -> wMinWord8X64 3# 47#
  432# -> wMinWord8X64 3# 48#
  433# -> wMinWord8X64 3# 49#
  434# -> wMinWord8X64 3# 50#
  435# -> wMinWord8X64 3# 51#
  436# -> wMinWord8X64 3# 52#
  437# -> wMinWord8X64 3# 53#
  438# -> wMinWord8X64 3# 54#
  439# -> wMinWord8X64 3# 55#
  440# -> wMinWord8X64 3# 56#
  441# -> wMinWord8X64 3# 57#
  442# -> wMinWord8X64 3# 58#
  443# -> wMinWord8X64 3# 59#
  444# -> wMinWord8X64 3# 60#
  445# -> wMinWord8X64 3# 61#
  446# -> wMinWord8X64 3# 62#
  447# -> wMinWord8X64 3# 63#
  448# -> wMinWord8X64 3# 64#
  449# -> wMinWord8X64 3# 65#
  450# -> wMinWord8X64 3# 66#
  451# -> wMinWord8X64 3# 67#
  452# -> wMinWord8X64 3# 68#
  453# -> wMinWord8X64 3# 69#
  454# -> wMinWord8X64 3# 70#
  455# -> wMinWord8X64 3# 71#
  456# -> wMinWord8X64 3# 72#
  457# -> wMinWord8X64 3# 73#
  458# -> wMinWord8X64 3# 74#
  459# -> wMinWord8X64 3# 75#
  460# -> wMinWord8X64 3# 76#
  461# -> wMinWord8X64 3# 77#
  462# -> wMinWord8X64 3# 78#
  463# -> wMinWord8X64 3# 79#
  464# -> wMinWord8X64 3# 80#
  465# -> wMinWord8X64 3# 81#
  466# -> wMinWord8X64 3# 82#
  467# -> wMinWord8X64 3# 83#
  468# -> wMinWord8X64 3# 84#
  469# -> wMinWord8X64 3# 85#
  470# -> wMinWord8X64 3# 86#
  471# -> wMinWord8X64 3# 87#
  472# -> wMinWord8X64 3# 88#
  473# -> wMinWord8X64 3# 89#
  474# -> wMinWord8X64 3# 90#
  475# -> wMinWord8X64 3# 91#
  476# -> wMinWord8X64 3# 92#
  477# -> wMinWord8X64 3# 93#
  478# -> wMinWord8X64 3# 94#
  479# -> wMinWord8X64 3# 95#
  480# -> wMinWord8X64 3# 96#
  481# -> wMinWord8X64 3# 97#
  482# -> wMinWord8X64 3# 98#
  483# -> wMinWord8X64 3# 99#
  484# -> wMinWord8X64 3# 100#
  485# -> wMinWord8X64 3# 101#
  486# -> wMinWord8X64 3# 102#
  487# -> wMinWord8X64 3# 103#
  488# -> wMinWord8X64 3# 104#
  489# -> wMinWord8X64 3# 105#
  490# -> wMinWord8X64 3# 106#
  491# -> wMinWord8X64 3# 107#
  492# -> wMinWord8X64 3# 108#
  493# -> wMinWord8X64 3# 109#
  494# -> wMinWord8X64 3# 110#
  495# -> wMinWord8X64 3# 111#
  496# -> wMinWord8X64 3# 112#
  497# -> wMinWord8X64 3# 113#
  498# -> wMinWord8X64 3# 114#
  499# -> wMinWord8X64 3# 115#
  500# -> wMinWord8X64 3# 116#
  501# -> wMinWord8X64 3# 117#
  502# -> wMinWord8X64 3# 118#
  503# -> wMinWord8X64 3# 119#
  504# -> wMinWord8X64 3# 120#
  505# -> wMinWord8X64 3# 121#
  506# -> wMinWord8X64 3# 122#
  507# -> wMinWord8X64 3# 123#
  508# -> wMinWord8X64 3# 124#
  509# -> wMinWord8X64 3# 125#
  510# -> wMinWord8X64 3# 126#
  511# -> wMinWord8X64 3# 127#
  512# -> wMaxWord8X64 0# 0#
  513# -> wMaxWord8X64 0# 1#
  514# -> wMaxWord8X64 0# 2#
  515# -> wMaxWord8X64 0# 3#
  516# -> wMaxWord8X64 0# 4#
  517# -> wMaxWord8X64 0# 5#
  518# -> wMaxWord8X64 0# 6#
  519# -> wMaxWord8X64 0# 7#
  520# -> wMaxWord8X64 0# 8#
  521# -> wMaxWord8X64 0# 9#
  522# -> wMaxWord8X64 0# 10#
  523# -> wMaxWord8X64 0# 11#
  524# -> wMaxWord8X64 0# 12#
  525# -> wMaxWord8X64 0# 13#
  526# -> wMaxWord8X64 0# 14#
  527# -> wMaxWord8X64 0# 15#
  528# -> wMaxWord8X64 0# 16#
  529# -> wMaxWord8X64 0# 17#
  530# -> wMaxWord8X64 0# 18#
  531# -> wMaxWord8X64 0# 19#
  532# -> wMaxWord8X64 0# 20#
  533# -> wMaxWord8X64 0# 21#
  534# -> wMaxWord8X64 0# 22#
  535# -> wMaxWord8X64 0# 23#
  536# -> wMaxWord8X64 0# 24#
  537# -> wMaxWord8X64 0# 25#
  538# -> wMaxWord8X64 0# 26#
  539# -> wMaxWord8X64 0# 27#
  540# -> wMaxWord8X64 0# 28#
  541# -> wMaxWord8X64 0# 29#
  542# -> wMaxWord8X64 0# 30#
  543# -> wMaxWord8X64 0# 31#
  544# -> wMaxWord8X64 0# 32#
  545# -> wMaxWord8X64 0# 33#
  546# -> wMaxWord8X64 0# 34#
  547# -> wMaxWord8X64 0# 35#
  548# -> wMaxWord8X64 0# 36#
  549# -> wMaxWord8X64 0# 37#
  550# -> wMaxWord8X64 0# 38#
  551# -> wMaxWord8X64 0# 39#
  552# -> wMaxWord8X64 0# 40#
  553# -> wMaxWord8X64 0# 41#
  554# -> wMaxWord8X64 0# 42#
  555# -> wMaxWord8X64 0# 43#
  556# -> wMaxWord8X64 0# 44#
  557# -> wMaxWord8X64 0# 45#
  558# -> wMaxWord8X64 0# 46#
  559# -> wMaxWord8X64 0# 47#
  560# -> wMaxWord8X64 0# 48#
  561# -> wMaxWord8X64 0# 49#
  562# -> wMaxWord8X64 0# 50#
  563# -> wMaxWord8X64 0# 51#
  564# -> wMaxWord8X64 0# 52#
  565# -> wMaxWord8X64 0# 53#
  566# -> wMaxWord8X64 0# 54#
  567# -> wMaxWord8X64 0# 55#
  568# -> wMaxWord8X64 0# 56#
  569# -> wMaxWord8X64 0# 57#
  570# -> wMaxWord8X64 0# 58#
  571# -> wMaxWord8X64 0# 59#
  572# -> wMaxWord8X64 0# 60#
  573# -> wMaxWord8X64 0# 61#
  574# -> wMaxWord8X64 0# 62#
  575# -> wMaxWord8X64 0# 63#
  576# -> wMaxWord8X64 0# 64#
  577# -> wMaxWord8X64 0# 65#
  578# -> wMaxWord8X64 0# 66#
  579# -> wMaxWord8X64 0# 67#
  580# -> wMaxWord8X64 0# 68#
  581# -> wMaxWord8X64 0# 69#
  582# -> wMaxWord8X64 0# 70#
  583# -> wMaxWord8X64 0# 71#
  584# -> wMaxWord8X64 0# 72#
  585# -> wMaxWord8X64 0# 73#
  586# -> wMaxWord8X64 0# 74#
  587# -> wMaxWord8X64 0# 75#
  588# -> wMaxWord8X64 0# 76#
  589# -> wMaxWord8X64 0# 77#
  590# -> wMaxWord8X64 0# 78#
  591# -> wMaxWord8X64 0# 79#
  592# -> wMaxWord8X64 0# 80#
  593# -> wMaxWord8X64 0# 81#
  594# -> wMaxWord8X64 0# 82#
  595# -> wMaxWord8X64 0# 83#
  596# -> wMaxWord8X64 0# 84#
  597# -> wMaxWord8X64 0# 85#
  598# -> wMaxWord8X64 0# 86#
  599# -> wMaxWord8X64 0# 87#
  600# -> wMaxWord8X64 0# 88#
  601# -> wMaxWord8X64 0# 89#
  602# -> wMaxWord8X64 0# 90#
  603# -> wMaxWord8X64 0# 91#
  604# -> wMaxWord8X64 0# 92#
  605# -> wMaxWord8X64 0# 93#
  606# -> wMaxWord8X64 0# 94#
  607# -> wMaxWord8X64 0# 95#
  608# -> wMaxWord8X64 0# 96#
  609# -> wMaxWord8X64 0# 97#
  610# -> wMaxWord8X64 0# 98#
  611# -> wMaxWord8X64 0# 99#
  612# -> wMaxWord8X64 0# 100#
  613# -> wMaxWord8X64 0# 101#
  614# -> wMaxWord8X64 0# 102#
  615# -> wMaxWord8X64 0# 103#
  616# -> wMaxWord8X64 0# 104#
  617# -> wMaxWord8X64 0# 105#
  618# -> wMaxWord8X64 0# 106#
  619# -> wMaxWord8X64 0# 107#
  620# -> wMaxWord8X64 0# 108#
  621# -> wMaxWord8X64 0# 109#
  622# -> wMaxWord8X64 0# 110#
  623# -> wMaxWord8X64 0# 111#
  624# -> wMaxWord8X64 0# 112#
  625# -> wMaxWord8X64 0# 113#
  626# -> wMaxWord8X64 0# 114#
  627# -> wMaxWord8X64 0# 115#
  628# -> wMaxWord8X64 0# 116#
  629# -> wMaxWord8X64 0# 117#
  630# -> wMaxWord8X64 0# 118#
  631# -> wMaxWord8X64 0# 119#
  632# -> wMaxWord8X64 0# 120#
  633# -> wMaxWord8X64 0# 121#
  634# -> wMaxWord8X64 0# 122#
  635# -> wMaxWord8X64 0# 123#
  636# -> wMaxWord8X64 0# 124#
  637# -> wMaxWord8X64 0# 125#
  638# -> wMaxWord8X64 0# 126#
  639# -> wMaxWord8X64 0# 127#
  640# -> wMaxWord8X64 1# 0#
  641# -> wMaxWord8X64 1# 1#
  642# -> wMaxWord8X64 1# 2#
  643# -> wMaxWord8X64 1# 3#
  644# -> wMaxWord8X64 1# 4#
  645# -> wMaxWord8X64 1# 5#
  646# -> wMaxWord8X64 1# 6#
  647# -> wMaxWord8X64 1# 7#
  648# -> wMaxWord8X64 1# 8#
  649# -> wMaxWord8X64 1# 9#
  650# -> wMaxWord8X64 1# 10#
  651# -> wMaxWord8X64 1# 11#
  652# -> wMaxWord8X64 1# 12#
  653# -> wMaxWord8X64 1# 13#
  654# -> wMaxWord8X64 1# 14#
  655# -> wMaxWord8X64 1# 15#
  656# -> wMaxWord8X64 1# 16#
  657# -> wMaxWord8X64 1# 17#
  658# -> wMaxWord8X64 1# 18#
  659# -> wMaxWord8X64 1# 19#
  660# -> wMaxWord8X64 1# 20#
  661# -> wMaxWord8X64 1# 21#
  662# -> wMaxWord8X64 1# 22#
  663# -> wMaxWord8X64 1# 23#
  664# -> wMaxWord8X64 1# 24#
  665# -> wMaxWord8X64 1# 25#
  666# -> wMaxWord8X64 1# 26#
  667# -> wMaxWord8X64 1# 27#
  668# -> wMaxWord8X64 1# 28#
  669# -> wMaxWord8X64 1# 29#
  670# -> wMaxWord8X64 1# 30#
  671# -> wMaxWord8X64 1# 31#
  672# -> wMaxWord8X64 1# 32#
  673# -> wMaxWord8X64 1# 33#
  674# -> wMaxWord8X64 1# 34#
  675# -> wMaxWord8X64 1# 35#
  676# -> wMaxWord8X64 1# 36#
  677# -> wMaxWord8X64 1# 37#
  678# -> wMaxWord8X64 1# 38#
  679# -> wMaxWord8X64 1# 39#
  680# -> wMaxWord8X64 1# 40#
  681# -> wMaxWord8X64 1# 41#
  682# -> wMaxWord8X64 1# 42#
  683# -> wMaxWord8X64 1# 43#
  684# -> wMaxWord8X64 1# 44#
  685# -> wMaxWord8X64 1# 45#
  686# -> wMaxWord8X64 1# 46#
  687# -> wMaxWord8X64 1# 47#
  688# -> wMaxWord8X64 1# 48#
  689# -> wMaxWord8X64 1# 49#
  690# -> wMaxWord8X64 1# 50#
  691# -> wMaxWord8X64 1# 51#
  692# -> wMaxWord8X64 1# 52#
  693# -> wMaxWord8X64 1# 53#
  694# -> wMaxWord8X64 1# 54#
  695# -> wMaxWord8X64 1# 55#
  696# -> wMaxWord8X64 1# 56#
  697# -> wMaxWord8X64 1# 57#
  698# -> wMaxWord8X64 1# 58#
  699# -> wMaxWord8X64 1# 59#
  700# -> wMaxWord8X64 1# 60#
  701# -> wMaxWord8X64 1# 61#
  702# -> wMaxWord8X64 1# 62#
  703# -> wMaxWord8X64 1# 63#
  704# -> wMaxWord8X64 1# 64#
  705# -> wMaxWord8X64 1# 65#
  706# -> wMaxWord8X64 1# 66#
  707# -> wMaxWord8X64 1# 67#
  708# -> wMaxWord8X64 1# 68#
  709# -> wMaxWord8X64 1# 69#
  710# -> wMaxWord8X64 1# 70#
  711# -> wMaxWord8X64 1# 71#
  712# -> wMaxWord8X64 1# 72#
  713# -> wMaxWord8X64 1# 73#
  714# -> wMaxWord8X64 1# 74#
  715# -> wMaxWord8X64 1# 75#
  716# -> wMaxWord8X64 1# 76#
  717# -> wMaxWord8X64 1# 77#
  718# -> wMaxWord8X64 1# 78#
  719# -> wMaxWord8X64 1# 79#
  720# -> wMaxWord8X64 1# 80#
  721# -> wMaxWord8X64 1# 81#
  722# -> wMaxWord8X64 1# 82#
  723# -> wMaxWord8X64 1# 83#
  724# -> wMaxWord8X64 1# 84#
  725# -> wMaxWord8X64 1# 85#
  726# -> wMaxWord8X64 1# 86#
  727# -> wMaxWord8X64 1# 87#
  728# -> wMaxWord8X64 1# 88#
  729# -> wMaxWord8X64 1# 89#
  730# -> wMaxWord8X64 1# 90#
  731# -> wMaxWord8X64 1# 91#
  732# -> wMaxWord8X64 1# 92#
  733# -> wMaxWord8X64 1# 93#
  734# -> wMaxWord8X64 1# 94#
  735# -> wMaxWord8X64 1# 95#
  736# -> wMaxWord8X64 1# 96#
  737# -> wMaxWord8X64 1# 97#
  738# -> wMaxWord8X64 1# 98#
  739# -> wMaxWord8X64 1# 99#
  740# -> wMaxWord8X64 1# 100#
  741# -> wMaxWord8X64 1# 101#
  742# -> wMaxWord8X64 1# 102#
  743# -> wMaxWord8X64 1# 103#
  744# -> wMaxWord8X64 1# 104#
  745# -> wMaxWord8X64 1# 105#
  746# -> wMaxWord8X64 1# 106#
  747# -> wMaxWord8X64 1# 107#
  748# -> wMaxWord8X64 1# 108#
  749# -> wMaxWord8X64 1# 109#
  750# -> wMaxWord8X64 1# 110#
  751# -> wMaxWord8X64 1# 111#
  752# -> wMaxWord8X64 1# 112#
  753# -> wMaxWord8X64 1# 113#
  754# -> wMaxWord8X64 1# 114#
  755# -> wMaxWord8X64 1# 115#
  756# -> wMaxWord8X64 1# 116#
  757# -> wMaxWord8X64 1# 117#
  758# -> wMaxWord8X64 1# 118#
  759# -> wMaxWord8X64 1# 119#
  760# -> wMaxWord8X64 1# 120#
  761# -> wMaxWord8X64 1# 121#
  762# -> wMaxWord8X64 1# 122#
  763# -> wMaxWord8X64 1# 123#
  764# -> wMaxWord8X64 1# 124#
  765# -> wMaxWord8X64 1# 125#
  766# -> wMaxWord8X64 1# 126#
  767# -> wMaxWord8X64 1# 127#
  768# -> wMaxWord8X64 2# 0#
  769# -> wMaxWord8X64 2# 1#
  770# -> wMaxWord8X64 2# 2#
  771# -> wMaxWord8X64 2# 3#
  772# -> wMaxWord8X64 2# 4#
  773# -> wMaxWord8X64 2# 5#
  774# -> wMaxWord8X64 2# 6#
  775# -> wMaxWord8X64 2# 7#
  776# -> wMaxWord8X64 2# 8#
  777# -> wMaxWord8X64 2# 9#
  778# -> wMaxWord8X64 2# 10#
  779# -> wMaxWord8X64 2# 11#
  780# -> wMaxWord8X64 2# 12#
  781# -> wMaxWord8X64 2# 13#
  782# -> wMaxWord8X64 2# 14#
  783# -> wMaxWord8X64 2# 15#
  784# -> wMaxWord8X64 2# 16#
  785# -> wMaxWord8X64 2# 17#
  786# -> wMaxWord8X64 2# 18#
  787# -> wMaxWord8X64 2# 19#
  788# -> wMaxWord8X64 2# 20#
  789# -> wMaxWord8X64 2# 21#
  790# -> wMaxWord8X64 2# 22#
  791# -> wMaxWord8X64 2# 23#
  792# -> wMaxWord8X64 2# 24#
  793# -> wMaxWord8X64 2# 25#
  794# -> wMaxWord8X64 2# 26#
  795# -> wMaxWord8X64 2# 27#
  796# -> wMaxWord8X64 2# 28#
  797# -> wMaxWord8X64 2# 29#
  798# -> wMaxWord8X64 2# 30#
  799# -> wMaxWord8X64 2# 31#
  800# -> wMaxWord8X64 2# 32#
  801# -> wMaxWord8X64 2# 33#
  802# -> wMaxWord8X64 2# 34#
  803# -> wMaxWord8X64 2# 35#
  804# -> wMaxWord8X64 2# 36#
  805# -> wMaxWord8X64 2# 37#
  806# -> wMaxWord8X64 2# 38#
  807# -> wMaxWord8X64 2# 39#
  808# -> wMaxWord8X64 2# 40#
  809# -> wMaxWord8X64 2# 41#
  810# -> wMaxWord8X64 2# 42#
  811# -> wMaxWord8X64 2# 43#
  812# -> wMaxWord8X64 2# 44#
  813# -> wMaxWord8X64 2# 45#
  814# -> wMaxWord8X64 2# 46#
  815# -> wMaxWord8X64 2# 47#
  816# -> wMaxWord8X64 2# 48#
  817# -> wMaxWord8X64 2# 49#
  818# -> wMaxWord8X64 2# 50#
  819# -> wMaxWord8X64 2# 51#
  820# -> wMaxWord8X64 2# 52#
  821# -> wMaxWord8X64 2# 53#
  822# -> wMaxWord8X64 2# 54#
  823# -> wMaxWord8X64 2# 55#
  824# -> wMaxWord8X64 2# 56#
  825# -> wMaxWord8X64 2# 57#
  826# -> wMaxWord8X64 2# 58#
  827# -> wMaxWord8X64 2# 59#
  828# -> wMaxWord8X64 2# 60#
  829# -> wMaxWord8X64 2# 61#
  830# -> wMaxWord8X64 2# 62#
  831# -> wMaxWord8X64 2# 63#
  832# -> wMaxWord8X64 2# 64#
  833# -> wMaxWord8X64 2# 65#
  834# -> wMaxWord8X64 2# 66#
  835# -> wMaxWord8X64 2# 67#
  836# -> wMaxWord8X64 2# 68#
  837# -> wMaxWord8X64 2# 69#
  838# -> wMaxWord8X64 2# 70#
  839# -> wMaxWord8X64 2# 71#
  840# -> wMaxWord8X64 2# 72#
  841# -> wMaxWord8X64 2# 73#
  842# -> wMaxWord8X64 2# 74#
  843# -> wMaxWord8X64 2# 75#
  844# -> wMaxWord8X64 2# 76#
  845# -> wMaxWord8X64 2# 77#
  846# -> wMaxWord8X64 2# 78#
  847# -> wMaxWord8X64 2# 79#
  848# -> wMaxWord8X64 2# 80#
  849# -> wMaxWord8X64 2# 81#
  850# -> wMaxWord8X64 2# 82#
  851# -> wMaxWord8X64 2# 83#
  852# -> wMaxWord8X64 2# 84#
  853# -> wMaxWord8X64 2# 85#
  854# -> wMaxWord8X64 2# 86#
  855# -> wMaxWord8X64 2# 87#
  856# -> wMaxWord8X64 2# 88#
  857# -> wMaxWord8X64 2# 89#
  858# -> wMaxWord8X64 2# 90#
  859# -> wMaxWord8X64 2# 91#
  860# -> wMaxWord8X64 2# 92#
  861# -> wMaxWord8X64 2# 93#
  862# -> wMaxWord8X64 2# 94#
  863# -> wMaxWord8X64 2# 95#
  864# -> wMaxWord8X64 2# 96#
  865# -> wMaxWord8X64 2# 97#
  866# -> wMaxWord8X64 2# 98#
  867# -> wMaxWord8X64 2# 99#
  868# -> wMaxWord8X64 2# 100#
  869# -> wMaxWord8X64 2# 101#
  870# -> wMaxWord8X64 2# 102#
  871# -> wMaxWord8X64 2# 103#
  872# -> wMaxWord8X64 2# 104#
  873# -> wMaxWord8X64 2# 105#
  874# -> wMaxWord8X64 2# 106#
  875# -> wMaxWord8X64 2# 107#
  876# -> wMaxWord8X64 2# 108#
  877# -> wMaxWord8X64 2# 109#
  878# -> wMaxWord8X64 2# 110#
  879# -> wMaxWord8X64 2# 111#
  880# -> wMaxWord8X64 2# 112#
  881# -> wMaxWord8X64 2# 113#
  882# -> wMaxWord8X64 2# 114#
  883# -> wMaxWord8X64 2# 115#
  884# -> wMaxWord8X64 2# 116#
  885# -> wMaxWord8X64 2# 117#
  886# -> wMaxWord8X64 2# 118#
  887# -> wMaxWord8X64 2# 119#
  888# -> wMaxWord8X64 2# 120#
  889# -> wMaxWord8X64 2# 121#
  890# -> wMaxWord8X64 2# 122#
  891# -> wMaxWord8X64 2# 123#
  892# -> wMaxWord8X64 2# 124#
  893# -> wMaxWord8X64 2# 125#
  894# -> wMaxWord8X64 2# 126#
  895# -> wMaxWord8X64 2# 127#
  896# -> wMaxWord8X64 3# 0#
  897# -> wMaxWord8X64 3# 1#
  898# -> wMaxWord8X64 3# 2#
  899# -> wMaxWord8X64 3# 3#
  900# -> wMaxWord8X64 3# 4#
  901# -> wMaxWord8X64 3# 5#
  902# -> wMaxWord8X64 3# 6#
  903# -> wMaxWord8X64 3# 7#
  904# -> wMaxWord8X64 3# 8#
  905# -> wMaxWord8X64 3# 9#
  906# -> wMaxWord8X64 3# 10#
  907# -> wMaxWord8X64 3# 11#
  908# -> wMaxWord8X64 3# 12#
  909# -> wMaxWord8X64 3# 13#
  910# -> wMaxWord8X64 3# 14#
  911# -> wMaxWord8X64 3# 15#
  912# -> wMaxWord8X64 3# 16#
  913# -> wMaxWord8X64 3# 17#
  914# -> wMaxWord8X64 3# 18#
  915# -> wMaxWord8X64 3# 19#
  916# -> wMaxWord8X64 3# 20#
  917# -> wMaxWord8X64 3# 21#
  918# -> wMaxWord8X64 3# 22#
  919# -> wMaxWord8X64 3# 23#
  920# -> wMaxWord8X64 3# 24#
  921# -> wMaxWord8X64 3# 25#
  922# -> wMaxWord8X64 3# 26#
  923# -> wMaxWord8X64 3# 27#
  924# -> wMaxWord8X64 3# 28#
  925# -> wMaxWord8X64 3# 29#
  926# -> wMaxWord8X64 3# 30#
  927# -> wMaxWord8X64 3# 31#
  928# -> wMaxWord8X64 3# 32#
  929# -> wMaxWord8X64 3# 33#
  930# -> wMaxWord8X64 3# 34#
  931# -> wMaxWord8X64 3# 35#
  932# -> wMaxWord8X64 3# 36#
  933# -> wMaxWord8X64 3# 37#
  934# -> wMaxWord8X64 3# 38#
  935# -> wMaxWord8X64 3# 39#
  936# -> wMaxWord8X64 3# 40#
  937# -> wMaxWord8X64 3# 41#
  938# -> wMaxWord8X64 3# 42#
  939# -> wMaxWord8X64 3# 43#
  940# -> wMaxWord8X64 3# 44#
  941# -> wMaxWord8X64 3# 45#
  942# -> wMaxWord8X64 3# 46#
  943# -> wMaxWord8X64 3# 47#
  944# -> wMaxWord8X64 3# 48#
  945# -> wMaxWord8X64 3# 49#
  946# -> wMaxWord8X64 3# 50#
  947# -> wMaxWord8X64 3# 51#
  948# -> wMaxWord8X64 3# 52#
  949# -> wMaxWord8X64 3# 53#
  950# -> wMaxWord8X64 3# 54#
  951# -> wMaxWord8X64 3# 55#
  952# -> wMaxWord8X64 3# 56#
  953# -> wMaxWord8X64 3# 57#
  954# -> wMaxWord8X64 3# 58#
  955# -> wMaxWord8X64 3# 59#
  956# -> wMaxWord8X64 3# 60#
  957# -> wMaxWord8X64 3# 61#
  958# -> wMaxWord8X64 3# 62#
  959# -> wMaxWord8X64 3# 63#
  960# -> wMaxWord8X64 3# 64#
  961# -> wMaxWord8X64 3# 65#
  962# -> wMaxWord8X64 3# 66#
  963# -> wMaxWord8X64 3# 67#
  964# -> wMaxWord8X64 3# 68#
  965# -> wMaxWord8X64 3# 69#
  966# -> wMaxWord8X64 3# 70#
  967# -> wMaxWord8X64 3# 71#
  968# -> wMaxWord8X64 3# 72#
  969# -> wMaxWord8X64 3# 73#
  970# -> wMaxWord8X64 3# 74#
  971# -> wMaxWord8X64 3# 75#
  972# -> wMaxWord8X64 3# 76#
  973# -> wMaxWord8X64 3# 77#
  974# -> wMaxWord8X64 3# 78#
  975# -> wMaxWord8X64 3# 79#
  976# -> wMaxWord8X64 3# 80#
  977# -> wMaxWord8X64 3# 81#
  978# -> wMaxWord8X64 3# 82#
  979# -> wMaxWord8X64 3# 83#
  980# -> wMaxWord8X64 3# 84#
  981# -> wMaxWord8X64 3# 85#
  982# -> wMaxWord8X64 3# 86#
  983# -> wMaxWord8X64 3# 87#
  984# -> wMaxWord8X64 3# 88#
  985# -> wMaxWord8X64 3# 89#
  986# -> wMaxWord8X64 3# 90#
  987# -> wMaxWord8X64 3# 91#
  988# -> wMaxWord8X64 3# 92#
  989# -> wMaxWord8X64 3# 93#
  990# -> wMaxWord8X64 3# 94#
  991# -> wMaxWord8X64 3# 95#
  992# -> wMaxWord8X64 3# 96#
  993# -> wMaxWord8X64 3# 97#
  994# -> wMaxWord8X64 3# 98#
  995# -> wMaxWord8X64 3# 99#
  996# -> wMaxWord8X64 3# 100#
  997# -> wMaxWord8X64 3# 101#
  998# -> wMaxWord8X64 3# 102#
  999# -> wMaxWord8X64 3# 103#
  1000# -> wMaxWord8X64 3# 104#
  1001# -> wMaxWord8X64 3# 105#
  1002# -> wMaxWord8X64 3# 106#
  1003# -> wMaxWord8X64 3# 107#
  1004# -> wMaxWord8X64 3# 108#
  1005# -> wMaxWord8X64 3# 109#
  1006# -> wMaxWord8X64 3# 110#
  1007# -> wMaxWord8X64 3# 111#
  1008# -> wMaxWord8X64 3# 112#
  1009# -> wMaxWord8X64 3# 113#
  1010# -> wMaxWord8X64 3# 114#
  1011# -> wMaxWord8X64 3# 115#
  1012# -> wMaxWord8X64 3# 116#
  1013# -> wMaxWord8X64 3# 117#
  1014# -> wMaxWord8X64 3# 118#
  1015# -> wMaxWord8X64 3# 119#
  1016# -> wMaxWord8X64 3# 120#
  1017# -> wMaxWord8X64 3# 121#
  1018# -> wMaxWord8X64 3# 122#
  1019# -> wMaxWord8X64 3# 123#
  1020# -> wMaxWord8X64 3# 124#
  1021# -> wMaxWord8X64 3# 125#
  1022# -> wMaxWord8X64 3# 126#
  1023# -> wMaxWord8X64 3# 127#
  _ -> -1#
