-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnliftedFFITypes #-}
-- PrimFloatEncode acceptance slice: int/wordEncodeDouble#/Float# over a
-- fixed 86-lane corpus (indices 0..85, one observation per lane).
-- Each lane calls the pinned RTS encoder
-- (rts/StgPrimFloat.c:51-133) and observes the exact raw IEEE-754 bit
-- pattern (Double# via castDoubleToWord64#, Float# via
-- castFloatToWord32#); nothing is normalized, rounded, or reinterpreted.
-- Lane numbers match PrimFloatEncodeCheck.java in jvm/rts/test.
--
-- Call path: the Double declarations below byte-mirror pinned
-- GHC.Internal.Bignum.Primitives (foreign import ccall unsafe of
-- __int_encodeDouble / __word_encodeDouble). They are redeclared here
-- rather than imported so all four lanes share one mechanism: the Float
-- RTS symbols (__int_encodeFloat / __word_encodeFloat) have no
-- Haskell-level import anywhere in the pinned libraries, and the same
-- ccall shape covers them identically. All four symbols are exported by
-- the pinned RTS (rts/RtsSymbols.c). Observed fact: the Bignum.Primitives
-- import typechecks under the oracle GHC 9.14 but is hidden under the
-- PATH GHC 9.8.4; the redeclaration keeps this fixture independent of
-- that packaging difference.
--
-- Native capture (STAGED: run only after the heapclosure heavy owner
-- releases; do not run alongside it):
--   <oracle-ghc> -O1 -i<fixtures>/primfloatencode \
--     <fixtures>/primfloatencode/PrimFloatEncodeSliceNativeMain.hs \
--     -o primfloatencode-native
--   ./primfloatencode-native > primfloatencode-native.txt
-- then compare byte for byte with the JVM leg. Typecheck now:
--   <oracle-ghc> -fno-code -i<fixtures>/primfloatencode \
--     <fixtures>/primfloatencode/PrimFloatEncodeSlice.hs
-- where <oracle-ghc> is the pinned oracle GHC.
--
-- INT64_MIN lanes (15-18, 62-64): the pinned C code evaluates
-- (StgDouble/StgFloat)__abs(j), and __abs(INT64_MIN) wraps to the negative
-- input itself, so convert/scale stay negative and the trailing
-- `if (j < 0) r = -r` negation yields POSITIVE. The JVM port implements
-- exactly that order. Pinned-native capture primfloatencode-native.txt
-- (sha256 c0b4e72a8e9ff4d22a54505d8ab0bba1858f228aebee481e9b1b3f24b558ed90,
-- 86 lanes) confirms: lanes 15/16/17/18 = +2^63/+2^64/+0/+inf (lane 15
-- bit-identical to lane 14) and lanes 62/63/64 = +2^63f/+0/+inf. This
-- capture is the arbiter: any disagreement here is evidence about the
-- pinned toolchain, never a cue to weaken a row.
--
-- Order-witness lanes (49, 85): the pinned convert-then-scale sequence
-- rounds twice; a single exact-rational parse rounds once and yields a
-- different pattern (0x3 vs 0x2). Native must show 0x2; if it does not,
-- the pinned-semantics premise itself is falsified and needs an ADR, not
-- a fixture edit.
module PrimFloatEncodeSlice (entry) where

import GHC.Exts

foreign import ccall unsafe "__int_encodeDouble" intEncodeDouble# :: Int# -> Int# -> Double#
foreign import ccall unsafe "__word_encodeDouble" wordEncodeDouble# :: Word# -> Int# -> Double#
foreign import ccall unsafe "__int_encodeFloat" intEncodeFloat# :: Int# -> Int# -> Float#
foreign import ccall unsafe "__word_encodeFloat" wordEncodeFloat# :: Word# -> Int# -> Float#

{-# NOINLINE intDBits #-}
intDBits :: Int# -> Int# -> Int#
intDBits m e = word2Int# (word64ToWord# (castDoubleToWord64# (intEncodeDouble# m e)))

{-# NOINLINE wordDBits #-}
wordDBits :: Word# -> Int# -> Int#
wordDBits m e = word2Int# (word64ToWord# (castDoubleToWord64# (wordEncodeDouble# m e)))

{-# NOINLINE intFBits #-}
intFBits :: Int# -> Int# -> Int#
intFBits m e = word2Int# (word32ToWord# (castFloatToWord32# (intEncodeFloat# m e)))

{-# NOINLINE wordFBits #-}
wordFBits :: Word# -> Int# -> Int#
wordFBits m e = word2Int# (word32ToWord# (castFloatToWord32# (wordEncodeFloat# m e)))

entry :: Int# -> Int#
entry n = case n of
  0# -> intDBits 0# 0# -- intD: zero mantissa
  1# -> intDBits 0# 12345# -- intD: zero ignores exponent
  2# -> intDBits 0# 1099511627776# -- intD: zero, huge exponent
  3# -> intDBits 1# 0# -- intD: 1.0
  4# -> intDBits 1# 1# -- intD: 2.0
  5# -> intDBits 1# (negateInt# 1#) -- intD: 0.5
  6# -> intDBits (negateInt# 1#) 0# -- intD: -1.0
  7# -> intDBits (negateInt# 1#) (negateInt# 2000#) -- intD: -0.0
  8# -> intDBits 1# (negateInt# 2000#) -- intD: +0.0
  9# -> intDBits 1# 2000# -- intD: +inf
  10# -> intDBits (negateInt# 1#) 2000# -- intD: -inf
  11# -> intDBits 1# (negateInt# 1074#) -- intD: min subnormal
  12# -> intDBits 1# (negateInt# 1075#) -- intD: tie -> +0
  13# -> intDBits 3# (negateInt# 1076#) -- intD: 0.75 ulp -> 1
  14# -> intDBits 9223372036854775807# 0# -- intD: maxInt -> 2^63
  15# -> intDBits (negateInt# 9223372036854775807# -# 1#) 0# -- intD: minInt -> +2^63 (0x43E0000000000000; capture lane 15, primfloatencode-native.txt sha c0b4e72a)
  16# -> intDBits (negateInt# 9223372036854775807# -# 1#) 1# -- intD: minInt -> +2^64 (0x43F0000000000000; capture lane 16)
  17# -> intDBits (negateInt# 9223372036854775807# -# 1#) (negateInt# 2000#) -- intD: minInt -> +0.0 (0x0000000000000000; capture lane 17)
  18# -> intDBits (negateInt# 9223372036854775807# -# 1#) 2000# -- intD: minInt -> +inf (0x7FF0000000000000; capture lane 18)
  19# -> intDBits 9007199254740993# 0# -- intD: 2^53+1 tie -> 2^53
  20# -> intDBits 9007199254740995# 0# -- intD: 2^53+3 tie -> 2^53+4
  21# -> intDBits (negateInt# 9007199254740993#) 0# -- intD: -(2^53)
  22# -> intDBits 9007199254740993# (negateInt# 53#) -- intD: 2^53 x 2^-53 = 1.0
  23# -> intDBits 9223372036854775807# 5# -- intD: 2^63 x 32 = 2^68
  24# -> intDBits 1# 2147483647# -- intD: INT_MAX, no clamp
  25# -> intDBits 1# 2147483648# -- intD: clamps to INT_MAX
  26# -> intDBits 1# 1099511627776# -- intD: 2^40 clamps
  27# -> intDBits 1# (negateInt# 1099511627776#) -- intD: -2^40 clamps
  28# -> intDBits 1# (negateInt# 2147483648#) -- intD: INT_MIN, no clamp
  29# -> intDBits 1# (negateInt# 2147483648# -# 1#) -- intD: clamps to INT_MIN
  30# -> intDBits (negateInt# 7#) 100# -- intD: -(1.75 x 2^102)
  31# -> intDBits 3# (negateInt# 30#) -- intD: 1.5 x 2^-29
  32# -> wordDBits 0## 0# -- wordD: zero mantissa
  33# -> wordDBits 0## (negateInt# 1099511627776#) -- wordD: zero, huge negative exponent
  34# -> wordDBits 1## 0# -- wordD: 1.0
  35# -> wordDBits 0xFFFFFFFFFFFFFFFF## 0# -- wordD: 2^64-1 -> 2^64
  36# -> wordDBits 0x8000000000000000## 0# -- wordD: 2^63 exact
  37# -> wordDBits 0x8000000000000001## 0# -- wordD: 2^63+1 -> 2^63
  38# -> wordDBits 0x8000000000000400## 0# -- wordD: midpoint tie -> even
  39# -> wordDBits 0x8000000000000401## 0# -- wordD: -> 2^63+2048
  40# -> wordDBits 0xFFFFFFFFFFFFFFFF## (negateInt# 2000#) -- wordD: +0.0
  41# -> wordDBits 0xFFFFFFFFFFFFFFFF## 1000# -- wordD: +inf
  42# -> wordDBits 0x8000000000000000## (negateInt# 1137#) -- wordD: 2^-1074
  43# -> wordDBits 0x8000000000000000## (negateInt# 1138#) -- wordD: 2^-1075 tie -> 0
  44# -> wordDBits 0xC000000000000000## (negateInt# 1138#) -- wordD: 3 x 2^-1076 -> 1
  45# -> wordDBits 0xFFFFFFFFFFFFF800## 0# -- wordD: 2^64-2048 exact
  46# -> wordDBits 0xFFFFFFFFFFFFFC00## 0# -- wordD: midpoint tie -> 2^64
  47# -> wordDBits 0xFFFFFFFFFFFFFFFF## 1099511627776# -- wordD: +inf
  48# -> wordDBits 5## (negateInt# 1099511627776#) -- wordD: +0.0
  49# -> wordDBits 0x50000000000001## (negateInt# 1127#) -- wordD: order witness -> 0x2
  50# -> intFBits 0# 0# -- intF: zero mantissa
  51# -> intFBits 0# 999# -- intF: zero ignores exponent
  52# -> intFBits 1# 0# -- intF: 1.0f
  53# -> intFBits (negateInt# 1#) 0# -- intF: -1.0f
  54# -> intFBits (negateInt# 1#) (negateInt# 2000#) -- intF: -0.0f
  55# -> intFBits 1# (negateInt# 2000#) -- intF: +0.0f
  56# -> intFBits 1# 2000# -- intF: +inf
  57# -> intFBits (negateInt# 1#) 2000# -- intF: -inf
  58# -> intFBits 1# (negateInt# 149#) -- intF: min subnormal
  59# -> intFBits 1# (negateInt# 150#) -- intF: tie -> +0
  60# -> intFBits 3# (negateInt# 151#) -- intF: 0.75 ulp -> 1
  61# -> intFBits 9223372036854775807# 0# -- intF: maxInt -> 2^63f
  62# -> intFBits (negateInt# 9223372036854775807# -# 1#) 0# -- intF: minInt -> +2^63f (0x5F000000; capture lane 62, primfloatencode-native.txt sha c0b4e72a)
  63# -> intFBits (negateInt# 9223372036854775807# -# 1#) (negateInt# 2000#) -- intF: minInt -> +0.0f (0x00000000; capture lane 63)
  64# -> intFBits (negateInt# 9223372036854775807# -# 1#) 200# -- intF: minInt -> +inf (0x7F800000; capture lane 64)
  65# -> intFBits 16777217# 0# -- intF: 2^24+1 tie -> 2^24
  66# -> intFBits 16777219# 0# -- intF: 2^24+3 tie -> 2^24+4
  67# -> intFBits (negateInt# 16777217#) 0# -- intF: -(2^24)
  68# -> intFBits 1# 2147483647# -- intF: INT_MAX
  69# -> intFBits 1# 1099511627776# -- intF: 2^40 clamps
  70# -> intFBits 1# (negateInt# 1099511627776#) -- intF: -2^40 clamps
  71# -> intFBits 7# (negateInt# 30#) -- intF: 1.75 x 2^-28
  72# -> intFBits 16777217# (negateInt# 24#) -- intF: 2^24 x 2^-24 = 1.0f
  73# -> wordFBits 0## 0# -- wordF: zero mantissa
  74# -> wordFBits 0xFFFFFFFFFFFFFFFF## 0# -- wordF: 2^64-1 -> 2^64f
  75# -> wordFBits 0x8000000000000000## 0# -- wordF: 2^63f exact
  76# -> wordFBits 0x8000008000000000## 0# -- wordF: 2^63+2^39 tie -> even
  77# -> wordFBits 0x8000008000000001## 0# -- wordF: -> 2^63+2^40
  78# -> wordFBits 0xFFFFFF0000000000## 0# -- wordF: 2^64-2^40 exact
  79# -> wordFBits 0xFFFFFF8000000000## 0# -- wordF: midpoint tie -> 2^64
  80# -> wordFBits 0x8000000000000000## (negateInt# 211#) -- wordF: 2^-148
  81# -> wordFBits 0x8000000000000000## (negateInt# 212#) -- wordF: 2^-149
  82# -> wordFBits 0x8000000000000000## (negateInt# 213#) -- wordF: 2^-150 tie -> 0
  83# -> wordFBits 9## 1099511627776# -- wordF: +inf
  84# -> wordFBits 9## (negateInt# 1099511627776#) -- wordF: +0.0f
  85# -> wordFBits 20971521## (negateInt# 172#) -- wordF: order witness -> 0x2
  _ -> negateInt# 1#
