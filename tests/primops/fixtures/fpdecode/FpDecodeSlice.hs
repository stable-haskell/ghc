-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 FP-decode slice: decodeDouble_2Int#, decodeDouble_Int64#,
-- decodeFloat_Int# over the fixed edges.json corpus (59 edges, one index
-- per result lane: 160 observations). Native compile with pinned GHC -O1;
-- export with ghc-jvm-frontend --jstg-out DIR -O1 -no-link FpDecodeSlice.hs.
-- Observation policy fixed before capture: every lane observes exact raw
-- integer bits (Word# via word2Int#, Int64# via int64ToInt#); NaN payloads
-- and signs compare exactly, never normalized. FPEXACT-001: the _2Int
-- zero-sign lanes (indices 0 and 4) are JVM-target-pinned (raw sign);
-- pinned native leaves man_sign stale there (native defect, garbage that
-- disagrees O0/O1), so native values at 0/4 are recorded as observed and
-- never qualify the JVM pin. All other indices are exact native/JVM.
module FpDecodeSlice (entry) where

import GHC.Exts

{-# NOINLINE d2iSign #-}
d2iSign :: Word# -> Int#
d2iSign x = case decodeDouble_2Int# (castWord64ToDouble# (wordToWord64# x)) of
  (# s, _, _, _ #) -> s

{-# NOINLINE d2iHi #-}
d2iHi :: Word# -> Int#
d2iHi x = case decodeDouble_2Int# (castWord64ToDouble# (wordToWord64# x)) of
  (# _, h, _, _ #) -> word2Int# h

{-# NOINLINE d2iLo #-}
d2iLo :: Word# -> Int#
d2iLo x = case decodeDouble_2Int# (castWord64ToDouble# (wordToWord64# x)) of
  (# _, _, l, _ #) -> word2Int# l

{-# NOINLINE d2iExp #-}
d2iExp :: Word# -> Int#
d2iExp x = case decodeDouble_2Int# (castWord64ToDouble# (wordToWord64# x)) of
  (# _, _, _, e #) -> e

{-# NOINLINE d64Mant #-}
d64Mant :: Word# -> Int#
d64Mant x = case decodeDouble_Int64# (castWord64ToDouble# (wordToWord64# x)) of
  (# m, _ #) -> int64ToInt# m

{-# NOINLINE d64Exp #-}
d64Exp :: Word# -> Int#
d64Exp x = case decodeDouble_Int64# (castWord64ToDouble# (wordToWord64# x)) of
  (# _, e #) -> e

{-# NOINLINE fMant #-}
fMant :: Word# -> Int#
fMant x = case decodeFloat_Int# (castWord32ToFloat# (wordToWord32# x)) of
  (# m, _ #) -> m

{-# NOINLINE fExp #-}
fExp :: Word# -> Int#
fExp x = case decodeFloat_Int# (castWord32ToFloat# (wordToWord32# x)) of
  (# _, e #) -> e

entry :: Int# -> Int#
entry n = case n of
  0# -> d2iSign 0x0000000000000000## -- D2I sign: plus-zero
  1# -> d2iHi 0x0000000000000000## -- D2I hi: plus-zero
  2# -> d2iLo 0x0000000000000000## -- D2I lo: plus-zero
  3# -> d2iExp 0x0000000000000000## -- D2I exp: plus-zero
  4# -> d2iSign 0x8000000000000000## -- D2I sign: minus-zero
  5# -> d2iHi 0x8000000000000000## -- D2I hi: minus-zero
  6# -> d2iLo 0x8000000000000000## -- D2I lo: minus-zero
  7# -> d2iExp 0x8000000000000000## -- D2I exp: minus-zero
  8# -> d2iSign 0x0000000000000001## -- D2I sign: min-subnormal
  9# -> d2iHi 0x0000000000000001## -- D2I hi: min-subnormal
  10# -> d2iLo 0x0000000000000001## -- D2I lo: min-subnormal
  11# -> d2iExp 0x0000000000000001## -- D2I exp: min-subnormal
  12# -> d2iSign 0x000fffffffffffff## -- D2I sign: max-subnormal
  13# -> d2iHi 0x000fffffffffffff## -- D2I hi: max-subnormal
  14# -> d2iLo 0x000fffffffffffff## -- D2I lo: max-subnormal
  15# -> d2iExp 0x000fffffffffffff## -- D2I exp: max-subnormal
  16# -> d2iSign 0x0000000000000100## -- D2I sign: subnormal-many-iters
  17# -> d2iHi 0x0000000000000100## -- D2I hi: subnormal-many-iters
  18# -> d2iLo 0x0000000000000100## -- D2I lo: subnormal-many-iters
  19# -> d2iExp 0x0000000000000100## -- D2I exp: subnormal-many-iters
  20# -> d2iSign 0x8000000000000001## -- D2I sign: neg-min-subnormal
  21# -> d2iHi 0x8000000000000001## -- D2I hi: neg-min-subnormal
  22# -> d2iLo 0x8000000000000001## -- D2I lo: neg-min-subnormal
  23# -> d2iExp 0x8000000000000001## -- D2I exp: neg-min-subnormal
  24# -> d2iSign 0x0010000000000000## -- D2I sign: min-normal
  25# -> d2iHi 0x0010000000000000## -- D2I hi: min-normal
  26# -> d2iLo 0x0010000000000000## -- D2I lo: min-normal
  27# -> d2iExp 0x0010000000000000## -- D2I exp: min-normal
  28# -> d2iSign 0x0010000000000001## -- D2I sign: min-normal-plus-1ulp
  29# -> d2iHi 0x0010000000000001## -- D2I hi: min-normal-plus-1ulp
  30# -> d2iLo 0x0010000000000001## -- D2I lo: min-normal-plus-1ulp
  31# -> d2iExp 0x0010000000000001## -- D2I exp: min-normal-plus-1ulp
  32# -> d2iSign 0x000fffffffffffff## -- D2I sign: max-subnormal-hidden-boundary
  33# -> d2iHi 0x000fffffffffffff## -- D2I hi: max-subnormal-hidden-boundary
  34# -> d2iLo 0x000fffffffffffff## -- D2I lo: max-subnormal-hidden-boundary
  35# -> d2iExp 0x000fffffffffffff## -- D2I exp: max-subnormal-hidden-boundary
  36# -> d2iSign 0x3ff0000000000000## -- D2I sign: one
  37# -> d2iHi 0x3ff0000000000000## -- D2I hi: one
  38# -> d2iLo 0x3ff0000000000000## -- D2I lo: one
  39# -> d2iExp 0x3ff0000000000000## -- D2I exp: one
  40# -> d2iSign 0xbff0000000000000## -- D2I sign: minus-one
  41# -> d2iHi 0xbff0000000000000## -- D2I hi: minus-one
  42# -> d2iLo 0xbff0000000000000## -- D2I lo: minus-one
  43# -> d2iExp 0xbff0000000000000## -- D2I exp: minus-one
  44# -> d2iSign 0x4004000000000000## -- D2I sign: two-and-half
  45# -> d2iHi 0x4004000000000000## -- D2I hi: two-and-half
  46# -> d2iLo 0x4004000000000000## -- D2I lo: two-and-half
  47# -> d2iExp 0x4004000000000000## -- D2I exp: two-and-half
  48# -> d2iSign 0xc000000000000000## -- D2I sign: minus-two
  49# -> d2iHi 0xc000000000000000## -- D2I hi: minus-two
  50# -> d2iLo 0xc000000000000000## -- D2I lo: minus-two
  51# -> d2iExp 0xc000000000000000## -- D2I exp: minus-two
  52# -> d2iSign 0x7fefffffffffffff## -- D2I sign: max-finite
  53# -> d2iHi 0x7fefffffffffffff## -- D2I hi: max-finite
  54# -> d2iLo 0x7fefffffffffffff## -- D2I lo: max-finite
  55# -> d2iExp 0x7fefffffffffffff## -- D2I exp: max-finite
  56# -> d2iSign 0x7ff0000000000000## -- D2I sign: plus-infinity
  57# -> d2iHi 0x7ff0000000000000## -- D2I hi: plus-infinity
  58# -> d2iLo 0x7ff0000000000000## -- D2I lo: plus-infinity
  59# -> d2iExp 0x7ff0000000000000## -- D2I exp: plus-infinity
  60# -> d2iSign 0xfff0000000000000## -- D2I sign: minus-infinity
  61# -> d2iHi 0xfff0000000000000## -- D2I hi: minus-infinity
  62# -> d2iLo 0xfff0000000000000## -- D2I lo: minus-infinity
  63# -> d2iExp 0xfff0000000000000## -- D2I exp: minus-infinity
  64# -> d2iSign 0x7ff8000000000000## -- D2I sign: nan-canonical
  65# -> d2iHi 0x7ff8000000000000## -- D2I hi: nan-canonical
  66# -> d2iLo 0x7ff8000000000000## -- D2I lo: nan-canonical
  67# -> d2iExp 0x7ff8000000000000## -- D2I exp: nan-canonical
  68# -> d2iSign 0x7ff923456789abcd## -- D2I sign: nan-payload-plus
  69# -> d2iHi 0x7ff923456789abcd## -- D2I hi: nan-payload-plus
  70# -> d2iLo 0x7ff923456789abcd## -- D2I lo: nan-payload-plus
  71# -> d2iExp 0x7ff923456789abcd## -- D2I exp: nan-payload-plus
  72# -> d2iSign 0xfff923456789abcd## -- D2I sign: nan-payload-minus
  73# -> d2iHi 0xfff923456789abcd## -- D2I hi: nan-payload-minus
  74# -> d2iLo 0xfff923456789abcd## -- D2I lo: nan-payload-minus
  75# -> d2iExp 0xfff923456789abcd## -- D2I exp: nan-payload-minus
  76# -> d2iSign 0x7fffffffffffffff## -- D2I sign: nan-max-payload-plus
  77# -> d2iHi 0x7fffffffffffffff## -- D2I hi: nan-max-payload-plus
  78# -> d2iLo 0x7fffffffffffffff## -- D2I lo: nan-max-payload-plus
  79# -> d2iExp 0x7fffffffffffffff## -- D2I exp: nan-max-payload-plus
  80# -> d2iSign 0xffffffffffffffff## -- D2I sign: nan-max-payload-minus
  81# -> d2iHi 0xffffffffffffffff## -- D2I hi: nan-max-payload-minus
  82# -> d2iLo 0xffffffffffffffff## -- D2I lo: nan-max-payload-minus
  83# -> d2iExp 0xffffffffffffffff## -- D2I exp: nan-max-payload-minus
  84# -> d64Mant 0x0000000000000000## -- D64 mant: plus-zero
  85# -> d64Exp 0x0000000000000000## -- D64 exp: plus-zero
  86# -> d64Mant 0x8000000000000000## -- D64 mant: minus-zero
  87# -> d64Exp 0x8000000000000000## -- D64 exp: minus-zero
  88# -> d64Mant 0x0000000000000001## -- D64 mant: min-subnormal
  89# -> d64Exp 0x0000000000000001## -- D64 exp: min-subnormal
  90# -> d64Mant 0x000fffffffffffff## -- D64 mant: max-subnormal
  91# -> d64Exp 0x000fffffffffffff## -- D64 exp: max-subnormal
  92# -> d64Mant 0x0000000000000100## -- D64 mant: subnormal-many-iters
  93# -> d64Exp 0x0000000000000100## -- D64 exp: subnormal-many-iters
  94# -> d64Mant 0x8000000000000001## -- D64 mant: neg-min-subnormal
  95# -> d64Exp 0x8000000000000001## -- D64 exp: neg-min-subnormal
  96# -> d64Mant 0x0010000000000000## -- D64 mant: min-normal
  97# -> d64Exp 0x0010000000000000## -- D64 exp: min-normal
  98# -> d64Mant 0x0010000000000001## -- D64 mant: min-normal-plus-1ulp
  99# -> d64Exp 0x0010000000000001## -- D64 exp: min-normal-plus-1ulp
  100# -> d64Mant 0x3ff0000000000000## -- D64 mant: one
  101# -> d64Exp 0x3ff0000000000000## -- D64 exp: one
  102# -> d64Mant 0xbff0000000000000## -- D64 mant: minus-one
  103# -> d64Exp 0xbff0000000000000## -- D64 exp: minus-one
  104# -> d64Mant 0x4004000000000000## -- D64 mant: two-and-half
  105# -> d64Exp 0x4004000000000000## -- D64 exp: two-and-half
  106# -> d64Mant 0xc000000000000000## -- D64 mant: minus-two
  107# -> d64Exp 0xc000000000000000## -- D64 exp: minus-two
  108# -> d64Mant 0x7fefffffffffffff## -- D64 mant: max-finite
  109# -> d64Exp 0x7fefffffffffffff## -- D64 exp: max-finite
  110# -> d64Mant 0x7ff0000000000000## -- D64 mant: plus-infinity
  111# -> d64Exp 0x7ff0000000000000## -- D64 exp: plus-infinity
  112# -> d64Mant 0xfff0000000000000## -- D64 mant: minus-infinity
  113# -> d64Exp 0xfff0000000000000## -- D64 exp: minus-infinity
  114# -> d64Mant 0x7ff8000000000000## -- D64 mant: nan-canonical
  115# -> d64Exp 0x7ff8000000000000## -- D64 exp: nan-canonical
  116# -> d64Mant 0x7ff923456789abcd## -- D64 mant: nan-payload-plus
  117# -> d64Exp 0x7ff923456789abcd## -- D64 exp: nan-payload-plus
  118# -> d64Mant 0xfff923456789abcd## -- D64 mant: nan-payload-minus
  119# -> d64Exp 0xfff923456789abcd## -- D64 exp: nan-payload-minus
  120# -> d64Mant 0x7fffffffffffffff## -- D64 mant: nan-max-payload-plus
  121# -> d64Exp 0x7fffffffffffffff## -- D64 exp: nan-max-payload-plus
  122# -> d64Mant 0xffffffffffffffff## -- D64 mant: nan-max-payload-minus
  123# -> d64Exp 0xffffffffffffffff## -- D64 exp: nan-max-payload-minus
  124# -> fMant 0x00000000## -- F mant: plus-zero
  125# -> fExp 0x00000000## -- F exp: plus-zero
  126# -> fMant 0x80000000## -- F mant: minus-zero
  127# -> fExp 0x80000000## -- F exp: minus-zero
  128# -> fMant 0x00000001## -- F mant: min-subnormal
  129# -> fExp 0x00000001## -- F exp: min-subnormal
  130# -> fMant 0x007fffff## -- F mant: max-subnormal
  131# -> fExp 0x007fffff## -- F exp: max-subnormal
  132# -> fMant 0x00000100## -- F mant: subnormal-many-iters
  133# -> fExp 0x00000100## -- F exp: subnormal-many-iters
  134# -> fMant 0x80000001## -- F mant: neg-min-subnormal
  135# -> fExp 0x80000001## -- F exp: neg-min-subnormal
  136# -> fMant 0x00800000## -- F mant: min-normal
  137# -> fExp 0x00800000## -- F exp: min-normal
  138# -> fMant 0x00800001## -- F mant: min-normal-plus-1ulp
  139# -> fExp 0x00800001## -- F exp: min-normal-plus-1ulp
  140# -> fMant 0x3f800000## -- F mant: one
  141# -> fExp 0x3f800000## -- F exp: one
  142# -> fMant 0xbfc00000## -- F mant: minus-one-and-half
  143# -> fExp 0xbfc00000## -- F exp: minus-one-and-half
  144# -> fMant 0x7f7fffff## -- F mant: max-finite
  145# -> fExp 0x7f7fffff## -- F exp: max-finite
  146# -> fMant 0x7f800000## -- F mant: plus-infinity
  147# -> fExp 0x7f800000## -- F exp: plus-infinity
  148# -> fMant 0xff800000## -- F mant: minus-infinity
  149# -> fExp 0xff800000## -- F exp: minus-infinity
  150# -> fMant 0x7fc00000## -- F mant: nan-canonical
  151# -> fExp 0x7fc00000## -- F exp: nan-canonical
  152# -> fMant 0x7fd23456## -- F mant: nan-payload-plus
  153# -> fExp 0x7fd23456## -- F exp: nan-payload-plus
  154# -> fMant 0xffd23456## -- F mant: nan-payload-minus
  155# -> fExp 0xffd23456## -- F exp: nan-payload-minus
  156# -> fMant 0x7fffffff## -- F mant: nan-max-payload-plus
  157# -> fExp 0x7fffffff## -- F exp: nan-max-payload-plus
  158# -> fMant 0xffffffff## -- F mant: nan-max-payload-minus
  159# -> fExp 0xffffffff## -- F exp: nan-max-payload-minus
  _ -> -1#
