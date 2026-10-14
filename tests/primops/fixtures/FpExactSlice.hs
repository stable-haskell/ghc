-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 fp-exact slice: minDouble#, maxDouble#, minFloat#, maxFloat#,
-- decodeDouble_2Int#, decodeDouble_Int64#, decodeFloat_Int#.
-- Native compile with pinned GHC -O0 and -O1; export with
-- ghc-jvm-frontend --jstg-out DIR -O1 -no-link FpExactSlice.hs.
--
-- FROZEN observation policy (criterion 10), fixed before capture:
-- P1 min/max of two non-NaN operands that are not a mixed (+0,-0) pair:
--    exact raw result bits (double: full Word64; float: zero-extended Word32).
-- P2 min/max with any NaN operand: only the self-inequality predicate
--    (r /= r), never payload/sign/bits. Vendor primops.txt.pp leaves the
--    NaN-operand selection explicitly "unspecified"; ARM64 native returns
--    the non-NaN operand (FMIN/FMAX minimumNumber) while the JVM facet
--    returns NaN (Math.min/max IEEE 754-2019 minimum/maximum). Both are
--    conformant; haskell mode records these indices observation-only.
-- P3 mixed (+0,-0)/(-0,+0) pairs: JVM facet pins exact bits (min -> -0,
--    max -> +0); haskell mode records observation-only, since the vendor
--    leaves numerically-equal selection unspecified and x86-MINSD (second
--    operand) already disagrees with ARM-FMIN (-0/+0) natively.
-- P4 identical-operand pairs: exact bits (selection immaterial).
-- P5 subnormals and infinities in non-NaN pairs: exact bits everywhere.
-- P6 all three decodes: exact integer comparison of every component on
--    every input, including zeros, subnormals, infinities and NaNs of any
--    payload/sign. The vendor states no latitude for decode; the out-of-line
--    implementation is deterministic bit manipulation and the JVM facet
--    reproduces it bit-exactly. Any mismatch is a wrong-emitter finding,
--    never normalised. If O0/O1 disagree, that is a separate finding.
-- P7 min/max/decode perform no rounding (selection + decomposition only).
-- P8 decode inputs include distinct NaN payloads/signs; outputs are plain
--    integers compared exactly (no NaN-predicate laundering).
--
-- Indices 6,7,19-22,29,30,42-45,52,53,65-68,75,76,88-91 are
-- observation-only under P2/P3 (24 indices); the other 172 are exact.
module FpExactSlice (entry) where

import GHC.Exts
import GHC.Prim

{-# NOINLINE minD #-}
minD :: Word# -> Word# -> Int#
minD x y = word2Int# (word64ToWord# (castDoubleToWord64#
  (minDouble# (castWord64ToDouble# (wordToWord64# x))
              (castWord64ToDouble# (wordToWord64# y)))))

{-# NOINLINE minDNaN #-}
minDNaN :: Word# -> Word# -> Int#
minDNaN x y = case minDouble# (castWord64ToDouble# (wordToWord64# x))
                            (castWord64ToDouble# (wordToWord64# y)) of
  r -> r /=## r

{-# NOINLINE maxD #-}
maxD :: Word# -> Word# -> Int#
maxD x y = word2Int# (word64ToWord# (castDoubleToWord64#
  (maxDouble# (castWord64ToDouble# (wordToWord64# x))
              (castWord64ToDouble# (wordToWord64# y)))))

{-# NOINLINE maxDNaN #-}
maxDNaN :: Word# -> Word# -> Int#
maxDNaN x y = case maxDouble# (castWord64ToDouble# (wordToWord64# x))
                            (castWord64ToDouble# (wordToWord64# y)) of
  r -> r /=## r

{-# NOINLINE minF #-}
minF :: Word# -> Word# -> Int#
minF x y = word2Int# (word32ToWord# (castFloatToWord32#
  (minFloat# (castWord32ToFloat# (wordToWord32# x))
             (castWord32ToFloat# (wordToWord32# y)))))

{-# NOINLINE minFNaN #-}
minFNaN :: Word# -> Word# -> Int#
minFNaN x y = case minFloat# (castWord32ToFloat# (wordToWord32# x))
                           (castWord32ToFloat# (wordToWord32# y)) of
  r -> neFloat# r r

{-# NOINLINE maxF #-}
maxF :: Word# -> Word# -> Int#
maxF x y = word2Int# (word32ToWord# (castFloatToWord32#
  (maxFloat# (castWord32ToFloat# (wordToWord32# x))
             (castWord32ToFloat# (wordToWord32# y)))))

{-# NOINLINE maxFNaN #-}
maxFNaN :: Word# -> Word# -> Int#
maxFNaN x y = case maxFloat# (castWord32ToFloat# (wordToWord32# x))
                           (castWord32ToFloat# (wordToWord32# y)) of
  r -> neFloat# r r

{-# NOINLINE decD2 #-}
decD2 :: Word# -> Int# -> Int#
decD2 x s = case decodeDouble_2Int# (castWord64ToDouble# (wordToWord64# x)) of
  (# sign, hi, lo, e #) -> case s of
    0# -> sign
    1# -> word2Int# hi
    2# -> word2Int# lo
    _ -> e

{-# NOINLINE decD64 #-}
decD64 :: Word# -> Int# -> Int#
decD64 x s = case decodeDouble_Int64# (castWord64ToDouble# (wordToWord64# x)) of
  (# m, e #) -> case s of
    0# -> int64ToInt# m
    _ -> e

{-# NOINLINE decF #-}
decF :: Word# -> Int# -> Int#
decF x s = case decodeFloat_Int# (castWord32ToFloat# (wordToWord32# x)) of
  (# m, e #) -> case s of
    0# -> m
    _ -> e

entry :: Int# -> Int#
entry n = case n of
  -- minDouble#: exact bits except P2/P3 observation-only indices.
  0# -> minD 0x3ff0000000000000## 0x4000000000000000## -- minD: 1,2 -> 1
  1# -> minD 0x4000000000000000## 0x3ff0000000000000## -- minD: 2,1 -> 1
  2# -> minD 0xc000000000000000## 0xbff0000000000000## -- minD: -2,-1 -> -2
  3# -> minD 0xbff0000000000000## 0x3ff0000000000000## -- minD: -1,1 -> -1
  4# -> minD 0x0000000000000000## 0x0000000000000000## -- minD: +0,+0
  5# -> minD 0x8000000000000000## 0x8000000000000000## -- minD: -0,-0
  6# -> minD 0x0000000000000000## 0x8000000000000000## -- minD P3: +0,-0
  7# -> minD 0x8000000000000000## 0x0000000000000000## -- minD P3: -0,+0
  8# -> minD 0x7ff0000000000000## 0x3ff0000000000000## -- minD: +inf,1 -> 1
  9# -> minD 0x3ff0000000000000## 0x7ff0000000000000## -- minD: 1,+inf -> 1
  10# -> minD 0xfff0000000000000## 0x3ff0000000000000## -- minD: -inf,1 -> -inf
  11# -> minD 0x3ff0000000000000## 0xfff0000000000000## -- minD: 1,-inf -> -inf
  12# -> minD 0x7ff0000000000000## 0x7ff0000000000000## -- minD: +inf,+inf
  13# -> minD 0xfff0000000000000## 0xfff0000000000000## -- minD: -inf,-inf
  14# -> minD 0x7ff0000000000000## 0xfff0000000000000## -- minD: +inf,-inf -> -inf
  15# -> minD 0x0000000000000001## 0x0000000000000000## -- minD: minsub,+0 -> +0
  16# -> minD 0x0000000000000001## 0x0010000000000000## -- minD: minsub,minnorm
  17# -> minD 0x7fefffffffffffff## 0x7ff0000000000000## -- minD: maxdbl,+inf
  18# -> minD 0xffefffffffffffff## 0xfff0000000000000## -- minD: -maxdbl,-inf
  19# -> minDNaN 0x7ff8000000000000## 0x3ff0000000000000## -- minD P2: NaN,1
  20# -> minDNaN 0x3ff0000000000000## 0x7ff8000000000000## -- minD P2: 1,NaN
  21# -> minDNaN 0x7ff8000000000000## 0x7ff8000000000000## -- minD P2: NaN,NaN
  22# -> minDNaN 0xfff8123456789abc## 0x0000000000000000## -- minD P2: -NaNpl,+0
  -- maxDouble#.
  23# -> maxD 0x3ff0000000000000## 0x4000000000000000## -- maxD: 1,2 -> 2
  24# -> maxD 0x4000000000000000## 0x3ff0000000000000## -- maxD: 2,1 -> 2
  25# -> maxD 0xc000000000000000## 0xbff0000000000000## -- maxD: -2,-1 -> -1
  26# -> maxD 0xbff0000000000000## 0x3ff0000000000000## -- maxD: -1,1 -> 1
  27# -> maxD 0x0000000000000000## 0x0000000000000000## -- maxD: +0,+0
  28# -> maxD 0x8000000000000000## 0x8000000000000000## -- maxD: -0,-0
  29# -> maxD 0x0000000000000000## 0x8000000000000000## -- maxD P3: +0,-0
  30# -> maxD 0x8000000000000000## 0x0000000000000000## -- maxD P3: -0,+0
  31# -> maxD 0x7ff0000000000000## 0x3ff0000000000000## -- maxD: +inf,1 -> +inf
  32# -> maxD 0x3ff0000000000000## 0x7ff0000000000000## -- maxD: 1,+inf -> +inf
  33# -> maxD 0xfff0000000000000## 0x3ff0000000000000## -- maxD: -inf,1 -> 1
  34# -> maxD 0x3ff0000000000000## 0xfff0000000000000## -- maxD: 1,-inf -> 1
  35# -> maxD 0x7ff0000000000000## 0x7ff0000000000000## -- maxD: +inf,+inf
  36# -> maxD 0xfff0000000000000## 0xfff0000000000000## -- maxD: -inf,-inf
  37# -> maxD 0x7ff0000000000000## 0xfff0000000000000## -- maxD: +inf,-inf -> +inf
  38# -> maxD 0x0000000000000001## 0x0000000000000000## -- maxD: minsub,+0
  39# -> maxD 0x0000000000000001## 0x0010000000000000## -- maxD: minsub,minnorm
  40# -> maxD 0x7fefffffffffffff## 0x7ff0000000000000## -- maxD: maxdbl,+inf
  41# -> maxD 0xffefffffffffffff## 0xfff0000000000000## -- maxD: -maxdbl,-inf
  42# -> maxDNaN 0x7ff8000000000000## 0x3ff0000000000000## -- maxD P2: NaN,1
  43# -> maxDNaN 0x3ff0000000000000## 0x7ff8000000000000## -- maxD P2: 1,NaN
  44# -> maxDNaN 0x7ff8000000000000## 0x7ff8000000000000## -- maxD P2: NaN,NaN
  45# -> maxDNaN 0xfff8123456789abc## 0xfff0000000000000## -- maxD P2: -NaNpl,-inf
  -- minFloat#.
  46# -> minF 0x3f800000## 0x40000000## -- minF: 1,2 -> 1
  47# -> minF 0x40000000## 0x3f800000## -- minF: 2,1 -> 1
  48# -> minF 0xc0000000## 0xbf800000## -- minF: -2,-1 -> -2
  49# -> minF 0xbf800000## 0x3f800000## -- minF: -1,1 -> -1
  50# -> minF 0x00000000## 0x00000000## -- minF: +0,+0
  51# -> minF 0x80000000## 0x80000000## -- minF: -0,-0
  52# -> minF 0x00000000## 0x80000000## -- minF P3: +0,-0
  53# -> minF 0x80000000## 0x00000000## -- minF P3: -0,+0
  54# -> minF 0x7f800000## 0x3f800000## -- minF: +inf,1 -> 1
  55# -> minF 0x3f800000## 0x7f800000## -- minF: 1,+inf -> 1
  56# -> minF 0xff800000## 0x3f800000## -- minF: -inf,1 -> -inf
  57# -> minF 0x3f800000## 0xff800000## -- minF: 1,-inf -> -inf
  58# -> minF 0x7f800000## 0x7f800000## -- minF: +inf,+inf
  59# -> minF 0xff800000## 0xff800000## -- minF: -inf,-inf
  60# -> minF 0x7f800000## 0xff800000## -- minF: +inf,-inf -> -inf
  61# -> minF 0x00000001## 0x00000000## -- minF: minsub,+0 -> +0
  62# -> minF 0x00000001## 0x00800000## -- minF: minsub,minnorm
  63# -> minF 0x7f7fffff## 0x7f800000## -- minF: maxflt,+inf
  64# -> minF 0xff7fffff## 0xff800000## -- minF: -maxflt,-inf
  65# -> minFNaN 0x7fc00000## 0x3f800000## -- minF P2: NaN,1
  66# -> minFNaN 0x3f800000## 0x7fc00000## -- minF P2: 1,NaN
  67# -> minFNaN 0x7fc00000## 0x7fc00000## -- minF P2: NaN,NaN
  68# -> minFNaN 0xffc12345## 0x00000000## -- minF P2: -NaNpl,+0
  -- maxFloat#.
  69# -> maxF 0x3f800000## 0x40000000## -- maxF: 1,2 -> 2
  70# -> maxF 0x40000000## 0x3f800000## -- maxF: 2,1 -> 2
  71# -> maxF 0xc0000000## 0xbf800000## -- maxF: -2,-1 -> -1
  72# -> maxF 0xbf800000## 0x3f800000## -- maxF: -1,1 -> 1
  73# -> maxF 0x00000000## 0x00000000## -- maxF: +0,+0
  74# -> maxF 0x80000000## 0x80000000## -- maxF: -0,-0
  75# -> maxF 0x00000000## 0x80000000## -- maxF P3: +0,-0
  76# -> maxF 0x80000000## 0x00000000## -- maxF P3: -0,+0
  77# -> maxF 0x7f800000## 0x3f800000## -- maxF: +inf,1 -> +inf
  78# -> maxF 0x3f800000## 0x7f800000## -- maxF: 1,+inf -> +inf
  79# -> maxF 0xff800000## 0x3f800000## -- maxF: -inf,1 -> 1
  80# -> maxF 0x3f800000## 0xff800000## -- maxF: 1,-inf -> 1
  81# -> maxF 0x7f800000## 0x7f800000## -- maxF: +inf,+inf
  82# -> maxF 0xff800000## 0xff800000## -- maxF: -inf,-inf
  83# -> maxF 0x7f800000## 0xff800000## -- maxF: +inf,-inf -> +inf
  84# -> maxF 0x00000001## 0x00000000## -- maxF: minsub,+0
  85# -> maxF 0x00000001## 0x00800000## -- maxF: minsub,minnorm
  86# -> maxF 0x7f7fffff## 0x7f800000## -- maxF: maxflt,+inf
  87# -> maxF 0xff7fffff## 0xff800000## -- maxF: -maxflt,-inf
  88# -> maxFNaN 0x7fc00000## 0x3f800000## -- maxF P2: NaN,1
  89# -> maxFNaN 0x3f800000## 0x7fc00000## -- maxF P2: 1,NaN
  90# -> maxFNaN 0x7fc00000## 0x7fc00000## -- maxF P2: NaN,NaN
  91# -> maxFNaN 0xffc12345## 0xff800000## -- maxF P2: -NaNpl,-inf
  -- decodeDouble_2Int#: (sign, hi32, lo32, exp) per input. All P6 exact.
  92# -> decD2 0x0000000000000000## 0# -- decD2 +0 sign
  93# -> decD2 0x0000000000000000## 1# -- decD2 +0 hi
  94# -> decD2 0x0000000000000000## 2# -- decD2 +0 lo
  95# -> decD2 0x0000000000000000## 3# -- decD2 +0 exp
  96# -> decD2 0x8000000000000000## 0# -- decD2 -0 sign
  97# -> decD2 0x8000000000000000## 1# -- decD2 -0 hi
  98# -> decD2 0x8000000000000000## 2# -- decD2 -0 lo
  99# -> decD2 0x8000000000000000## 3# -- decD2 -0 exp
  100# -> decD2 0x0000000000000001## 0# -- decD2 minsub sign
  101# -> decD2 0x0000000000000001## 1# -- decD2 minsub hi
  102# -> decD2 0x0000000000000001## 2# -- decD2 minsub lo
  103# -> decD2 0x0000000000000001## 3# -- decD2 minsub exp
  104# -> decD2 0x000fffffffffffff## 0# -- decD2 maxsub sign
  105# -> decD2 0x000fffffffffffff## 1# -- decD2 maxsub hi
  106# -> decD2 0x000fffffffffffff## 2# -- decD2 maxsub lo
  107# -> decD2 0x000fffffffffffff## 3# -- decD2 maxsub exp
  108# -> decD2 0x0010000000000000## 0# -- decD2 minnorm sign
  109# -> decD2 0x0010000000000000## 1# -- decD2 minnorm hi
  110# -> decD2 0x0010000000000000## 2# -- decD2 minnorm lo
  111# -> decD2 0x0010000000000000## 3# -- decD2 minnorm exp
  112# -> decD2 0x3ff0000000000000## 0# -- decD2 1.0 sign
  113# -> decD2 0x3ff0000000000000## 1# -- decD2 1.0 hi
  114# -> decD2 0x3ff0000000000000## 2# -- decD2 1.0 lo
  115# -> decD2 0x3ff0000000000000## 3# -- decD2 1.0 exp
  116# -> decD2 0xc004000000000000## 0# -- decD2 -2.5 sign
  117# -> decD2 0xc004000000000000## 1# -- decD2 -2.5 hi
  118# -> decD2 0xc004000000000000## 2# -- decD2 -2.5 lo
  119# -> decD2 0xc004000000000000## 3# -- decD2 -2.5 exp
  120# -> decD2 0x3fb999999999999a## 0# -- decD2 0.1 sign
  121# -> decD2 0x3fb999999999999a## 1# -- decD2 0.1 hi
  122# -> decD2 0x3fb999999999999a## 2# -- decD2 0.1 lo
  123# -> decD2 0x3fb999999999999a## 3# -- decD2 0.1 exp
  124# -> decD2 0x7fefffffffffffff## 0# -- decD2 maxdbl sign
  125# -> decD2 0x7fefffffffffffff## 1# -- decD2 maxdbl hi
  126# -> decD2 0x7fefffffffffffff## 2# -- decD2 maxdbl lo
  127# -> decD2 0x7fefffffffffffff## 3# -- decD2 maxdbl exp
  128# -> decD2 0x7ff0000000000000## 0# -- decD2 +inf sign
  129# -> decD2 0x7ff0000000000000## 1# -- decD2 +inf hi
  130# -> decD2 0x7ff0000000000000## 2# -- decD2 +inf lo
  131# -> decD2 0x7ff0000000000000## 3# -- decD2 +inf exp
  132# -> decD2 0xfff0000000000000## 0# -- decD2 -inf sign
  133# -> decD2 0xfff0000000000000## 1# -- decD2 -inf hi
  134# -> decD2 0xfff0000000000000## 2# -- decD2 -inf lo
  135# -> decD2 0xfff0000000000000## 3# -- decD2 -inf exp
  136# -> decD2 0x7ff8000000000000## 0# -- decD2 NaN sign
  137# -> decD2 0x7ff8000000000000## 1# -- decD2 NaN hi
  138# -> decD2 0x7ff8000000000000## 2# -- decD2 NaN lo
  139# -> decD2 0x7ff8000000000000## 3# -- decD2 NaN exp
  140# -> decD2 0xfff8123456789abc## 0# -- decD2 -NaNpl sign
  141# -> decD2 0xfff8123456789abc## 1# -- decD2 -NaNpl hi
  142# -> decD2 0xfff8123456789abc## 2# -- decD2 -NaNpl lo
  143# -> decD2 0xfff8123456789abc## 3# -- decD2 -NaNpl exp
  -- decodeDouble_Int64#: (mantissa, exp) per input. All P6 exact.
  144# -> decD64 0x0000000000000000## 0# -- decD64 +0 mant
  145# -> decD64 0x0000000000000000## 1# -- decD64 +0 exp
  146# -> decD64 0x8000000000000000## 0# -- decD64 -0 mant
  147# -> decD64 0x8000000000000000## 1# -- decD64 -0 exp
  148# -> decD64 0x0000000000000001## 0# -- decD64 minsub mant
  149# -> decD64 0x0000000000000001## 1# -- decD64 minsub exp
  150# -> decD64 0x000fffffffffffff## 0# -- decD64 maxsub mant
  151# -> decD64 0x000fffffffffffff## 1# -- decD64 maxsub exp
  152# -> decD64 0x0010000000000000## 0# -- decD64 minnorm mant
  153# -> decD64 0x0010000000000000## 1# -- decD64 minnorm exp
  154# -> decD64 0x3ff0000000000000## 0# -- decD64 1.0 mant
  155# -> decD64 0x3ff0000000000000## 1# -- decD64 1.0 exp
  156# -> decD64 0xc004000000000000## 0# -- decD64 -2.5 mant
  157# -> decD64 0xc004000000000000## 1# -- decD64 -2.5 exp
  158# -> decD64 0x3fb999999999999a## 0# -- decD64 0.1 mant
  159# -> decD64 0x3fb999999999999a## 1# -- decD64 0.1 exp
  160# -> decD64 0x7fefffffffffffff## 0# -- decD64 maxdbl mant
  161# -> decD64 0x7fefffffffffffff## 1# -- decD64 maxdbl exp
  162# -> decD64 0x7ff0000000000000## 0# -- decD64 +inf mant
  163# -> decD64 0x7ff0000000000000## 1# -- decD64 +inf exp
  164# -> decD64 0xfff0000000000000## 0# -- decD64 -inf mant
  165# -> decD64 0xfff0000000000000## 1# -- decD64 -inf exp
  166# -> decD64 0x7ff8000000000000## 0# -- decD64 NaN mant
  167# -> decD64 0x7ff8000000000000## 1# -- decD64 NaN exp
  168# -> decD64 0xfff8123456789abc## 0# -- decD64 -NaNpl mant
  169# -> decD64 0xfff8123456789abc## 1# -- decD64 -NaNpl exp
  -- decodeFloat_Int#: (mantissa, exp) per input. All P6 exact.
  170# -> decF 0x00000000## 0# -- decF +0 mant
  171# -> decF 0x00000000## 1# -- decF +0 exp
  172# -> decF 0x80000000## 0# -- decF -0 mant
  173# -> decF 0x80000000## 1# -- decF -0 exp
  174# -> decF 0x00000001## 0# -- decF minsub mant
  175# -> decF 0x00000001## 1# -- decF minsub exp
  176# -> decF 0x007fffff## 0# -- decF maxsub mant
  177# -> decF 0x007fffff## 1# -- decF maxsub exp
  178# -> decF 0x00800000## 0# -- decF minnorm mant
  179# -> decF 0x00800000## 1# -- decF minnorm exp
  180# -> decF 0x3f800000## 0# -- decF 1.0 mant
  181# -> decF 0x3f800000## 1# -- decF 1.0 exp
  182# -> decF 0xc0200000## 0# -- decF -2.5 mant
  183# -> decF 0xc0200000## 1# -- decF -2.5 exp
  184# -> decF 0x3dcccccd## 0# -- decF 0.1f mant
  185# -> decF 0x3dcccccd## 1# -- decF 0.1f exp
  186# -> decF 0x7f7fffff## 0# -- decF maxflt mant
  187# -> decF 0x7f7fffff## 1# -- decF maxflt exp
  188# -> decF 0x7f800000## 0# -- decF +inf mant
  189# -> decF 0x7f800000## 1# -- decF +inf exp
  190# -> decF 0xff800000## 0# -- decF -inf mant
  191# -> decF 0xff800000## 1# -- decF -inf exp
  192# -> decF 0x7fc00000## 0# -- decF NaN mant
  193# -> decF 0x7fc00000## 1# -- decF NaN exp
  194# -> decF 0xffc12345## 0# -- decF -NaNpl mant
  195# -> decF 0xffc12345## 1# -- decF -NaNpl exp
  _ -> -1#
