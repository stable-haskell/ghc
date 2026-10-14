-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module NativeMathEntry (entry) where

import GHC.Exts

-- Indexes 0..351 cover 32 unary primops over the same 11 raw-bit inputs;
-- 352..365 cover seven edge pairs for each power primop. The runtime input
-- chooses both operation and edge. NOINLINE raw-bit constructors keep the
-- power operands runtime-valued; captured JSTG still needs review at O0/O1.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n <# 352# of
  1# ->
    let op = quotInt# n 11#
        edge = remInt# n 11#
    in case op <# 16# of
      1# -> word2Int# (word64ToWord# (castDoubleToWord64# (doubleOp op (doubleEdge edge))))
      _ -> word2Int# (word32ToWord# (castFloatToWord32# (floatOp (op -# 16#) (floatEdge edge))))
  _ -> case n <# 359# of
    1# -> word2Int# (word64ToWord# (castDoubleToWord64# (doublePower (n -# 352#))))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# (floatPower (n -# 359#))))

-- +0, -0, minimum positive/negative subnormal, an interior value, both
-- unit-domain boundaries, an outside-domain value, both infinities and qNaN.
doubleEdge :: Int# -> Double#
doubleEdge edge = case edge of
  0# -> castWord64ToDouble# (wordToWord64# 0x0000000000000000##)
  1# -> castWord64ToDouble# (wordToWord64# 0x8000000000000000##)
  2# -> castWord64ToDouble# (wordToWord64# 0x0000000000000001##)
  3# -> castWord64ToDouble# (wordToWord64# 0x8000000000000001##)
  4# -> castWord64ToDouble# (wordToWord64# 0x3fe0000000000000##)
  5# -> castWord64ToDouble# (wordToWord64# 0x3ff0000000000000##)
  6# -> castWord64ToDouble# (wordToWord64# 0xbff0000000000000##)
  7# -> castWord64ToDouble# (wordToWord64# 0x4000000000000000##)
  8# -> castWord64ToDouble# (wordToWord64# 0x7ff0000000000000##)
  9# -> castWord64ToDouble# (wordToWord64# 0xfff0000000000000##)
  _# -> castWord64ToDouble# (wordToWord64# 0x7ff8123456789abc##)

doubleBits :: Word# -> Double#
{-# NOINLINE doubleBits #-}
doubleBits bits = castWord64ToDouble# (wordToWord64# bits)

floatEdge :: Int# -> Float#
floatEdge edge = case edge of
  0# -> castWord32ToFloat# (wordToWord32# 0x00000000##)
  1# -> castWord32ToFloat# (wordToWord32# 0x80000000##)
  2# -> castWord32ToFloat# (wordToWord32# 0x00000001##)
  3# -> castWord32ToFloat# (wordToWord32# 0x80000001##)
  4# -> castWord32ToFloat# (wordToWord32# 0x3f000000##)
  5# -> castWord32ToFloat# (wordToWord32# 0x3f800000##)
  6# -> castWord32ToFloat# (wordToWord32# 0xbf800000##)
  7# -> castWord32ToFloat# (wordToWord32# 0x40000000##)
  8# -> castWord32ToFloat# (wordToWord32# 0x7f800000##)
  9# -> castWord32ToFloat# (wordToWord32# 0xff800000##)
  _# -> castWord32ToFloat# (wordToWord32# 0x7fc12345##)

floatBits :: Word# -> Float#
{-# NOINLINE floatBits #-}
floatBits bits = castWord32ToFloat# (wordToWord32# bits)

doubleOp :: Int# -> Double# -> Double#
doubleOp op x = case op of
  0# -> expDouble# x
  1# -> expm1Double# x
  2# -> logDouble# x
  3# -> log1pDouble# x
  4# -> sinDouble# x
  5# -> cosDouble# x
  6# -> tanDouble# x
  7# -> asinDouble# x
  8# -> acosDouble# x
  9# -> atanDouble# x
  10# -> sinhDouble# x
  11# -> coshDouble# x
  12# -> tanhDouble# x
  13# -> asinhDouble# x
  14# -> acoshDouble# x
  _# -> atanhDouble# x

floatOp :: Int# -> Float# -> Float#
floatOp op x = case op of
  0# -> expFloat# x
  1# -> expm1Float# x
  2# -> logFloat# x
  3# -> log1pFloat# x
  4# -> sinFloat# x
  5# -> cosFloat# x
  6# -> tanFloat# x
  7# -> asinFloat# x
  8# -> acosFloat# x
  9# -> atanFloat# x
  10# -> sinhFloat# x
  11# -> coshFloat# x
  12# -> tanhFloat# x
  13# -> asinhFloat# x
  14# -> acoshFloat# x
  _# -> atanhFloat# x

doublePower :: Int# -> Double#
doublePower edge = case edge of
  0# -> doubleBits 0x0000000000000000## **## doubleBits 0x0000000000000000##
  1# -> doubleBits 0x8000000000000000## **## doubleBits 0xc008000000000000##
  2# -> doubleBits 0xbff0000000000000## **## doubleBits 0x3ff0000000000000##
  3# -> doubleBits 0x4000000000000000## **## doubleBits 0x4008000000000000##
  4# -> doubleBits 0xc000000000000000## **## doubleBits 0x3fe0000000000000##
  5# -> doubleBits 0x7ff0000000000000## **## doubleBits 0x0000000000000000##
  _# -> doubleBits 0x7ff8123456789abc## **## doubleBits 0x3ff0000000000000##

floatPower :: Int# -> Float#
floatPower edge = case edge of
  0# -> powerFloat# (floatBits 0x00000000##) (floatBits 0x00000000##)
  1# -> powerFloat# (floatBits 0x80000000##) (floatBits 0xc0400000##)
  2# -> powerFloat# (floatBits 0xbf800000##) (floatBits 0x3f800000##)
  3# -> powerFloat# (floatBits 0x40000000##) (floatBits 0x40400000##)
  4# -> powerFloat# (floatBits 0xc0000000##) (floatBits 0x3f000000##)
  5# -> powerFloat# (floatBits 0x7f800000##) (floatBits 0x00000000##)
  _# -> powerFloat# (floatBits 0x7fc12345##) (floatBits 0x3f800000##)
