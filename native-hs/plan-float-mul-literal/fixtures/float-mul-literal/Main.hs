-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal29 FloatMulLiteral first compiled acceptance source. The two NOINLINE
-- workers use exact Float# literal bits: 1.5 and maxFinite. Native GHC runs
-- first; NaNs are compared by class only, without a payload claim.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawMulHalf #-}
rawMulHalf :: Float# -> Float#
rawMulHalf x# = timesFloat# x# 1.5#

{-# NOINLINE rawMulMax #-}
rawMulMax :: Float# -> Float#
rawMulMax x# = timesFloat# 3.4028234663852886e38# x#

{-# NOINLINE observeHalf #-}
observeHalf :: Word -> String
observeHalf (W# bits#) = case rawMulHalf
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeMax #-}
observeMax :: Word -> String
observeMax (W# bits#) = case rawMulMax
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

halfInputs :: [Word]
halfInputs =
  [ 0x00000000 -- positive zero
  , 0x80000000 -- negative zero
  , 0x00000001 -- minimum subnormal: halfway to two subnormal units
  , 0x00000003 -- odd subnormal significand
  , 0x007fffff -- maximum subnormal
  , 0x00800000 -- minimum normal
  , 0x3f800001 -- product lies on a binary32 rounding tie
  , 0x3f800003 -- tie with opposite retained parity
  , 0x4b800000 -- large exact power of two
  , 0x7f7fffff -- finite overflow
  , 0xff7fffff -- negative finite overflow
  , 0x7f800000 -- positive infinity
  , 0xff800000 -- negative infinity
  , 0x7fc12345 -- quiet NaN, class only
  , 0x7f800001 -- signaling NaN input, class only
  ]

maxInputs :: [Word]
maxInputs =
  [ 0x00000000 -- positive zero
  , 0x80000000 -- negative zero
  , 0x00000001 -- minimum subnormal
  , 0x3f800000 -- literal itself
  , 0xbf800000 -- negative one
  , 0x7f7fffff -- positive overflow
  , 0xff7fffff -- negative overflow
  , 0x7f800000 -- positive infinity
  , 0xff800000 -- negative infinity
  , 0x7fc12345 -- quiet NaN, class only
  , 0x7f800001 -- signaling NaN input, class only
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeHalf) halfInputs
  mapM_ (putStrLn . observeMax) maxInputs
