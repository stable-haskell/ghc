-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal29 FloatAddLiteral first compiled acceptance source. The two NOINLINE
-- workers differ only in their exact Float# literal: 1.0 and maxFinite.
-- Native GHC runs first; JAR rows are compared byte-for-byte for finite and
-- infinite results, while NaNs are compared by class only.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawAddOne #-}
rawAddOne :: Float# -> Float#
rawAddOne x# = plusFloat# x# 1.0#

{-# NOINLINE rawAddMax #-}
rawAddMax :: Float# -> Float#
rawAddMax x# = plusFloat# 3.4028234663852886e38# x#

{-# NOINLINE observeOne #-}
observeOne :: Word -> String
observeOne (W# bits#) = case rawAddOne
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeMax #-}
observeMax :: Word -> String
observeMax (W# bits#) = case rawAddMax
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

oneInputs :: [Word]
oneInputs =
  [ 0x00000000 -- plus zero
  , 0x80000000 -- minus zero
  , 0x00000001 -- minimum subnormal
  , 0x007fffff -- maximum subnormal
  , 0x00800000 -- minimum normal
  , 0x33800000 -- 2^-24: halfway above 1.0, ties to even
  , 0x33800001 -- just above that halfway point
  , 0x4b800000 -- 2^24: adding one is a halfway case
  , 0x4b800001 -- adjacent odd significand halfway case
  , 0xbf800000 -- exact cancellation to zero
  , 0x7f7fffff -- finite boundary plus one
  , 0x7f800000 -- positive infinity
  , 0xff800000 -- negative infinity
  , 0x7fc12345 -- quiet NaN, class only
  , 0x7f800001 -- signaling NaN input, class only
  ]

maxInputs :: [Word]
maxInputs =
  [ 0x00000000 -- maximum finite literal result
  , 0x80000000 -- signed-zero input
  , 0x00000001 -- subnormal input
  , 0x7f7fffff -- finite overflow to positive infinity
  , 0xff7fffff -- negative finite plus positive maximum finite
  , 0x7f800000 -- positive infinity
  , 0xff800000 -- negative infinity
  , 0x7fc12345 -- quiet NaN, class only
  , 0x7f800001 -- signaling NaN input, class only
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeOne) oneInputs
  mapM_ (putStrLn . observeMax) maxInputs
