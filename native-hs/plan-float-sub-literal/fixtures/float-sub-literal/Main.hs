-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal29 FloatSubLiteral native-first source. The two closed workers retain
-- minusFloat# order: x-2.0 and 2.0-x. NaNs are class-only.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSubByTwo #-}
rawSubByTwo :: Float# -> Float#
rawSubByTwo x# = minusFloat# x# 2.0#

{-# NOINLINE rawTwoSub #-}
rawTwoSub :: Float# -> Float#
rawTwoSub x# = minusFloat# 2.0# x#

{-# NOINLINE observeByTwo #-}
observeByTwo :: Word -> String
observeByTwo (W# bits#) = case rawSubByTwo
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeTwoSub #-}
observeTwoSub :: Word -> String
observeTwoSub (W# bits#) = case rawTwoSub
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

byTwoInputs :: [Word]
byTwoInputs =
  [ 0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007fffff
  , 0x00800000, 0x3f800000, 0x7f7fffff, 0xff7fffff
  , 0x7f800000, 0xff800000, 0x7fc12345, 0x7f800001
  , 0x4c000001, 0x4c000002
  ]

twoSubInputs :: [Word]
twoSubInputs =
  [ 0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007fffff
  , 0x00800000, 0x3f800000, 0xbf800000, 0x40000000
  , 0x7f7fffff, 0xff7fffff, 0x7f800000, 0xff800000
  , 0x7fc12345, 0x7f800001
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeByTwo) byTwoInputs
  mapM_ (putStrLn . observeTwoSub) twoSubInputs
