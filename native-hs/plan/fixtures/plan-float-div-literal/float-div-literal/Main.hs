-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal29 FloatDivLiteral native-first source. The two closed workers retain
-- divideFloat# order: x/2.0 and 2.0/x. NaNs are class-only.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawDivByTwo #-}
rawDivByTwo :: Float# -> Float#
rawDivByTwo x# = divideFloat# x# 2.0#

{-# NOINLINE rawTwoDiv #-}
rawTwoDiv :: Float# -> Float#
rawTwoDiv x# = divideFloat# 2.0# x#

{-# NOINLINE observeByTwo #-}
observeByTwo :: Word -> String
observeByTwo (W# bits#) = case rawDivByTwo
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeTwoDiv #-}
observeTwoDiv :: Word -> String
observeTwoDiv (W# bits#) = case rawTwoDiv
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

byTwoInputs :: [Word]
byTwoInputs =
  [ 0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007fffff
  , 0x00800000, 0x3f800000, 0x7f7fffff, 0xff7fffff
  , 0x7f800000, 0xff800000, 0x7fc12345, 0x7f800001
  ]

twoDivInputs :: [Word]
twoDivInputs =
  [ 0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007fffff
  , 0x00800000, 0x3f800000, 0xbf800000, 0x40000000
  , 0x7f7fffff, 0xff7fffff, 0x7f800000, 0xff800000
  , 0x7fc12345, 0x7f800001
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeByTwo) byTwoInputs
  mapM_ (putStrLn . observeTwoDiv) twoDivInputs
