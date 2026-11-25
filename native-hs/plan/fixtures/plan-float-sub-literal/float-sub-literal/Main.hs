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

-- Appended overflow/subnormal-RESULT workers. Each is a closed NOINLINE unary
-- Float# worker whose direct minusFloat# operands are exactly its formal and
-- one literal: 0xff7fffff is -maxFinite, 0x00800000 is minNormal. The decimal
-- spellings below denote exactly those bit patterns (cf. plan-float-add-literal
-- maxFinite precedent); GHC folds the prefix minus on a literal. Results are
-- exact: x-(-maxFinite) overflows to infinity, minNormal-adjacent differences
-- are single-ulp subnormals. No NaNs in the new rows.
{-# NOINLINE rawSubByNegMaxFinite #-}
rawSubByNegMaxFinite :: Float# -> Float#
rawSubByNegMaxFinite x# = minusFloat# x# -3.4028234663852886e38#

{-# NOINLINE rawNegMaxFiniteSub #-}
rawNegMaxFiniteSub :: Float# -> Float#
rawNegMaxFiniteSub x# = minusFloat# -3.4028234663852886e38# x#

{-# NOINLINE rawSubByMinNormal #-}
rawSubByMinNormal :: Float# -> Float#
rawSubByMinNormal x# = minusFloat# x# 1.1754943508222875e-38#

{-# NOINLINE rawMinNormalSub #-}
rawMinNormalSub :: Float# -> Float#
rawMinNormalSub x# = minusFloat# 1.1754943508222875e-38# x#

{-# NOINLINE observeByNegMaxFinite #-}
observeByNegMaxFinite :: Word -> String
observeByNegMaxFinite (W# bits#) = case rawSubByNegMaxFinite
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeNegMaxFiniteSub #-}
observeNegMaxFiniteSub :: Word -> String
observeNegMaxFiniteSub (W# bits#) = case rawNegMaxFiniteSub
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeByMinNormal #-}
observeByMinNormal :: Word -> String
observeByMinNormal (W# bits#) = case rawSubByMinNormal
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

{-# NOINLINE observeMinNormalSub #-}
observeMinNormalSub :: Word -> String
observeMinNormalSub (W# bits#) = case rawMinNormalSub
    (castWord32ToFloat# (wordToWord32# bits#)) of
  result# -> if isTrue# (neFloat# result# result#)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result#)))

byNegMaxFiniteInputs :: [Word]
byNegMaxFiniteInputs =
  [ 0x7f7fffff
  ]

negMaxFiniteSubInputs :: [Word]
negMaxFiniteSubInputs =
  [ 0x7f7fffff
  ]

byMinNormalInputs :: [Word]
byMinNormalInputs =
  [ 0x00800001, 0x007fffff
  ]

minNormalSubInputs :: [Word]
minNormalSubInputs =
  [ 0x00800001, 0x007fffff
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeByTwo) byTwoInputs
  mapM_ (putStrLn . observeTwoSub) twoSubInputs
  mapM_ (putStrLn . observeByNegMaxFinite) byNegMaxFiniteInputs
  mapM_ (putStrLn . observeNegMaxFiniteSub) negMaxFiniteSubInputs
  mapM_ (putStrLn . observeByMinNormal) byMinNormalInputs
  mapM_ (putStrLn . observeMinNormalSub) minNormalSubInputs
