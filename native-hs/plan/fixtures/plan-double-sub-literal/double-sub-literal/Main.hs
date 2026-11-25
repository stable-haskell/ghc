-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Direct unary Double# subtraction-literal producer shapes. The second
-- worker keeps the literal on the left so source operand order is observable.
-- NaN payload/sign are deliberately compared by class only.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSubByOneAndHalf #-}
rawSubByOneAndHalf :: Double# -> Double#
rawSubByOneAndHalf x# = x# -## 1.5##

{-# NOINLINE rawOneAndHalfSubX #-}
rawOneAndHalfSubX :: Double# -> Double#
rawOneAndHalfSubX x# = 1.5## -## x#

{-# NOINLINE rawSubNegMaxFinite #-}
rawSubNegMaxFinite :: Double# -> Double#
rawSubNegMaxFinite x# = x# -## (-1.7976931348623157e308##)

{-# NOINLINE rawNegMaxFiniteSubX #-}
rawNegMaxFiniteSubX :: Double# -> Double#
rawNegMaxFiniteSubX x# = (-1.7976931348623157e308##) -## x#

{-# NOINLINE rawSubMinNormal #-}
rawSubMinNormal :: Double# -> Double#
rawSubMinNormal x# = x# -## 2.2250738585072014e-308##

{-# NOINLINE rawMinNormalSubX #-}
rawMinNormalSubX :: Double# -> Double#
rawMinNormalSubX x# = 2.2250738585072014e-308## -## x#

{-# NOINLINE observeRight #-}
observeRight :: Word -> String
observeRight (W# bits#) = case rawSubByOneAndHalf
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeLeft #-}
observeLeft :: Word -> String
observeLeft (W# bits#) = case rawOneAndHalfSubX
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeSubNegMaxFinite #-}
observeSubNegMaxFinite :: Word -> String
observeSubNegMaxFinite (W# bits#) = case rawSubNegMaxFinite
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeNegMaxFiniteSubX #-}
observeNegMaxFiniteSubX :: Word -> String
observeNegMaxFiniteSubX (W# bits#) = case rawNegMaxFiniteSubX
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeSubMinNormal #-}
observeSubMinNormal :: Word -> String
observeSubMinNormal (W# bits#) = case rawSubMinNormal
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeMinNormalSubX #-}
observeMinNormalSubX :: Word -> String
observeMinNormalSubX (W# bits#) = case rawMinNormalSubX
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

rightInputs, leftInputs :: [Word]
rightInputs =
  [ 0x0000000000000000 -- +0 - 1.5
  , 0x8000000000000000 -- -0 - 1.5
  , 0x0000000000000001 -- minimum subnormal - 1.5
  , 0x000fffffffffffff -- maximum subnormal
  , 0x0010000000000000 -- minimum normal
  , 0x3ff0000000000000 -- 1 - 1.5
  , 0x4008000000000000 -- exact 3 - 1.5
  , 0x7fefffffffffffff -- maximum finite minus 1.5 stays finite
  , 0xffefffffffffffff -- negative maximum finite minus 1.5
  , 0x7ff0000000000000 -- +infinity
  , 0xfff0000000000000 -- -infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  , 0x433fffffffffffff -- (2^53 - 1) - 1.5 lands exactly halfway, nearest-even
  , 0x4340000000000000 -- 2^53 - 1.5 lands exactly halfway, nearest-even
  ]

leftInputs =
  [ 0x0000000000000000 -- 1.5 - +0
  , 0x8000000000000000 -- 1.5 - -0
  , 0x0000000000000001 -- finite minus minimum subnormal
  , 0x8000000000000001 -- finite minus negative minimum subnormal
  , 0x000fffffffffffff -- subnormal subtrahend
  , 0x0010000000000000 -- minimum normal subtrahend
  , 0x3ff8000000000000 -- exact 1.5 - 1.5
  , 0xbff8000000000000 -- exact 1.5 - (-1.5)
  , 0x7fefffffffffffff -- large finite subtrahend
  , 0xffefffffffffffff -- negative large finite subtrahend
  , 0x7ff0000000000000 -- 1.5 - +infinity -> -infinity
  , 0xfff0000000000000 -- 1.5 - -infinity -> +infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

negMaxMinuendInputs, negMaxSubtrahendInputs :: [Word]
negMaxMinuendInputs =
  [ 0x7fefffffffffffff -- maximum finite minus (-maximum finite) overflows to +inf
  ]

negMaxSubtrahendInputs =
  [ 0x7fefffffffffffff -- (-maximum finite) minus maximum finite overflows to -inf
  ]

minNormalMinuendInputs, minNormalSubtrahendInputs :: [Word]
minNormalMinuendInputs =
  [ 0x0010000000000001 -- one ULP above minimum normal minus minimum normal is +minimum subnormal
  , 0x000fffffffffffff -- maximum subnormal minus minimum normal is -minimum subnormal
  ]

minNormalSubtrahendInputs =
  [ 0x0010000000000001 -- minimum normal minus one ULP above is -minimum subnormal
  , 0x000fffffffffffff -- minimum normal minus maximum subnormal is +minimum subnormal
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeRight) rightInputs
  mapM_ (putStrLn . observeLeft) leftInputs
  mapM_ (putStrLn . observeSubNegMaxFinite) negMaxMinuendInputs
  mapM_ (putStrLn . observeNegMaxFiniteSubX) negMaxSubtrahendInputs
  mapM_ (putStrLn . observeSubMinNormal) minNormalMinuendInputs
  mapM_ (putStrLn . observeMinNormalSubX) minNormalSubtrahendInputs
