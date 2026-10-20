-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Direct unary Double# division-by-literal producer shapes. The second
-- worker keeps the literal on the left so source operand order is observable.
-- NaN payload/sign are deliberately compared by class only.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawDivByOneAndHalf #-}
rawDivByOneAndHalf :: Double# -> Double#
rawDivByOneAndHalf x# = x# /## 1.5##

{-# NOINLINE rawOneAndHalfByX #-}
rawOneAndHalfByX :: Double# -> Double#
rawOneAndHalfByX x# = 1.5## /## x#

{-# NOINLINE observeRight #-}
observeRight :: Word -> String
observeRight (W# bits#) = case rawDivByOneAndHalf
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeLeft #-}
observeLeft :: Word -> String
observeLeft (W# bits#) = case rawOneAndHalfByX
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

rightInputs, leftInputs :: [Word]
rightInputs =
  [ 0x0000000000000000 -- +0 / 1.5
  , 0x8000000000000000 -- -0 / 1.5
  , 0x0000000000000001 -- minimum subnormal / 1.5
  , 0x000fffffffffffff -- maximum subnormal
  , 0x0010000000000000 -- minimum normal
  , 0x3ff0000000000000 -- 1 / 1.5
  , 0x4008000000000000 -- exact 3 / 1.5
  , 0x7fefffffffffffff -- maximum finite numerator remains finite
  , 0xffefffffffffffff -- negative maximum finite numerator
  , 0x7ff0000000000000 -- +infinity
  , 0xfff0000000000000 -- -infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

leftInputs =
  [ 0x0000000000000000 -- 1.5 / +0
  , 0x8000000000000000 -- 1.5 / -0
  , 0x0000000000000001 -- finite overflow to +infinity
  , 0x8000000000000001 -- signed overflow to -infinity
  , 0x000fffffffffffff -- subnormal denominator
  , 0x0010000000000000 -- minimum normal denominator
  , 0x3ff8000000000000 -- exact 1.5 / 1.5
  , 0xbff8000000000000 -- exact negative result
  , 0x7fefffffffffffff -- large finite denominator
  , 0xffefffffffffffff -- negative large finite denominator
  , 0x7ff0000000000000 -- 1.5 / +infinity -> +0
  , 0xfff0000000000000 -- 1.5 / -infinity -> -0
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeRight) rightInputs
  mapM_ (putStrLn . observeLeft) leftInputs
