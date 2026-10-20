-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Goal29 DoubleMulLiteral native-first acceptance fixture. The second worker
-- places the Double# literal on the left to exercise source operand order.
-- NaNs are observed by class only; payload and sign are not compared.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawMulOneAndHalf #-}
rawMulOneAndHalf :: Double# -> Double#
rawMulOneAndHalf x# = x# *## 1.5##

{-# NOINLINE rawMulMax #-}
rawMulMax :: Double# -> Double#
rawMulMax x# = 1.7976931348623157e308## *## x#

{-# NOINLINE observeOne #-}
observeOne :: Word -> String
observeOne (W# bits#) = case rawMulOneAndHalf
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeMax #-}
observeMax :: Word -> String
observeMax (W# bits#) = case rawMulMax
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

oneInputs :: [Word]
oneInputs =
  [ 0x0000000000000000 -- plus zero
  , 0x8000000000000000 -- minus zero
  , 0x0000000000000001 -- minimum subnormal
  , 0x000fffffffffffff -- maximum subnormal
  , 0x0010000000000000 -- minimum normal
  , 0x3ca0000000000000 -- small normal input
  , 0x3ca0000000000001 -- adjacent small normal input
  , 0x4340000000000000 -- 2^53
  , 0x4340000000000001 -- adjacent 2^53 input
  , 0x3ff0000000000000 -- product 1.5
  , 0x3ff0000000000001 -- product halfway between adjacent results
  , 0x3ff0000000000003 -- a second normal halfway case
  , 0xbff0000000000000 -- negative one
  , 0x7fefffffffffffff -- maximum finite input
  , 0x7ff0000000000000 -- positive infinity
  , 0xfff0000000000000 -- negative infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

maxInputs :: [Word]
maxInputs =
  [ 0x0000000000000000 -- maximum finite literal times positive zero
  , 0x8000000000000000 -- negative zero
  , 0x0000000000000001 -- minimum subnormal
  , 0x7fefffffffffffff -- finite overflow to positive infinity
  , 0xffefffffffffffff -- finite overflow to negative infinity
  , 0x7ff0000000000000 -- positive infinity
  , 0xfff0000000000000 -- negative infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeOne) oneInputs
  mapM_ (putStrLn . observeMax) maxInputs
