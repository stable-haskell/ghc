-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Goal29 DoubleAddLiteral native-first acceptance fixture. The second worker
-- places the Double# literal on the left to exercise source operand order.
-- NaNs are observed by class only; payload and sign are not compared.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawAddOne #-}
rawAddOne :: Double# -> Double#
rawAddOne x# = x# +## 1.0##

{-# NOINLINE rawAddMax #-}
rawAddMax :: Double# -> Double#
rawAddMax x# = 1.7976931348623157e308## +## x#

{-# NOINLINE observeOne #-}
observeOne :: Word -> String
observeOne (W# bits#) = case rawAddOne
    (castWord64ToDouble# (wordToWord64# bits#)) of
  result# -> if isTrue# (result# /=## result#)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result#)))

{-# NOINLINE observeMax #-}
observeMax :: Word -> String
observeMax (W# bits#) = case rawAddMax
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
  , 0x3ca0000000000000 -- half ULP above 1.0, ties to even
  , 0x3ca0000000000001 -- just above the tie
  , 0x4340000000000000 -- 2^53 + 1, even tie
  , 0x4340000000000001 -- 2^53 + 3, odd tie rounds up
  , 0xbff0000000000000 -- exact cancellation
  , 0x7fefffffffffffff -- maximum finite plus one
  , 0x7ff0000000000000 -- positive infinity
  , 0xfff0000000000000 -- negative infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

maxInputs :: [Word]
maxInputs =
  [ 0x0000000000000000 -- maximum finite literal
  , 0x8000000000000000 -- negative zero
  , 0x0000000000000001 -- minimum subnormal
  , 0x7fefffffffffffff -- finite overflow to positive infinity
  , 0xffefffffffffffff -- negative maximum plus positive maximum
  , 0x7ff0000000000000 -- positive infinity
  , 0xfff0000000000000 -- negative infinity
  , 0x7ff8123456789abc -- quiet NaN, class only
  , 0x7ff0000000000001 -- signaling NaN, class only
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . observeOne) oneInputs
  mapM_ (putStrLn . observeMax) maxInputs
