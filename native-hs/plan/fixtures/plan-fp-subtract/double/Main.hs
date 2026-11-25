-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct two-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSub #-}
rawSub :: Double# -> Double# -> Double#
rawSub x y = x -## y

{-# NOINLINE observe #-}
observe :: (Word, Word) -> String
observe (W# left, W# right) = case rawSub
    (castWord64ToDouble# (wordToWord64# left))
    (castWord64ToDouble# (wordToWord64# right)) of
  result -> if isTrue# (result /=## result)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [(0x0,0x0)
  ,(0x0,0x8000000000000000)
  ,(0x8000000000000000,0x0)
  ,(0x8000000000000000,0x8000000000000000)
  ,(0x3ff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0xbff0000000000000)
  ,(0x3ff0000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0xbff0000000000000)
  ,(0x1,0x0)
  ,(0x800fffffffffffff,0x8010000000000000)
  ,(0x0010000000000000,0x000fffffffffffff)
  ,(0x000fffffffffffff,0x0010000000000000)
  ,(0x0010000000000000,0x1)
  ,(0x8010000000000000,0x8000000000000001)
  ,(0x4340000000000000,0xbff0000000000000)
  ,(0x4340000000000001,0x3ff0000000000000)
  ,(0xc340000000000000,0x3ff0000000000000)
  ,(0x7fefffffffffffff,0xffefffffffffffff)
  ,(0xffefffffffffffff,0x7fefffffffffffff)
  ,(0x7ff0000000000000,0x7ff0000000000000)
  ,(0x7ff0000000000000,0xfff0000000000000)
  ,(0xfff0000000000000,0x7ff0000000000000)
  ,(0x3ff0000000000000,0x7ff0000000000000)
  ,(0x7ff8123456789abc,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff8123456789abc)
  ,(0x7ff0000000000001,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff0000000000001)
  ,(0x7ff8123456789abc,0x7ff0000000000001)
  ,(0xfff8123456789abc,0xfff0000000000001)
  ,(0x1,0x8000000000000001)]

