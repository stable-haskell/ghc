-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct two-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSub #-}
rawSub :: Float# -> Float# -> Float#
rawSub x y = minusFloat# x y

{-# NOINLINE observe #-}
observe :: (Word, Word) -> String
observe (W# left, W# right) = case rawSub
    (castWord32ToFloat# (wordToWord32# left))
    (castWord32ToFloat# (wordToWord32# right)) of
  result -> if isTrue# (neFloat# result result)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [(0x0,0x0)
  ,(0x0,0x80000000)
  ,(0x80000000,0x0)
  ,(0x80000000,0x80000000)
  ,(0x3f800000,0x40000000)
  ,(0x40000000,0x3f800000)
  ,(0xbf800000,0x40000000)
  ,(0x40000000,0xbf800000)
  ,(0x3f800000,0x3f800000)
  ,(0xbf800000,0xbf800000)
  ,(0x1,0x0)
  ,(0x807fffff,0x80800000)
  ,(0x800000,0x7fffff)
  ,(0x7fffff,0x800000)
  ,(0x800000,0x1)
  ,(0x80800000,0x80000001)
  ,(0x4b800000,0xbf800000)
  ,(0x4b800001,0x3f800000)
  ,(0xcb800000,0x3f800000)
  ,(0x7f7fffff,0xff7fffff)
  ,(0xff7fffff,0x7f7fffff)
  ,(0x7f800000,0x7f800000)
  ,(0x7f800000,0xff800000)
  ,(0xff800000,0x7f800000)
  ,(0x3f800000,0x7f800000)
  ,(0x7fc12345,0x3f800000)
  ,(0x3f800000,0xffc12345)
  ,(0x7f800001,0x3f800000)
  ,(0x3f800000,0xff800001)
  ,(0x7fc12345,0x7f800001)
  ,(0xffc12345,0xff800001)
  ,(0x1,0x80000001)]

