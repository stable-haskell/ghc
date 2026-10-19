-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import GHC.Exts
  ( Word (W#), Word#, wordToWord32#, word32ToWord#
  , castWord32ToFloat#, castFloatToWord32#, packFloatX4#, unpackFloatX4#
  )
-- Pinned GHC.Exts deliberately hides the vector FMA names.
import GHC.Prim (fmaddFloatX4#)
import System.Environment (getArgs)

-- Twelve runtime bit patterns supply all lanes of the three original packs.
-- NOINLINE expresses intent; actual captured operations still require proof.
{-# NOINLINE rawFma #-}
rawFma :: Word# -> Word# -> Word# -> Word#
       -> Word# -> Word# -> Word# -> Word#
       -> Word# -> Word# -> Word# -> Word# -> [Word]
rawFma x0 x1 x2 x3 y0 y1 y2 y3 z0 z1 z2 z3 =
  case unpackFloatX4# (fmaddFloatX4#
    (packFloatX4#
      (# castWord32ToFloat# (wordToWord32# x0), castWord32ToFloat# (wordToWord32# x1)
       , castWord32ToFloat# (wordToWord32# x2), castWord32ToFloat# (wordToWord32# x3) #))
    (packFloatX4#
      (# castWord32ToFloat# (wordToWord32# y0), castWord32ToFloat# (wordToWord32# y1)
       , castWord32ToFloat# (wordToWord32# y2), castWord32ToFloat# (wordToWord32# y3) #))
    (packFloatX4#
      (# castWord32ToFloat# (wordToWord32# z0), castWord32ToFloat# (wordToWord32# z1)
       , castWord32ToFloat# (wordToWord32# z2), castWord32ToFloat# (wordToWord32# z3) #))) of
    (# a, b, c, d #) ->
      [ W# (word32ToWord# (castFloatToWord32# a)), W# (word32ToWord# (castFloatToWord32# b))
      , W# (word32ToWord# (castFloatToWord32# c)), W# (word32ToWord# (castFloatToWord32# d))
      ]

main :: IO ()
main = do
  args <- getArgs
  case map read args of
    [W# x0, W# x1, W# x2, W# x3, W# y0, W# y1, W# y2, W# y3, W# z0, W# z1, W# z2, W# z3] ->
      mapM_ print (rawFma x0 x1 x2 x3 y0 y1 y2 y3 z0 z1 z2 z3)
    _ -> error "expected twelve unsigned Float32 bit patterns"
