-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts
  ( Word (W#), wordToWord32#, word32ToWord#
  , castWord32ToFloat#, castFloatToWord32#, fmaddFloat#
  )
import System.Environment (getArgs)

-- Native scalar FMA, compiled with explicit -mfma. No vector operation or
-- native-vector backend is needed. Observe each result's raw binary32 bits.
{-# NOINLINE scalar #-}
scalar :: Word -> Word -> Word -> Word
scalar (W# x) (W# y) (W# z) =
  case fmaddFloat# (castWord32ToFloat# (wordToWord32# x))
                  (castWord32ToFloat# (wordToWord32# y))
                  (castWord32ToFloat# (wordToWord32# z)) of
    result -> W# (word32ToWord# (castFloatToWord32# result))

main :: IO ()
main = do
  args <- getArgs
  case map read args of
    [x0, x1, x2, x3, y0, y1, y2, y3, z0, z1, z2, z3] ->
      mapM_ print [scalar x0 y0 z0, scalar x1 y1 z1, scalar x2 y2 z2, scalar x3 y3 z3]
    _ -> error "expected twelve unsigned Float32 bit patterns"
