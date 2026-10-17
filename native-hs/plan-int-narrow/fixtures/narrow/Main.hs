{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original jvm64 capture/native fixture, no expected-output capture or golden.
-- The exact surviving narrow8Int#/narrow16Int#/narrow32Int# bodies and actual
-- producer identities are acceptance conditions; never rewrite the source or
-- captured JSTG to fit.
module Main where

import GHC.Exts (Int (I#), Int#, narrow16Int#, narrow32Int#, narrow8Int#)

{-# NOINLINE rawNarrow8Int #-}
rawNarrow8Int :: Int# -> Int#
rawNarrow8Int x = narrow8Int# x

{-# NOINLINE rawNarrow16Int #-}
rawNarrow16Int :: Int# -> Int#
rawNarrow16Int x = narrow16Int# x

{-# NOINLINE rawNarrow32Int #-}
rawNarrow32Int :: Int# -> Int#
rawNarrow32Int x = narrow32Int# x

boxed8, boxed16, boxed32 :: Int -> Int
boxed8 (I# x) = I# (rawNarrow8Int x)
boxed16 (I# x) = I# (rawNarrow16Int x)
boxed32 (I# x) = I# (rawNarrow32Int x)

-- Twelve actual Int observations per width: signs, exact width edges,
-- just-over-width values and asymmetric patterns. Native GHC independently
-- supplies future output.
inputs :: [Int]
inputs = [0, 1, -1, 127, 128, 255, 256, -129, 32767, 32768,
  2147483647, -2147483648]

main :: IO ()
main = do
  mapM_ (print . boxed8) inputs
  mapM_ (print . boxed16) inputs
  mapM_ (print . boxed32) inputs
