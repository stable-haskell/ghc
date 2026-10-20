{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC source for the direct one-formal plusInt8# literal
-- lane. Its signed edge pool makes both native differential and planned-JAR
-- output check modulo-256 wrapping followed by Int8 sign extension.
-- Capture, native oracle and JAR execution remain UNRUN until admission.
module Main where

import GHC.Exts (Int8#, plusInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawPlusInt8Lit #-}
rawPlusInt8Lit :: Int8# -> Int8#
rawPlusInt8Lit x = plusInt8# x 1#Int8

plus :: Int8 -> Int8
plus (I8# x) = I8# (rawPlusInt8Lit x)

inputs :: [Int8]
inputs =
  [ 0, 1, -1, 7, -9, minBound, maxBound, minBound + 1, maxBound - 1
  , -127, -64, 63, 126, 127
  ]

main :: IO ()
main = mapM_ (print . plus) inputs
