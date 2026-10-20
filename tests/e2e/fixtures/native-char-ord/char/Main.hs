{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source capture/native differential fixture, no output golden.
-- Pinned export must retain the original direct unary ord# worker, one
-- Char# (JSTG rep word) formal, and int closure/result reps. Otherwise this
-- shape is unsupported; do not rewrite the source/capture to manufacture
-- admission. chr# is out of scope and never appears here.
module Main where

import GHC.Exts (Char (..), Int (..), Int#, Char#, ord#)

{-# NOINLINE rawOrd #-}
rawOrd :: Char# -> Int#
rawOrd c = ord# c

observe :: Int -> IO ()
observe n = case chr n of C# c -> print (I# (rawOrd c))

-- Edge pool: NUL, ASCII controls/boundaries/digits/letters, DEL, Latin-1,
-- BMP edges around the surrogate range (never inside it), non-BMP emoji,
-- and the maximum Unicode scalar value.
inputs :: [Int]
inputs = [0, 1, 31, 32, 48, 57, 65, 90, 97, 122, 127, 128, 255, 256, 8364, 55295, 57344, 65535, 65536, 128512, 1114111]

main :: IO ()
main = mapM_ observe inputs
