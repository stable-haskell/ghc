-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), andI#)

-- A compact source-shape control for the captured T7689 prefix:
-- the entry is a lifted CAF, each case receives a boxed Int (REF),
-- each I# pattern binds one raw word, and the first word remains live
-- through evaluation of the second case.
main :: IO ()
main = case (maxBound :: Int) of
  I# x -> case (minBound :: Int) of
    I# y -> print (I# (andI# x y) == 0)
