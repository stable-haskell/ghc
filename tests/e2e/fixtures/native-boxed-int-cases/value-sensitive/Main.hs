-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#)

{-# NOINLINE consume #-}
consume :: Int# -> Int# -> IO ()
consume x _ = print (I# x)

-- The outer maxBound word remains live while the inner minBound case runs.
-- Printing it makes a dropped or zeroed saved W lane visible. This companion
-- requires dynamic I# allocation in the consumer and remains unqualified.
main :: IO ()
main = case (maxBound :: Int) of
  I# x -> case (minBound :: Int) of
    I# y -> consume x y
