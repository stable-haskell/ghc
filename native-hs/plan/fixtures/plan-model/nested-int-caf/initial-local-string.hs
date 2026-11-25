-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int (I#), Int#)
{-# NOINLINE consume #-}
consume :: Int# -> Int# -> IO ()
consume _ _ = putStrLn "nested-int-case"
-- This control exercises routing, not a value-sensitive word oracle.
main :: IO ()
main = case (maxBound :: Int) of
  I# x -> case (minBound :: Int) of
    I# y -> consume x y
