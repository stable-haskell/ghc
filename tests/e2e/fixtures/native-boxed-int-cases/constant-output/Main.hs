-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#)

{-# NOINLINE message #-}
message :: String
message = []

{-# NOINLINE consume #-}
consume :: Int# -> Int# -> IO ()
consume _ _ = putStrLn message

-- The maxBound/minBound I# bindings mirror the first nested-case spine in
-- the captured T7689 shape. The consumer observes routing while returning
-- a constant IO result; the empty top-level message avoids address-literal
-- lowering and prints only the newline; this is not a word-value oracle.
main :: IO ()
main = case (maxBound :: Int) of
  I# x -> case (minBound :: Int) of
    I# y -> consume x y
