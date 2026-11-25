{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh-source probe for a direct call followed by a strict case continuation.
-- The pinned capture must establish the producer shape before this is used as
-- a native-ownership or explicit-stack acceptance claim.
module Main where

import GHC.Exts (Int (I#), Int#, (+#))

{-# NOINLINE rawCallee #-}
rawCallee :: Int# -> Int#
rawCallee y = y +# 1#

{-# NOINLINE rawCaller #-}
rawCaller :: Int# -> Int# -> Int#
rawCaller x y = case rawCallee y of r -> x +# r

main :: IO ()
main = print (I# (rawCaller 20# 21#))
