{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original fixture for later pinned capture/native/JAR differential. UNRUN.
-- Shape BET: original direct unary notI# with one Int# formal/result.
-- Keep the fixture unchanged when capture decides whether that body exists;
-- no rewriting into xorI#/-# or guessing an exported worker identity.
module Main (main) where

import GHC.Exts (Int (I#), Int#, notI#)

{-# NOINLINE rawComplementI #-}
rawComplementI :: Int# -> Int#
rawComplementI x = notI# x

observe :: Int -> IO ()
observe (I# x) = print (I# (rawComplementI x))

-- Twelve future observations; native GHC supplies the independent stdout.
-- Include signed endpoints and asymmetric patterns, not just small positives.
main :: IO ()
main = mapM_ observe
  [0, 1, -1, 2, -2, 7, -9, 9223372036854775807,
   -9223372036854775808, -9223372036854775807,
   81985529216486895, -81985529216486896]
