-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native/JVM driver for the apstack-val miss arm: prints one flag row
-- per selector as @"flag sel f"@, then one echo-value row per selector
-- as @"value sel v"@.
--
-- Contract rows (both runtimes must print exactly these; every flag is
-- the miss-arm @0@, every value is the projection through the echoed
-- closure):
--
-- > flag 0 0
-- > flag 1 0
-- > flag 2 0
-- > flag 3 0
-- > flag 4 0
-- > flag 5 0
-- > flag 6 0
-- > flag 7 0
-- > flag 8 0
-- > flag 9 0
-- > flag 10 0
-- > flag 11 0
-- > value 0 41
-- > value 1 22
-- > value 2 49
--
-- Row @value 0@ observes @AVPair 20 21@ (@20 + 21@), row @value 1@
-- observes @I# 22@, row @value 2@ observes the forced echo of @AVPair
-- 24 25@ (@24 + 25@). No addresses are printed. Native execution is
-- Root-owned and queued behind the integrator's heavy lease; see the
-- module header of @Entry@.
module Main where

import GHC.Exts (Int (I#))
import Entry (flagEntry, valueEntry)

main :: IO ()
main = mapM_ observeFlag [0 .. 11] >> mapM_ observeValue [0 .. 2]
  where
    observeFlag n@(I# i) = putStrLn ("flag " ++ show n ++ " " ++ show (I# (flagEntry i)))
    observeValue n@(I# i) = putStrLn ("value " ++ show n ++ " " ++ show (I# (valueEntry i)))
