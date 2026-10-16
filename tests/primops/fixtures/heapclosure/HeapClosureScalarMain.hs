-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native/JVM driver for the heapclosure scalar shapes: prints one row
-- per selector as \"sel value\", then one size row per selector as
-- \"size sel words\".
--
-- Contract rows (both runtimes must print exactly these value
-- projections):
--
-- > 0 11
-- > 1 108
-- > 2 26
--
-- Row 0 observes 'Triple' (5 + 6), row 1 observes 'HCNothing'
-- (8 + 100), row 2 observes 'HCPair' (13 + 13). No addresses are
-- printed.
--
-- Size rows (@sizeEntry@: post-force 'closureSize#' on fresh 'Triple',
-- 'HCNothing', 'HCPair') are independent per-runtime observations:
-- their values are UNCOOKED until real runs exist on each runtime, and
-- no size equality is claimed here. Native execution is Root-owned;
-- see @README.md@.
module Main where

import GHC.Exts (Int (I#))
import HeapClosureScalarEntry (entry, sizeEntry)

main :: IO ()
main = mapM_ observe [0 .. 2] >> mapM_ observeSize [0 .. 2]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
    observeSize n@(I# i) =
      putStrLn ("size " ++ show n ++ " " ++ show (I# (sizeEntry i)))
