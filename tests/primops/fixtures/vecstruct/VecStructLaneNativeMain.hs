-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native driver for the per-lane STRUCT corpus: prints one row per
-- selector (dense 0-1847 plus the default probe 1848) as "sel value".
module Main where

import GHC.Exts (Int (I#))
import VecStructLaneEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 1848]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
