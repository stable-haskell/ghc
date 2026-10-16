-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native driver for the per-lane OffAddr corpus: prints one row per
-- selector (dense 0-923 plus the default probe 924) as "sel value".
module Main where

import GHC.Exts (Int (I#))
import VecOffAddrLaneEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 924]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
