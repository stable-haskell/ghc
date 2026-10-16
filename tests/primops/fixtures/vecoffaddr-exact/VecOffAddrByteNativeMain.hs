-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native driver for the per-byte OffAddr corpus: prints one row per
-- selector (dense 0-239 plus the default probe 240) as "sel value".
module Main where

import GHC.Exts (Int (I#))
import VecOffAddrByteEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 240]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
