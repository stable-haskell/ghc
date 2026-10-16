-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Pinned-native driver for 'CompactRegionEntry.entry': prints the 12-line
-- new/resize/size acceptance vector (@index value@) for LATER leased native/JVM
-- qualification. Deterministic stdout.
module Main where

import GHC.Exts (Int (I#))
import CompactRegionEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 11]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
