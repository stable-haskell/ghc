-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Pinned-native driver for 'CompactSizeEntry.entry': prints the 20-line
-- size/resize acceptance vector (@index value@) for LATER leased native/JVM
-- qualification. Deterministic stdout; no compact primop is exercised.
module Main where

import CompactSizeEntry (entry)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. 19]
  where
    observe (I# i#) = case entry i# of
      r# -> putStrLn (show (I# i#) ++ " " ++ show (I# r#))
