-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where

import ByteArrayAtomicSlice (heapEntry, pinnedEntry)
import GHC.Exts (Int(I#))

main :: IO ()
main = do
  let heap = I# (heapEntry 101#)
      pinned = I# (pinnedEntry 101#)
  print heap
  print pinned
