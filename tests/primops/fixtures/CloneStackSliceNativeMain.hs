-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Pinned-native driver for 'CloneStackSlice.captureNested': capture under
-- nested continuations, run a major GC with the snapshot live, then print
-- the tag (111). Deterministic stdout @111\\n@ at O0 and O1.
module Main where

import CloneStackSlice (captureNested)
import System.Mem (performMajorGC)

main :: IO ()
main = do
  (tag, snap) <- captureNested
  performMajorGC
  case snap of
    Just _ -> print tag
    Nothing -> print (negate tag)
