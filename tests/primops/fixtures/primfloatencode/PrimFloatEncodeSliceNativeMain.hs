-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Native oracle driver for the PrimFloatEncodeSlice corpus (lanes 0..85).
-- Prints "<lane> <observed>" lines, one per lane, for byte-for-byte
-- comparison with the JVM leg. STAGED: build and run only after the
-- heapclosure heavy owner releases (see the slice header for the exact
-- capture command); this file is authored and typechecked here, never
-- executed by this slice.
module Main where

import PrimFloatEncodeSlice (entry)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. 85]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
