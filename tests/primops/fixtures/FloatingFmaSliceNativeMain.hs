-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Compile this actual primop fixture with the matching pinned GHC:
-- ghc --make -O1 -mfma -iPATH/TO/fixtures FloatingFmaSliceNativeMain.hs -o probe
module Main where

import FloatingFmaSlice (entry)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. 51]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
