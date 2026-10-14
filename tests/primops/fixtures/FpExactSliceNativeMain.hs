-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import FpExactSlice (entry)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. 195]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
