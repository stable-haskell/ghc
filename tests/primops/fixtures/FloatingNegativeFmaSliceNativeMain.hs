-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import FloatingNegativeFmaSlice (entry)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. 63]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
