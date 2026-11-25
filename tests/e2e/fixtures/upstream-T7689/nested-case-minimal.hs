-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

main :: IO ()
main = case (maxBound :: Int) of
  I# max# -> case (minBound :: Int) of
    I# min# -> print (I# (max# `andI#` min#) == 0)
