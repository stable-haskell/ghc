-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import ByteArrayAddrCopyEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 11]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
