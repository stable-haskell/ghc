-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import VecOffAddrEntry (entry)

-- Oracle-row printer for the vec-offaddr entry corpus: arms 0-29 cover
-- the 30 vector shapes, row 30 pins the default arm (-1). Rows are
-- stable seeded checksums ("<n> <value>"), with no raw addresses.
main :: IO ()
main = mapM_ observe [0 .. 30]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
