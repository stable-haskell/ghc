-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle launcher for the fd-wait Haskell corpus.
--
-- STATUS: adopted; capture owned by Main. Captures the native oracle
-- corpus (arms 0-8) for JVM differential. NON-THREADED oracle profile
-- with stdin at EOF (closed pipe or </dev/null).
module Main where

import GHC.Exts (Int (I#))
import FdWaitEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 8]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
