-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle launcher for the fdReady Haskell corpus.
--
-- STATUS: source-only; capture owned by Main. Captures the native oracle
-- corpus (arms 0-15) for the JVM differential. Each arm builds and closes
-- its own pipe; rows are stable '<selector> <value>' integers, no
-- addresses. Total bounded wait is sub-second (25ms timeout + 500ms
-- writer budget on the safe leg).
module Main where

import GHC.Exts (Int (I#))
import FdReadyEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 15]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
