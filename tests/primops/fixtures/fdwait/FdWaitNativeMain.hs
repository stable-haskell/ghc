-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle launcher for the fd-wait Haskell corpus.
--
-- STATUS: source-only. Parked unexecuted with 'FdWaitEntry': no GHC
-- compilation or execution in the authoring lane. Post-adoption this main
-- captures the native oracle corpus (arms 0-1 plus the default-arm probe
-- at 2) for JVM differential. NON-THREADED oracle profile with stdin at
-- EOF (closed pipe or </dev/null); capture owned by Main.
module Main where

import GHC.Exts (Int (I#))
import FdWaitEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 2]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
