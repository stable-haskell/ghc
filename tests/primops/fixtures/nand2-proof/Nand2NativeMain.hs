-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle launcher for the NAND2 Haskell corpus.
--
-- STATUS: blocked-on-nand-adoption. Parked unexecuted with
-- 'Nand2Slice'/'Nand2Entry': no GHC compilation or execution in the
-- authoring lane. Post-adoption this main captures the native oracle
-- corpus (arms 0-24 plus the default-arm probe at 25) for JVM
-- differential.
module Main where

import GHC.Exts (Int (I#))
import Nand2Entry (entry)

main :: IO ()
main = mapM_ observe [0 .. 25]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
