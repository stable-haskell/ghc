-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native twin: the same entry under the native oracle.
module Main (main) where

import GHC.Exts (Int (I#))
import TagEnumCatch (entry)
import Prelude

main :: IO ()
main = print (I# (entry 0#))
