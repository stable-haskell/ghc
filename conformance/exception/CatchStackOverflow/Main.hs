-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native twin: depth 2000000 under +RTS -K8m (see TEST.toml runtime_flags).
module Main (main) where

import CatchStackOverflow (entry)
import GHC.Exts (Int (I#))
import Prelude

main :: IO ()
main = print (I# (entry 2000000#))
