-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Pinned lifecycle conformance main: prints the PinnedLifecycle.entry
-- fingerprint (pinned write, overlap copy both directions, freeze and
-- resize readback packed into one integer).
module Main (main) where

import PinnedLifecycle (entry)
import GHC.Exts (Int(I#))

main :: IO ()
main = print (I# (entry 0#))
