-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module KillThreadBuildEntry (entry) where

-- Include the real worker module in the frontend/compiler program, while
-- giving ghc_jvm's standard link-only build path its supported Int# -> Int#
-- entry shape. The differential checker links and runs killThreadEntry
-- directly; this wrapper is not a semantic proxy for that worker.
import KillThreadEntry ()
import GHC.Exts (Int#)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry value = value
