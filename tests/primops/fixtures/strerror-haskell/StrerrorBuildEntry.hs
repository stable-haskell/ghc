-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module StrerrorBuildEntry (entry) where

import GHC.Exts (Int#, (+#))
import StrerrorEntry ()

-- reg_suite's ordinary febuild link-only path accepts an Int# -> Int# entry.
-- The semantic JVM check links and executes StrerrorEntry.$wstrerrorEntry.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry value = value +# 1#
