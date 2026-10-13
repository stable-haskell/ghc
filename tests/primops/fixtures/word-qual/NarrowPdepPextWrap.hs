-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module NarrowPdepPextWrap where

import GHC.Exts

-- Build-root shim for the gate-4 NarrowPdepPext program leg (Goal 0024).
-- The launcher's non-IO entry contract is one Int# in, one Int# out
-- (Main --link-only: 1 argument of [int], result [int]);
-- NarrowPdepPextSlice exposes only (Word#, Word#) -> Word# entries, so
-- the program build roots here while the slice module is compiled
-- alongside into the same program.jar. The check driver links the
-- NarrowPdepPextSlice entries directly out of that jar and never
-- invokes this root. Self-contained by design: the compiler takes no
-- --entry argument, so retention of the slice module cannot depend on
-- this root referencing it. Calls no slice entry; changes no slice
-- semantics, corpus, or gate.
{-# NOINLINE root #-}
root :: Int# -> Int#
root n = n
