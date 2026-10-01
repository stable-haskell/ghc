-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden: fires twice. Each binding tail-calls a saturated
-- dead-end function whose concrete result reps ([word]) mismatch the
-- tail's ([int]), so the exporter reconstructs the erased empty case.
-- Both sites are per-binding ord 0 (SDR-1). The callee uses its
-- argument (so the call cannot float to a CAF) and the two sites differ
-- (so GHC cannot merge the bindings).
module EA1Fire (useA, useB) where

import GHC.Exts (Char#, Int#, isTrue#, (+#), (==#))

{-# NOINLINE bot #-}
bot :: Int# -> Char#
bot n = if isTrue# (n ==# 0#) then error "zero" else error "other"

useA :: Int# -> Int#
useA n = case bot n of {}

useB :: Int# -> Int#
useB n = case bot (n +# 1#) of {}
