-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | TL-9-FIX T9-3 q17 (reviewer probe P10): an 'Addr#' (ref-lane, not a
-- closure) tail-returned from a local: @idA a = a@ must RETURN raw, never
-- ENTER. STG shape (pinned, -O0 and -O1): @idA = \r [a] App a []@.
-- Kills the always-ENTER mutant (unconditional ENTER at the :1099
-- tail-local site), which passes q14/q15/q16 but faults here with
-- @fault: ENTER of non-closure: ghcjvm.rts.Addr@.
module Q17 (entry) where

import GHC.Exts

idA :: Addr# -> Addr#
idA a = a
{-# NOINLINE idA #-}

entry :: Int# -> Int#
entry n = case idA "abc"# of a -> case idA a of _ -> n +# 40#
