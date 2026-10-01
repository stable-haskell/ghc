-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden: never fires. One under-saturated tail call
-- (P3), one matching-rep bottoming tail call (P4), one unsafeCoerce#
-- over a returning call (P5 fails on the inner callee, SDR-11).
module EA1NoFire (usePap, useSame, useCo) where

import GHC.Exts (Char#, Int#, unsafeCoerce#, (+#))

{-# NOINLINE two #-}
two :: Int# -> Int# -> Int#
two a b = a +# b

-- | P3: under-saturated tail call stays a bare app (pinned at -O0,
-- where no eta-expansion rewrites the tail).
usePap :: Int# -> Int# -> Int#
usePap a = two a

{-# NOINLINE botS #-}
botS :: Int# -> Char#
botS _ = error "boom"

-- | P4: matching reps (Char# callee at a Char# tail) stay a bare app.
useSame :: Int# -> Char#
useSame n = botS n

{-# NOINLINE helper #-}
helper :: Int# -> Int#
helper m = m +# 1#

-- | P5: the coercion erases but the inner callee returns, so the tail
-- stays a bare app.
useCo :: Int# -> Char#
useCo n = unsafeCoerce# (helper n)
