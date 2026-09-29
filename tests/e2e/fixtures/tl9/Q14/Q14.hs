-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | TL-9 q14: a CAF whose body tail-returns a case-bound heap thunk.
-- STG shape (pinned oracle, -O0 and -O1): @c = \\u [] case g 1# of P _ l -> l@.
-- The tail @l@ is @StgApp l []@, which must ENTER @l@: returning the raw
-- reference publishes an unevaluated thunk as @c@'s UPDATE payload, and the
-- next @case c@ then fails @checkcast Con@ with ClassCastException.
module Q14 (entry) where

import GHC.Exts

data P = P Int L
data L = N | C Int L

mk :: Int# -> L
mk k = C (I# k) N
{-# NOINLINE mk #-}

g :: Int# -> P
g k = P (I# k) (mk (k +# 39#))
{-# NOINLINE g #-}

c :: L
c = case g 1# of P _ l -> l
{-# NOINLINE c #-}

entry :: Int# -> Int#
entry n = case c of { C (I# a) _ -> a +# n; N -> n }
