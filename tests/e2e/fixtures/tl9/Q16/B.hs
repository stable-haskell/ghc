-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | TL-9B q16: a CAF whose body tail-returns a top-level thunk.
-- Body verbatim from the TL-9 adjacent-finding probe (coord/probes/tl9-alias/B.hs):
-- @c = case g 1# of P _ _ -> other@ where @other = mk 40#@ is a top-level
-- thunk. The tail @other@ is @StgApp other []@, which must ENTER @other@:
-- returning the raw static reference publishes an unevaluated thunk as
-- @c@'s UPDATE payload, and the next @case c@ then fails @checkcast Con@
-- with ClassCastException.
module B (entry) where
import GHC.Exts
data P = P Int L
data L = N | C Int L
mk :: Int# -> L
mk k = C (I# k) N
{-# NOINLINE mk #-}
g :: Int# -> P
g k = P (I# k) (mk (k +# 39#))
{-# NOINLINE g #-}
other :: L
other = mk 40#
{-# NOINLINE other #-}
c :: L
c = case g 1# of P _ _ -> other
{-# NOINLINE c #-}
entry :: Int# -> Int#
entry n = case c of { C (I# a) _ -> a +# n; N -> n }
