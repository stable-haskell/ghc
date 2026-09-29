-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | TL-9-FIX T9-2 q18 (DT-2 case-twin, reviewer TQ10CafCase): the q14
-- shape @c = case g 1# of P _ l -> l@, consumed twice via @case@ and
-- combined. The verbatim DT-2 probe consumes through @dataToTag#@,
-- which is not implemented on this tree (HELLO-DATATAG is not
-- integrated); the @case@ twin exercises the same TL-9 producer side
-- (the tail-local site must ENTER the thunk @l@, so the second ENTER
-- sees WHNF). Native @85@/@85@. RED without the :1099 guard
-- (@ClassCastException@, exit 4, both levels); GREEN on the tip.
module Q18 (entry) where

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
entry n = case c of { C (I# a) _ -> case c of { C (I# b) _ -> a +# b +# n; N -> n }; N -> n }
