-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | TL-9-FIX T9-2 q19 (DT-3 case-twin, reviewer TQ3Case): @mkBad@ raises
-- under @catch#@, twice, consumed by @case@. The verbatim DT-3 probe
-- consumes through @dataToTag#@, which is not implemented on this tree
-- (HELLO-DATATAG is not integrated); the @case@ twin keeps the
-- load-bearing producer shape. JSTG shape (pinned): at -O1 the worker
-- @$wmkBad = \r [n] case n of {0# -> App lvl1 []}@ with @lvl1@ a
-- @raise#@ CAF reaches the :1107 tail top-level site; at -O0 @mkBad@
-- keeps the @raise#@ inline and the site is not reached. @mkBad@ stays
-- a separate closure (NOINLINE) so the tail case survives; without the
-- :1107 guard the -O1 run silently loses the exception (@101@ instead
-- of @4747@). Native @4747@/@4747@; JVM @4747@/@4747@ on the tip.
module Q19 (entry) where

import GHC.Exts

mkBad :: Int# -> Bool
mkBad n = case n of
  0# -> raise# (I# 7#)
  _ -> True
{-# NOINLINE mkBad #-}

io0 :: State# RealWorld -> (# State# RealWorld, Int# #)
io0 s = case mkBad 0# of { True -> (# s, 1# #); False -> (# s, 0# #) }
{-# NOINLINE io0 #-}

handler :: Int -> State# RealWorld -> (# State# RealWorld, Int# #)
handler (I# k) s = (# s, k +# 40# #)
{-# NOINLINE handler #-}

run :: State# RealWorld -> (# State# RealWorld, Int# #)
run s = catch# io0 handler s
{-# NOINLINE run #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> case run s of
  (# s1, r1 #) -> case run s1 of
    (# s2, r2 #) -> (# s2, r1 *# 100# +# r2 #)) of
  (# _, r #) -> r
