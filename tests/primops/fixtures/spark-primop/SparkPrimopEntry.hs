-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SparkPrimopEntry (entry) where

import GHC.Exts

-- Deterministic spark-primop observations (native-oracle fingerprints:
-- 0 -> 0, 1 -> 0, 2 -> 10, 3 -> 1, 4 -> 1, 5 -> 42).
--
-- Selector order is load-bearing. Selectors 0-2 observe the fresh empty
-- pool before anything is sparked: no background thread sparks, so the
-- pool is empty under any RTS flavour and getSpark# reports (0, False)
-- while numSparks# reports 0. Selectors 3-5 only observe primop return
-- values (par# is pinned to always return 1, spark# returns its
-- argument) and never re-observe the pool: under a threaded oracle a
-- spark thread could otherwise convert a pushed spark between the push
-- and a later pool observation, which would be nondeterministic. There
-- are deliberately no push-then-collect round-trip selectors.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> numSparksNow 0#
  1# -> getSparkFlag 1#
  2# -> getSparkPayloadIsFalse 2#
  3# -> parThunk 3#
  4# -> parValue 4#
  5# -> sparkIdentity 5#
  _# -> (-987654321#)

-- Fresh pool under any RTS: no sparks pushed yet, so 0.
{-# NOINLINE numSparksNow #-}
numSparksNow :: Int# -> Int#
numSparksNow _ =
  case runRW# (\s0 -> case numSparks# s0 of
      (# s1, n #) -> (# s1, n #)) of
    (# _, n #) -> n

-- Fresh pool: flag 0. The payload case instantiates the levpoly result
-- at Bool; on an empty pool it is False (no-op scrutiny).
{-# NOINLINE getSparkFlag #-}
getSparkFlag :: Int# -> Int#
getSparkFlag _ =
  case runRW# (\s0 -> case getSpark# s0 of
      (# s1, flag, x #) -> case x of
        False -> (# s1, flag #)
        True -> (# s1, flag #)) of
    (# _, flag #) -> flag

-- Fresh pool: payload is False, reported as 10 (True would be 11, so a
-- mistyped payload fails loudly instead of colliding with the flag).
{-# NOINLINE getSparkPayloadIsFalse #-}
getSparkPayloadIsFalse :: Int# -> Int#
getSparkPayloadIsFalse _ =
  case runRW# (\s0 -> case getSpark# s0 of
      (# s1, _flag, x #) -> case x of
        False -> (# s1, 10# #)
        True -> (# s1, 11# #)) of
    (# _, tag #) -> tag

{-# NOINLINE mkThunk #-}
mkThunk :: Int# -> Int
mkThunk x = I# (x +# 1#)

-- par# on a live thunk: pinned to return 1.
{-# NOINLINE parThunk #-}
parThunk :: Int# -> Int#
parThunk _ = let t = mkThunk 41# in par# t

-- par# on an already-evaluated value (a dud): still 1.
{-# NOINLINE parValue #-}
parValue :: Int# -> Int#
parValue _ = par# (I# 7#)

-- spark# returns its argument (here 41 + 1 = 42).
{-# NOINLINE sparkIdentity #-}
sparkIdentity :: Int# -> Int#
sparkIdentity _ =
  case runRW# (\s0 -> case spark# (mkThunk 41#) s0 of
      (# s1, y #) -> case y of I# v -> (# s1, v #)) of
    (# _, v #) -> v
