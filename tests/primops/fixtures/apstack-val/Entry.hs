-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Miss-arm source shapes for the partial @getApStackVal#@ slice
-- (0028-apstackval).
--
-- Each observer applies @getApStackVal#@ to an ordinary (non-@AP_STACK@)
-- carrier, so every flag row must read @0@ on both runtimes: the primop
-- echoes its input with the offset unread. Carriers cover the three
-- miss-arm shapes (evaluated constructor, @Int@ box, unforced thunk)
-- crossed with offsets @{0, 1, -1, huge}@, plus echo-value projections
-- proving the echoed closure is the identical value.
--
-- The @(1, value)@ arm is unreachable from Haskell in this slice: no
-- source construct builds a direct @ApStack@ carrier (thunks suspended
-- by async unwind keep their THUNK header and echo). Hit-arm values are
-- pinned at the Java level in @ApStackValCheck@ over a real
-- @AsyncUnwind@ capture; this fixture pins the miss-arm source shapes,
-- their flag rows, and the echo-value projections. Native execution is
-- Root-owned and queued behind the integrator's heavy lease.
module Entry (flagEntry, valueEntry) where

import GHC.Exts (Int (I#))
import GHC.Prim

-- | Strict pair with unboxed fields.
data AVPair = AVPair Int# Int#

{-# NOINLINE mkPair #-}
mkPair :: Int# -> AVPair
mkPair n = AVPair n (n +# 1#)

{-# NOINLINE mkThunk #-}
mkThunk :: Int# -> AVPair
mkThunk n = mkPair n

projPair :: AVPair -> Int#
projPair (AVPair a b) = a +# b

projInt :: Int -> Int#
projInt (I# v) = v

flagOf :: a -> Int# -> Int#
flagOf x o = case getApStackVal# x o of (# f, _ #) -> f

echoPair :: AVPair -> Int# -> Int#
echoPair p o = case getApStackVal# p o of (# _, q #) -> projPair q

echoInt :: Int -> Int# -> Int#
echoInt b o = case getApStackVal# b o of (# _, c #) -> projInt c

{-# NOINLINE flagPair #-}
flagPair :: Int# -> Int#
flagPair o = case mkPair 41# of p@(AVPair _ _) -> flagOf p o

{-# NOINLINE flagInt #-}
flagInt :: Int# -> Int#
flagInt o = case I# 41# of b -> flagOf b o

{-# NOINLINE flagThunk #-}
flagThunk :: Int# -> Int#
flagThunk o = case mkThunk 41# of t -> flagOf t o

{-# NOINLINE flagEntry #-}
flagEntry :: Int# -> Int#
flagEntry s = case s of
  0# -> flagPair 0#
  1# -> flagPair 1#
  2# -> flagPair (negateInt# 1#)
  3# -> flagPair 9223372036854775807#
  4# -> flagInt 0#
  5# -> flagInt 1#
  6# -> flagInt (negateInt# 1#)
  7# -> flagInt 9223372036854775807#
  8# -> flagThunk 0#
  9# -> flagThunk 1#
  10# -> flagThunk (negateInt# 1#)
  _ -> flagThunk 9223372036854775807#

{-# NOINLINE valueEntry #-}
valueEntry :: Int# -> Int#
valueEntry s = case s of
  0# -> case mkPair (s +# 20#) of p@(AVPair _ _) -> echoPair p 1#
  1# -> case I# (s +# 21#) of b -> echoInt b 1#
  _ -> case mkThunk (s +# 22#) of t -> echoPair t 1#
