-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0028 W1PROBE JVM-leg vector program (coordinator heavy leg).
--
-- STATUS: staged-blocked-on-shared-registration. Authored for review
-- and parked unexecuted in the authoring lane: NO GHC/febuild
-- compilation or execution of this vector Haskell has been performed
-- here (the 3 vecarith primops below are unregistered on the parent).
-- It runs through the normal febuild path only after the coordinator
-- registers plus/minus/timesInt32X4# (see VecArithProbe128Check
-- "registered" mode, which REFUSES until then).
--
-- Narrow runnable path: one 128-bit shape (Int32X4: 4 lanes x 32
-- bits), three representative integer lanes (plus/minus/times), one
-- four-lane weighted fold to Int#. Construction AND observation ride
-- the REGISTERED VecByteArray transport (read/writeInt32X4Array# plus
-- scalar read/writeInt32Array# over 16-byte MutableByteArrays), so
-- this leg needs neither pack#/unpack# (unregistered STRUCT slice)
-- nor wide tuples (D10 64-tuple probe): it bypasses the genuine
-- full-slice wide-unpack transport dependency entirely.
--
-- Operands come from VecArithProbe128Model.probeA/probeB (imported,
-- so operand truth cannot skew between legs); the OUTPUT truth
-- (vector result lanes + fold) is produced by the primops under test
-- plus scalar reads and compared against the scalar capture
-- bit-exact. Qualifies the 3 selected rows ONLY, never the other 111.
module VecArithProbe128 (probeEntry) where

import GHC.Exts
import VecArithProbe128Model (probeA, probeB)

-- | Scalar fill of operand A (4 x Int32 at scalar indices 0..3).
{-# NOINLINE fillA #-}
fillA :: Int# -> MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
fillA s# arr s0 =
  case writeInt32Array# arr 0# (probeA s# 0#) s0 of s1 ->
    case writeInt32Array# arr 1# (probeA s# 1#) s1 of s2 ->
      case writeInt32Array# arr 2# (probeA s# 2#) s2 of s3 ->
        writeInt32Array# arr 3# (probeA s# 3#) s3

-- | Scalar fill of operand B (4 x Int32 at scalar indices 0..3).
{-# NOINLINE fillB #-}
fillB :: Int# -> MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
fillB s# arr s0 =
  case writeInt32Array# arr 0# (probeB s# 0#) s0 of s1 ->
    case writeInt32Array# arr 1# (probeB s# 1#) s1 of s2 ->
      case writeInt32Array# arr 2# (probeB s# 2#) s2 of s3 ->
        writeInt32Array# arr 3# (probeB s# 3#) s3

-- | Scalar observation: read back the 4 witness lanes and fold to
-- Int# with weights 1/3/5/7 (wrapping Int64 arithmetic, exact mirror
-- of VecArithProbe128Model.foldRes#).
{-# NOINLINE observe #-}
observe :: MutableByteArray# RealWorld -> State# RealWorld -> Int#
observe muw s0 =
  case readInt32Array# muw 0# s0 of (# s1, l0# #) ->
    case readInt32Array# muw 1# s1 of (# s2, l1# #) ->
      case readInt32Array# muw 2# s2 of (# s3, l2# #) ->
        case readInt32Array# muw 3# s3 of (# _, l3# #) ->
          int32ToInt# l0# +# (3# *# int32ToInt# l1#) +#
            (5# *# int32ToInt# l2#) +# (7# *# int32ToInt# l3#)

-- | plusInt32X4# arm: fill, vector-load both operands, add,
-- vector-store, scalar-observed fold.
{-# NOINLINE runPlus #-}
runPlus :: Int# -> Int#
runPlus s# =
  case newByteArray# 16# realWorld# of (# s1, mua #) ->
    case newByteArray# 16# s1 of (# s2, mub #) ->
      case newByteArray# 16# s2 of (# s3, muw #) ->
        case fillA s# mua s3 of s4 ->
          case fillB s# mub s4 of s5 ->
            case readInt32X4Array# mua 0# s5 of (# s6, va# #) ->
              case readInt32X4Array# mub 0# s6 of (# s7, vb# #) ->
                let vr# = plusInt32X4# va# vb# in
                case writeInt32X4Array# muw 0# vr# s7 of s8 ->
                  observe muw s8

-- | minusInt32X4# arm: same transport, subtract.
{-# NOINLINE runMinus #-}
runMinus :: Int# -> Int#
runMinus s# =
  case newByteArray# 16# realWorld# of (# s1, mua #) ->
    case newByteArray# 16# s1 of (# s2, mub #) ->
      case newByteArray# 16# s2 of (# s3, muw #) ->
        case fillA s# mua s3 of s4 ->
          case fillB s# mub s4 of s5 ->
            case readInt32X4Array# mua 0# s5 of (# s6, va# #) ->
              case readInt32X4Array# mub 0# s6 of (# s7, vb# #) ->
                let vr# = minusInt32X4# va# vb# in
                case writeInt32X4Array# muw 0# vr# s7 of s8 ->
                  observe muw s8

-- | timesInt32X4# arm: same transport, multiply.
{-# NOINLINE runTimes #-}
runTimes :: Int# -> Int#
runTimes s# =
  case newByteArray# 16# realWorld# of (# s1, mua #) ->
    case newByteArray# 16# s1 of (# s2, mub #) ->
      case newByteArray# 16# s2 of (# s3, muw #) ->
        case fillA s# mua s3 of s4 ->
          case fillB s# mub s4 of s5 ->
            case readInt32X4Array# mua 0# s5 of (# s6, va# #) ->
              case readInt32X4Array# mub 0# s6 of (# s7, vb# #) ->
                let vr# = timesInt32X4# va# vb# in
                case writeInt32X4Array# muw 0# vr# s7 of s8 ->
                  observe muw s8

-- | Probe entry: n = op * 16 + seed over 0..47.
{-# NOINLINE probeEntry #-}
probeEntry :: Int# -> Int#
probeEntry n# =
  let op# = quotInt# n# 16#
      s# = remInt# n# 16#
  in case op# of
    0# -> runPlus s#
    1# -> runMinus s#
    2# -> runTimes s#
    _ -> 0# -# 1#
