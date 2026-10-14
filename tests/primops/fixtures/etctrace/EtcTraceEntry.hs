-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module EtcTraceEntry (entry) where

import GHC.Exts (Int#, (-#), runRW#, traceBinaryEvent#, traceEvent#, traceMarker#)

-- The input selects each primop and the boundary cases at runtime.  The
-- returned scalar lets the native and JVM launchers compare the same rows;
-- the JVM harness checks sink records independently against the frozen sink
-- contract.  NOINLINE keeps the complete entry as the program boundary.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case runRW# (\s0 -> case n of
  0# -> case traceEvent# "event\0tail"# s0 of
    s1 -> (# s1, n #)
  1# -> case traceBinaryEvent# "b\0y"# 3# s0 of
    s1 -> (# s1, n #)
  2# -> case traceMarker# "mark\0tail"# s0 of
    s1 -> (# s1, n #)
  3# -> case traceBinaryEvent# "ignored"# 0# s0 of
    s1 -> (# s1, n #)
  4# -> case traceBinaryEvent# "ignored"# (0# -# 1#) s0 of
    s1 -> (# s1, n #)
  5# -> case traceBinaryEvent# "ignored"# 65536# s0 of
    s1 -> (# s1, n #)
  -- The corpus invokes only rows 0..5; duplicate the last primop rather
  -- than pulling an unrelated missing-case exception into this entry.
  _ -> case traceBinaryEvent# "ignored"# 65536# s0 of
    s1 -> (# s1, n #)) of
  (# _, result #) -> result
