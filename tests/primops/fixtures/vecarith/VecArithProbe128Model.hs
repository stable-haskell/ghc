-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0028 W1PROBE scalar-model oracle for the standalone 128-bit
-- integer-arithmetic probe (selected rows ONLY: plus/minus/timesInt32X4#).
--
-- Native-compilable (scalar Int#/Int32# only, no vector primops): the
-- coordinator heavy leg compiles this module plus
-- VecArithProbe128Main.hs with the pinned GHC and byte-compares the
-- capture against the febuild vector leg (VecArithProbe128.hs).
--
-- Index encoding: n = op * 16 + seed, op 0 = plus, 1 = minus,
-- 2 = times; seed 0..15. In contract: n in 0..47. probeRef maps any
-- out-of-contract n to -1# (never a valid fold by construction? No:
-- -1# CAN be a valid fold; out-of-contract inputs are simply never
-- emitted by either leg's grid driver).
--
-- Operands: probeA/probeB return canonical Int32# lanes. Seeds 0..13
-- ride a fixed linear mix; seeds 14/15 pin wrap edges (plus: max+2 ->
-- min+1; minus: min-1 -> max; times: max*2 -> -2). The vector leg
-- imports THESE functions for its
-- operand fills, so operand truth cannot skew between legs; the
-- OUTPUT truth (vector result lanes + fold) is computed independently
-- on each leg and compared. No NaN, no floats: every lane compares
-- bit-exact.
--
-- The Java probe check (VecArithProbe128Check) mirrors rawA#/rawB# and
-- the fold with an independent BigInteger oracle; any formula drift
-- between the two files fails that check loudly.
module VecArithProbe128Model
  ( probeA
  , probeB
  , probeRef
  ) where

import GHC.Exts

-- Grid top is 47 (op 2, seed 15), held inline by both legs' drivers:
-- pinned GHC rejects top-level bindings of unlifted type, so no
-- shared Int# constant is exported.

-- | Wide (64-bit) operand-A value before Int32 narrowing.
rawA# :: Int# -> Int# -> Int#
rawA# s# l# = case s# of
  14# -> 2147483647#
  15# -> 0# -# 2147483648#
  _ -> s# *# 2654435761# +# l# *# 40503# +# 1#

-- | Wide (64-bit) operand-B value before Int32 narrowing.
rawB# :: Int# -> Int# -> Int#
rawB# s# l# = case s# of
  14# -> 2#
  15# -> 1#
  _ -> s# *# 40503# +# l# *# 2654435761# +# 2#

-- | Canonical operand-A lane (narrow-then-hold as Int32#).
{-# NOINLINE probeA #-}
probeA :: Int# -> Int# -> Int32#
probeA s# l# = intToInt32# (rawA# s# l#)

-- | Canonical operand-B lane (narrow-then-hold as Int32#).
{-# NOINLINE probeB #-}
probeB :: Int# -> Int# -> Int32#
probeB s# l# = intToInt32# (rawB# s# l#)

-- | Scalar result lane: canonical Int32 operands through the op, then
-- wrap modulo 2^32 back to canonical form. add/sub/mul of two
-- Int32-range values always fit Int64, so one narrowing suffices.
res# :: Int# -> Int# -> Int# -> Int#
res# op# s# l# =
  let a# = int32ToInt# (probeA s# l#)
      b# = int32ToInt# (probeB s# l#)
      w# = case op# of
        0# -> a# +# b#
        1# -> a# -# b#
        _ -> a# *# b#
  in int32ToInt# (intToInt32# w#)

-- | Four-lane weighted fold to Int# (wrapping Int64 arithmetic,
-- deterministic on every backend).
foldRes# :: Int# -> Int# -> Int#
foldRes# op# s# =
  res# op# s# 0# +# (3# *# res# op# s# 1#) +#
    (5# *# res# op# s# 2#) +# (7# *# res# op# s# 3#)

-- | Reference fold for grid index n (op = n `quot` 16).
{-# NOINLINE probeRef #-}
probeRef :: Int# -> Int#
probeRef n# =
  let op# = quotInt# n# 16#
      s# = remInt# n# 16#
  in case op# of
    0# -> foldRes# 0# s#
    1# -> foldRes# 1# s#
    2# -> foldRes# 2# s#
    _ -> 0# -# 1#
