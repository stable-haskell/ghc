-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | Execution fixture for test_tagtoenum_exec: three entries sharing one
-- export. Every tagToEnum# site takes an opaque (NOINLINE, arg-derived) tag
-- so the site survives at -O0 and -O1 (the test refuses to run vacuous).
module TagEnumExec (mapT, catchOor, oorTop, Trio(..)) where

import GHC.Exts

data Trio = T0 | T1 | T2

{-# NOINLINE pick #-}
pick :: Int# -> Int#
pick n = case n of
  0# -> 0#
  1# -> 1#
  _ -> 2#

{-# NOINLINE num #-}
num :: Trio -> Int#
num t = case t of
  T0 -> 0#
  T1 -> 1#
  T2 -> 2#

-- | In-range positional map over Trio (n = 3). mapT 2 = 2 + 2 * 10 = 22.
mapT :: Int# -> Int#
mapT n = num (tagToEnum# (pick n)) +# num (tagToEnum# n) *# 10#

{-# NOINLINE oorTag #-}
oorTag :: Int# -> Int#
oorTag n = case n of
  0# -> 5#
  _ -> 5#

catchBody :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
catchBody t s = case num (tagToEnum# t) of
  r -> (# s, I# r #)
{-# NOINLINE catchBody #-}

handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)
{-# NOINLINE handler #-}

-- | catch# over a COMPUTED out-of-range tag: the lowering always raises,
-- the seq-only handler always answers 7. (Native would read garbage here
-- instead of throwing; the catchable raise is target-defined per ADR 0017
-- D6, and this entry pins the JVM side of that decision.)
catchOor :: Int# -> Int#
catchOor n = case runRW# (\s -> catch# (\s0 -> catchBody (oorTag n) s0) handler s) of
  (# _, I# r #) -> r

-- | Uncaught computed out-of-range tag: exit 1 with the profile's
-- target_defined.tagtoenum_out_of_range rendering on stderr.
oorTop :: Int# -> Int#
oorTop n = num (tagToEnum# (oorTag n))
