-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module RaiseEntry (entry) where

import GHC.Exts
import RaiseSlice

-- Entry-style differential corpus for the P4 RAISE slice. Arms 0-8 are
-- caught (values compared); arms 9-11 raise uncaught past the entry
-- (stderr/exit compared separately). A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> catchUf 0#
  1# -> catchOf 0#
  2# -> catchDz 0#
  3# -> forceUf 0#
  4# -> forceOf 0#
  5# -> forceDz 0#
  6# -> floatDz 0#
  7# -> floatDz 1#
  8# -> dupUfOf 0#
  9# -> dupUfOf 1#
  10# -> case (raiseUnderflow# void# :: Int#) of r -> r
  11# -> case (raiseOverflow# void# :: Int#) of r -> r
  12# -> case (raiseDivZero# void# :: Int#) of r -> r
  _# -> 987654321#
