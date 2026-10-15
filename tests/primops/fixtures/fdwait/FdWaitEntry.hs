-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | waitRead#/waitWrite# stdio proof entry (Goal 0024 fd-wait lane).
--
-- STATUS: source-only. Parked unexecuted: no GHC compilation or execution
-- in the authoring lane. The native oracle capture and the fd-wait service
-- registration are owned by the integrator (Main).
--
-- Shape per the FD-WAIT DECISION record: waitRead#/waitWrite# are
-- (Int#,void#)->() (an Int# fd operand plus the State# token, State#-only
-- result). Each arm runs one wait primop through runRW# and echoes the
-- waited-on fd, so a swapped arm fails loudly instead of colliding.
--
-- Oracle environment (load-bearing): arm 1 waits on fd 0 (stdin), so the
-- oracle must run with stdin at EOF (closed pipe or a </dev/null redirect),
-- never a live terminal. The EOF-ready rule (EOF/hangup is READY without
-- consuming bytes) makes arm 1 return promptly there. Arm 0 waits on fd 1
-- (stdout); the suite captures stdout to a file, which is always writable.
-- The oracle runs under the NON-THREADED profile (threaded exercises a
-- different path). Rows are STABLE: small Ints only, no addresses.
--
-- Declared rows: 0 -> 1, 1 -> 0, default -> 987654321. The default probe
-- follows the Nand2Entry oracle convention. Full pipe-matrix coverage
-- (empty/readable/EOF/full->writable, independent waiters, closed/reused
-- fd, masking/cancel/race/shutdown) stays in the Java FdWaitCheck lane,
-- not here.
module FdWaitEntry (entry) where

import GHC.Exts

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> waitWriteFd 1#
  1# -> waitReadFd 0#
  _# -> 987654321#

-- waitWrite# on the given fd, then echo the fd.
{-# NOINLINE waitWriteFd #-}
waitWriteFd :: Int# -> Int#
waitWriteFd fd =
  case runRW# (\s0 -> case waitWrite# fd s0 of
      s1 -> (# s1, fd #)) of
    (# _, out #) -> out

-- waitRead# on the given fd, then echo the fd.
{-# NOINLINE waitReadFd #-}
waitReadFd :: Int# -> Int#
waitReadFd fd =
  case runRW# (\s0 -> case waitRead# fd s0 of
      s1 -> (# s1, fd #)) of
    (# _, out #) -> out
