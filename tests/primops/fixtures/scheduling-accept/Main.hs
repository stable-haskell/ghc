-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- | Scheduling-accept --io corpus (Goal 0028): six explicitly exported
-- NOINLINE raw State# probes. The JVM --io entries point at them directly
-- (Main.probeSched etc.), never at GHC-generated wrappers (the mythreadid
-- rule). Native runs Main.main, which sequences all six in oracle order.
--
-- Oracles (exact stdout bytes per --io leg; native main prints all six):
--
-- * probeSched:         @sched:ok\n@    (9B)  fork/MVar handoff of 6
-- * probeTimer:         @timer:ok\n@    (9B)  lone 20 ms idle timer
-- * probeStdin:         @stdin:ok\n@    (9B)  waitRead# fd 0 at EOF
-- * probeStdinWakeup:   @wakeup:ok\n@   (10B) RDY marker, then parked wait
-- * probeTimerHandoff:  @handoff:ok\n@  (11B) 20 ms timer-gated put of 7
-- * probeTimerLeftover: @leftover:ok\n@ (12B) DONE with a 60 s timer pending
--
-- Assertion is by control flow (the H1 write shim accepts STATIC literals
-- only): a wrong handoff value writes @FAIL\n@ instead of the ok bytes.
--
-- The wakeup leg's stderr ready marker goes through the pinned
-- @errorBelch2@ belch row (the existing ordinary pure-profile stderr
-- path: Admission ERROR_BELCH_LABEL, TopHandler/Conc call sites in
-- pinned GHC 9.14, ErrorBelchOps/DeviceWrite emission). The H1
-- capi-write row stays stdout-only (FdWrite refuses fd 2); the belch
-- is its own ccall import and cannot shift the H1 wrapper label (see
-- below). Wire bytes are the standard belch line @\<prog\>: RDY\n@
-- (program prefix plus the unconditional LF); the bridge scans stderr
-- for the pinned @RDY\n@ marker bytes, which the line contains
-- exactly. Both belch literals carry explicit NULs: the leg requires
-- an observed terminator within the carrier span.
--
-- Delays mirror the deterministic pump MATRIX legs (20 ms handoff,
-- 60 s leftover). The leftover child never completes on either
-- backend (JVM shutdown detaches it; the native RTS kills it when
-- main exits). Native oracle stdin is EOF (</dev/null): the wakeup
-- leg then observes EOF-ready with the same bytes; parked wakeup
-- needs the bridge's live pipe and is a JVM-leg property only.
--
-- STATUS: source-complete, capture-owed. FE/JSTG capture, program-jar
-- builds, native oracle capture, and the JVM differential are
-- integrator-owned (leased window). No old-binary integration claims:
-- retained program JARs are RTS ABI 0.3 and prove nothing here.
module Main where

import GHC.Exts (Addr#, Int#, MVar#, RealWorld, State#, Word#, (==#),
  delay#, fork#, newMVar#, putMVar#, takeMVar#, waitRead#)
import GHC.Internal.Types (IO (..), Int (..))

-- First foreign import: the emitted label is
-- ghczuwrapperZC0ZCmainZCMainZCwrite, byte-identical to the H1 allowlisted
-- capi-write shape. Source order is load-bearing: the capi import stays
-- first so its wrapper index is 0 (stdout only; FdWrite refuses fd 2).
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

-- Second foreign import: the pinned errorBelch2 belch row, spelled
-- exactly as the library call sites (TopHandler.hs, Conc/Sync.hs):
-- ccall unsafe, the bare C symbol, (ADDR, ADDR, VOID) -> IO ().
-- ccall imports carry no ghc_wrapper index, so this cannot shift the
-- H1 label above.
foreign import ccall unsafe "HsBase.h errorBelch2" c_belch
  :: Addr# -> Addr# -> IO ()

-- | Stdout emission through the H1 row (fd 1, STATIC literals only).
{-# NOINLINE emit #-}
emit :: Addr# -> Word# -> State# RealWorld -> State# RealWorld
emit addr n s0 = case c_write 1# addr n of
  IO f -> case f s0 of
    (# s1, _ #) -> s1

-- | Stderr ready marker through the belch row (format, then message).
{-# NOINLINE emitReady #-}
emitReady :: State# RealWorld -> State# RealWorld
emitReady s0 = case c_belch "%s\0"# "RDY\0"# of
  IO f -> case f s0 of
    (# s1, _ #) -> s1

-- | (1) fork/MVar handoff: the child hands 6 to the root while the
-- root takeMVars (the FdWaitEntry.forkRepro shape).
{-# NOINLINE schedChild #-}
schedChild :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
schedChild done s0 = case putMVar# done (I# 6#) s0 of
  s1 -> (# s1, 0# #)

{-# NOINLINE probeSched #-}
probeSched :: State# RealWorld -> (# State# RealWorld, () #)
probeSched s0 = case newMVar# s0 of
  (# s1, done #) -> case fork# (schedChild done) s1 of
    (# s2, _tid #) -> case takeMVar# done s2 of
      (# s3, I# v #) -> case v ==# 6# of
        1# -> case emit "sched:ok\n"# 9## s3 of
          s4 -> (# s4, () #)
        _ -> case emit "FAIL\n"# 5## s3 of
          s4 -> (# s4, () #)

-- | (2) Lone idle timer: one 20 ms delay with an empty run queue.
{-# NOINLINE probeTimer #-}
probeTimer :: State# RealWorld -> (# State# RealWorld, () #)
probeTimer s0 = case delay# 20000# s0 of
  s1 -> case emit "timer:ok\n"# 9## s1 of
    s2 -> (# s2, () #)

-- | (5) EOF readiness: waitRead# on fd 0 with stdin at EOF.
{-# NOINLINE probeStdin #-}
probeStdin :: State# RealWorld -> (# State# RealWorld, () #)
probeStdin s0 = case waitRead# 0# s0 of
  s1 -> case emit "stdin:ok\n"# 9## s1 of
    s2 -> (# s2, () #)

-- | (6) Parked stdin wakeup: the RDY marker lands on stderr strictly
-- before the wait arms; the bridge feeds one stdin byte only after
-- observing it. Same source as (5) plus the marker.
{-# NOINLINE probeStdinWakeup #-}
probeStdinWakeup :: State# RealWorld -> (# State# RealWorld, () #)
probeStdinWakeup s0 = case emitReady s0 of
  s1 -> case waitRead# 0# s1 of
    s2 -> case emit "wakeup:ok\n"# 10## s2 of
      s3 -> (# s3, () #)

-- | (3) Timer-gated handoff: the child delays 20 ms, then puts 7;
-- the run-queue-idle root observes it through the MVar.
{-# NOINLINE handoffChild #-}
handoffChild :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
handoffChild done s0 = case delay# 20000# s0 of
  s1 -> case putMVar# done (I# 7#) s1 of
    s2 -> (# s2, 0# #)

{-# NOINLINE probeTimerHandoff #-}
probeTimerHandoff :: State# RealWorld -> (# State# RealWorld, () #)
probeTimerHandoff s0 = case newMVar# s0 of
  (# s1, done #) -> case fork# (handoffChild done) s1 of
    (# s2, _tid #) -> case takeMVar# done s2 of
      (# s3, I# v #) -> case v ==# 7# of
        1# -> case emit "handoff:ok\n"# 11## s3 of
          s4 -> (# s4, () #)
        _ -> case emit "FAIL\n"# 5## s3 of
          s4 -> (# s4, () #)

-- | (4) DONE with leftover timer: the root completes while a 60 s
-- timer child is still pending (the M2/C2 MATRIX leg).
{-# NOINLINE leftoverChild #-}
leftoverChild :: State# RealWorld -> (# State# RealWorld, Int# #)
leftoverChild s0 = case delay# 60000000# s0 of
  s1 -> (# s1, 0# #)

{-# NOINLINE probeTimerLeftover #-}
probeTimerLeftover :: State# RealWorld -> (# State# RealWorld, () #)
probeTimerLeftover s0 = case fork# leftoverChild s0 of
  (# s1, _tid #) -> case emit "leftover:ok\n"# 12## s1 of
    s2 -> (# s2, () #)

-- | Native oracle main: all six probes in WANT_NATIVE_ALL order
-- (sched, timer, stdin, wakeup, handoff, leftover). Run with stdin
-- at EOF. The JVM never runs main: each probe is its own --io leg.
main :: IO ()
main = IO (\s0 -> case probeSched s0 of
  (# s1, _ #) -> case probeTimer s1 of
    (# s2, _ #) -> case probeStdin s2 of
      (# s3, _ #) -> case probeStdinWakeup s3 of
        (# s4, _ #) -> case probeTimerHandoff s4 of
          (# s5, _ #) -> case probeTimerLeftover s5 of
            (# s6, _ #) -> (# s6, () #))
