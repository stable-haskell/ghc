-- SPDX-License-Identifier: Apache-2.0
-- | Default-off per-phase timers for the untimed gaps inside the
-- BootJava interval.
--
-- SOURCE ONLY, UNRUN. This helper adds no timing framework: every
-- entry is a thin wrapper over the existing 'PipelineTiming.withPhase'
-- and 'PipelineTiming.Timing'. When the caller passes 'TimingOff'
-- (the default), 'withPhase' is the exact identity wrapper, so
-- stdout, stderr, capture caps, refusals, oracles, and cleanup
-- semantics are unchanged -- zero behavior change.
--
-- Why the 'Phase' parameter: the gap labels below need new 'Phase'
-- constructors (see PHASEMAP.md for the exact additive lines), and
-- this task forbids editing the shared 'PipelineTiming.hs'. Each
-- entry therefore takes the intended 'Phase' as an argument: today an
-- integrator passes an existing stand-in phase (or 'TimingOff'); once
-- the listed constructors land, the call sites pass the dedicated
-- constructor with no helper change. The helper never names a
-- constructor, so it compiles against the existing interface only.
module BootPhaseTiming
  ( withBootGap
  , withBootValidationGate
  , withSupervisedWait
  , withSupervisedReap
  , withBootCleanup
  , withUntimedFallback
  ) where

import Control.Exception (AsyncException, SomeException, catch, fromException, mask_, throwIO, try)
import PipelineTiming (Phase, Timing, withPhase)

-- B3: every gap wrapper is a one-step alias for 'withPhase'. The
-- INLINE pragmas below let the caller inline the alias away, so the
-- default-off ('TimingOff') observation lane allocates no wrapper
-- closure per gap and compiles to the exact identity it documents.
-- Semantics, refusals, and event streams are unchanged.
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 audit: this module allocates nothing per gap (aliases only,
-- no string assembly, no traversal), so there is no quadratic scan
-- to linearize. The note pins that verdict for the slice.
{-# INLINE withBootGap #-}
{-# INLINE withBootValidationGate #-}
{-# INLINE withSupervisedWait #-}
{-# INLINE withSupervisedReap #-}
{-# INLINE withBootCleanup #-}

-- | General untimed-gap timer: observation only, identity under
-- 'TimingOff'. The caller supplies the gap's dedicated 'Phase' once
-- the PHASEMAP.md constructors land.
withBootGap :: Timing -> Phase -> IO a -> IO a
withBootGap = withPhase

-- | Gap 1: pure compiler boot-validation gate
-- ('validateBootJava' in SourceToJar.hs). Covers gate evaluation
-- only; a refusal returns before any phase-END diagnostic alters it.
withBootValidationGate :: Timing -> Phase -> IO a -> IO a
withBootValidationGate = withPhase

-- | Gap 2a: process-supervision wait (deadline wait loop:
-- 'waitForChild' in SupervisedCapture.hs, 'waitForSupervisor' in
-- ProcAdapter.hs). Covers the wait only, never the child lifetime
-- claim: the interval INCLUDES supervisor latency, so it is never
-- pure tool time.
withSupervisedWait :: Timing -> Phase -> IO a -> IO a
withSupervisedWait = withPhase

-- | Gap 2b: cancel/reap path ('cancelAndReap'/'graceLoop'/'escalate'
-- in SupervisedCapture.hs, 'cancelSupervised'/'graceLoop'/
-- 'escalateSupervised' in ProcAdapter.hs). Timed separately from the
-- wait so a healthy run (no cancel) records no reap interval.
withSupervisedReap :: Timing -> Phase -> IO a -> IO a
withSupervisedReap = withPhase

-- | Gap 3: cleanup ('cleanupSnapshots', 'restoreStageWritable',
-- 'lockStageForChild' in the snapshot/run modules). Covers
-- best-effort removal only; cleanup failures are swallowed by the
-- underlying actions, never converted into verdicts here.
withBootCleanup :: Timing -> Phase -> IO a -> IO a
withBootCleanup = withPhase

-- | Timed attempt with an untimed mandatory fallback. The attempt runs
-- under 'withPhase'; when it throws, the fallback reruns the owned
-- core with no timing at all (masked), then the ORIGINAL exception is
-- rethrown verbatim. The fallback path covers exactly the two faults
-- 'withPhase' cannot clean up itself: a timing/diagnostic fault at a
-- BEGIN/END (including an async fault surfacing from the sink, which
-- propagates without running the owned body) and a genuine async
-- delivery into the timed body. Success, product values, refusals,
-- and 'noTiming' identity are unchanged: the fallback runs only on
-- the exception path, and the original result or exception is
-- preserved either way.
--
-- The fallback is best-effort and bounded (one masked run): a
-- synchronous fallback failure never replaces the original exception
-- (the owned cores passed here report failures as values, so this arm
-- only fires on a buggy fallback), while a genuine async fault out of
-- the fallback itself still propagates instead of being swallowed.
withUntimedFallback :: Timing -> Phase -> IO a -> IO a -> IO a
withUntimedFallback timing phase attempted fallback =
  withPhase timing phase attempted `catch` \err -> do
    fallbackOutcome <- try (mask_ fallback)
    case fallbackOutcome of
      Right _ -> throwIO (err :: SomeException)
      Left fallbackErr -> case fromException fallbackErr :: Maybe AsyncException of
        Just _ -> throwIO fallbackErr
        Nothing -> throwIO (err :: SomeException)
