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
  ) where

import PipelineTiming (Phase, Timing, withPhase)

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
