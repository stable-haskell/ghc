-- SPDX-License-Identifier: Apache-2.0
-- | Optional observations of native driver phases. A returned value may be
-- a refusal: END never attests validation, publication, or driver success.
-- There is no global clock, sink, cache, or path-bearing event payload.
module PipelineTiming
  ( Timing
  , Phase (..)
  , TimingExit (..)
  , TimingEvent (..)
  , noTiming
  , stderrTiming
  , timingWithClock
  , withPhase
  , renderTimingEvent
  ) where

import Control.Exception
  ( SomeAsyncException, SomeException, fromException, mask, throwIO, try )
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, hPutStrLn, stderr)

-- | Finite labels, deliberately excluding file names and command lines.
data Phase
  = SchemaBinding | SourceDigest | JdkProbe | ResourceDigests | Frontend
  | FullValidation | SiblingValidation | BootJava | BootJavaPreDigest
  | BootJavaDirSetup | BootJavaPostDigest | BootValidatorSnapshot
  | BootSnapshotRead | BootSnapshotWrite | BootSnapshotReread
  | BootSnapshotCompare
  | BootValidatorVersionTool | BootValidatorValidationTool
  | BootJavaGate | BootJavaSupervisorWait | BootJavaSupervisorReap
  | BootJavaDrainJoin | BootJavaCleanup
  | JstgPublication | JvmEmission
  | JvmReEmission | ArchiveBinding | Assembly | Pruning | Publication
  | BootReceiptRecheck | BootArchiveEstablishment | NativeEnvelope | NativeEnvelopeStage
  deriving (Eq, Show)

data TimingExit = Returned | Raised deriving (Eq, Show)

data TimingEvent
  = TimingBegin !Phase !Word64
  | TimingEnd !Phase !Word64 !Word64 !TimingExit
  deriving (Eq, Show)

data Timing = TimingOff | TimingOn (IO Word64) (TimingEvent -> IO ())

-- | Exact identity wrapper: no clock, sink, masking, or exception handling.
noTiming :: Timing
noTiming = TimingOff

-- | The command opts in explicitly. Flush each small line so a later stop
-- leaves the last BEGIN visible even when the driver has not returned.
stderrTiming :: Timing
stderrTiming = timingWithClock getMonotonicTimeNSec $ \event -> do
  hPutStrLn stderr (renderTimingEvent event)
  hFlush stderr

-- | Injectable observation seam for deterministic checks; never runs tools.
timingWithClock :: IO Word64 -> (TimingEvent -> IO ()) -> Timing
timingWithClock = TimingOn

-- | Timing I/O is best effort. Synchronous clock/sink failures cannot turn
-- a product value or its original exception into a diagnostic failure.
-- Genuine asynchronous cancellation still propagates. A missing END is
-- incomplete evidence, not a completed or successful phase.
diagnostic :: IO a -> IO (Maybe a)
diagnostic action = do
  result <- try action
  case result of
    Right value -> return (Just value)
    Left err -> case fromException err :: Maybe SomeAsyncException of
      Just _ -> throwIO (err :: SomeException)
      Nothing -> return Nothing

withPhase :: Timing -> Phase -> IO a -> IO a
withPhase TimingOff _ action = action
withPhase (TimingOn clock emit) phase action = mask $ \restore -> do
  start <- diagnostic clock
  opened <- case start of
    Nothing -> return Nothing
    Just ns -> diagnostic (emit (TimingBegin phase ns))
  result <- try (restore action)
  case (start, opened) of
    (Just before, Just ()) -> do
      end <- diagnostic clock
      case end of
        Nothing -> return ()
        Just after -> do
          let status = either (const Raised) (const Returned) result
          _ <- diagnostic (emit (TimingEnd phase after (after - before) status))
          return ()
    _ -> return ()
  case result of
    Right value -> return value
    Left err -> throwIO (err :: SomeException)

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Event rendering is one 'ShowS' difference-list pass: the old
-- @(++)@-chain spelling allocated one intermediate string per
-- field. Rendered lines are byte-identical.
renderTimingEvent :: TimingEvent -> String
renderTimingEvent event = build ""
  where
    build = case event of
      TimingBegin phase ns ->
        showString "timing: BEGIN " . showString (phaseName phase)
        . showString " monotonic_ns=" . shows ns
      TimingEnd phase ns elapsed status ->
        showString "timing: END " . showString (phaseName phase)
        . showString " monotonic_ns=" . shows ns
        . showString " elapsed_ns=" . shows elapsed
        . showString " outcome=" . showString (exitName status)
    exitName Returned = "returned"
    exitName Raised = "exception"

phaseName :: Phase -> String
phaseName phase = case phase of
  SchemaBinding -> "schema-binding"
  SourceDigest -> "source-digest"
  JdkProbe -> "jdk-probe"
  ResourceDigests -> "resource-digests"
  Frontend -> "frontend"
  FullValidation -> "native-full-validation"
  SiblingValidation -> "native-sibling-validation"
  BootJava -> "boot-java-validation"
  BootJavaPreDigest -> "boot-java-pre-digest"
  BootJavaDirSetup -> "boot-java-dir-setup"
  BootJavaPostDigest -> "boot-java-post-digest"
  BootValidatorSnapshot -> "boot-validator-snapshot"
  BootSnapshotRead -> "boot-snapshot-read"
  BootSnapshotWrite -> "boot-snapshot-write"
  BootSnapshotReread -> "boot-snapshot-reread"
  BootSnapshotCompare -> "boot-snapshot-compare"
  BootValidatorVersionTool -> "boot-validator-version-tool"
  BootValidatorValidationTool -> "boot-validator-validation-tool"
  BootJavaGate -> "boot-java-gate"
  BootJavaSupervisorWait -> "boot-java-supervisor-wait"
  BootJavaSupervisorReap -> "boot-java-supervisor-reap"
  BootJavaDrainJoin -> "boot-java-drain-join"
  BootJavaCleanup -> "boot-java-cleanup"
  JstgPublication -> "jstg-publication"
  JvmEmission -> "jvm-emission"
  JvmReEmission -> "jvm-re-emission"
  ArchiveBinding -> "archive-binding"
  Assembly -> "assembly"
  Pruning -> "pruning"
  Publication -> "publication"
  BootReceiptRecheck -> "boot-receipt-recheck"
  BootArchiveEstablishment -> "boot-archive-establishment"
  NativeEnvelope -> "native-envelope"
  NativeEnvelopeStage -> "native-envelope-stage"
