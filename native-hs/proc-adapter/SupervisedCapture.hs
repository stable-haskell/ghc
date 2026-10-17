-- SPDX-License-Identifier: Apache-2.0
-- | Bounded supervised run with piped stdout/stderr capture.
--
-- 'ProcAdapter' deliberately leaves child output capture out of scope
-- (the tool inherits this process's fds there) and the frozen C
-- supervisor protocol
-- (@jvm/compiler/native/supervisor.h@ AS COMMITTED) offers no output
-- redirection flags, so a caller that needs the tool's output bounded
-- must own the pipes. This module is that owner and nothing else.
--
-- Frozen reuse, never reinvented:
--
-- * The supervisor argv comes ONLY from
--   'ProcAdapter.buildSupervisorArgv' (absolute-path enforcement,
--   NUL refusal, timeout\/CPU\/adapter range discipline). A 'Left'
--   spawns nothing.
-- * Natural (uncancelled) exit mapping is ONLY
--   'ProcAdapter.mapSupervisorExit' over the frozen exit vocabulary
--   (tool exit @N -> N@; 124 timeout; 125 cancel; 126 error; signal
--   deaths are 'ProcKilled'). The cancel-path mapping mirrors
--   'ProcAdapter' against the same header: our own deadline SIGTERM
--   turning into 125 is 'ProcTimeout' ONLY when the SIGTERM send
--   succeeded; a 125 without an ordered cancel stays 'ProcRefused';
--   signal deaths on the cancel path are refusals (containment
--   unproven); SIGKILL escalation is ALWAYS 'ProcRefused', even if
--   the supervisor is later observed exiting 0.
-- * Stream capture is ONLY 'Capture.drainFd' per stream (kept prefix
--   @<= cap@, total @<= cap + drainBound + readChunkBytes@, never
--   throws).
--
-- Ownership discipline (same as 'ProcAdapter', local flags):
--
-- * Control stdin: the child gets a dedicated control pipe read end
--   as its stdin (the parent holds the write end open until the
--   child is reaped), exactly like the sibling adapter. Ambient
--   stdin EOF in this process can therefore never surface as a
--   spurious 125 cancel, and a caller whose own stdin is at EOF
--   (or \/dev\/null) still gets a clean 'ProcOk' on tool exit 0. No
--   global fd of this process is ever redirected: only the forked
--   child dups pipe ends onto its own stdin\/stdout\/stderr, so
--   concurrent writers in other threads are unaffected.
-- * Read-fd lifetime belongs to the drainer: each drain thread
--   closes its own read end only AFTER its drain verdict is decided.
--   The parent never closes a read end out from under a running
--   drain, so a fast child exit cannot race a still-buffered drain
--   into EBADF, truncated late bytes, or fd-number reuse.
-- * Bounded join: a reaped supervisor does NOT prove end of stream
--   (a descendant may hold a write end open, and SIGKILL escalation
--   is explicitly uncontained), so drain completion is joined under
--   'drainJoinSecs', not assumed. Leftovers are 'killThread'ed and
--   their boxes are filled by a 'finally' guarantee (real verdict if
--   the drain already finished, abandonment refusal otherwise), so
--   the join cannot hang and no drainer thread survives: no orphan
--   threads, and the process outcome plus any completed stream is
--   preserved alongside the abandonment refusal.
-- * Masked acquisition with exhaustive cleanup: all three pipes are
--   created under 'bracketOnError', the reaped flag is allocated
--   BEFORE fork, owned-child cleanup is installed IMMEDIATELY after
--   fork, and drainer startup kills any started drainer if a later
--   acquisition step throws. An outer 'try' converts EVERY escape
--   (including acquisition throws outside the inner handler) into a
--   refusal value: 'runCaptured' never throws.
-- * Never-signal-after-reap: the cancel entry checks the flag first
--   and refuses immediately on an already-reaped pid (the number may
--   already identify an unrelated process) instead of burning poll
--   budgets or touching the number.
-- * Deadlock freedom: drain threads start BEFORE the wait loop, so a
--   chatty child can never wedge its output pipe against a parent
--   that stopped reading. Genuine two-stream concurrency needs a
--   threaded runtime (compile @-threaded@, as 'Capture' already
--   requires); without it the drains still complete but serialize.
--
-- Scope honesty (NOT implemented, NOT claimed):
--
-- * 'ProcOk' still proves only tool exit 0, never output meaning.
-- * Captured bytes are evidence transport, not validation: semantic
--   admission stays with the validator slices and resource
--   admission. A drain bound hit ('doHitDrainBound') means the
--   stream was TRUNCATED for the caller, never silently complete.
-- * Residual: a drainer wedged in a truly uninterruptible kernel
--   read (undeliverable 'killThread') outlives the join; the verdict
--   still falls back bounded (see 'joinDrainers'), but that thread
--   is documented, not denied.
--
-- Toolchain (same discipline as the siblings): pinned oracle GHC
-- @/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc@,
-- @ghc --make -Wall@, deps base + unix only, no handwritten FFI.
module SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , drainJoinSecs
  , runCaptured
  ) where

import Capture
  ( CaptureFailure (..)
  , DrainOutcome (..)
  , drainFd
  , validateCap
  , validateDrainBound
  )
import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , threadDelay
  , tryPutMVar
  , tryReadMVar
  )
import Control.Exception
  ( AsyncException
  , SomeException
  , bracket
  , bracketOnError
  , catch
  , finally
  , fromException
  , mask
  , mask_
  , onException
  , throwIO
  , try
  )
import Control.Monad (void)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import ProcAdapter
  ( ProcOutcome (..)
  , SupervisedRequest (..)
  , buildSupervisorArgv
  , mapSupervisorExit
  , maxAdapterSecs
  , minAdapterSecs
  , supervisorExitCancelled
  , supervisorExitError
  )
import System.Exit (ExitCode (..))
import System.Posix.IO
  ( closeFd
  , createPipe
  , dupTo
  , stdError
  , stdInput
  , stdOutput
  )
import System.Posix.Process
  ( ProcessStatus (..)
  , executeFile
  , exitImmediately
  , forkProcess
  , getProcessStatus
  )
import System.Posix.Signals (sigKILL, sigTERM, signalProcess)
import System.Posix.Types (Fd, ProcessID)

-- | Per-stream capture caps. Validated by 'Capture' before any fork;
-- a refusal spawns nothing.
data CaptureCaps = CaptureCaps
  { capStdout :: !Int
  , drainStdout :: !Int
  , capStderr :: !Int
  , drainStderr :: !Int
  }
  deriving (Eq, Show)

-- | One bounded run: the supervisor outcome plus each stream's
-- drain verdict. Stream verdicts are independent: a truncated or
-- failed drain never rewrites the process outcome, and a process
-- refusal never fabricates stream bytes.
data CapturedOutcome = CapturedOutcome
  { coProc :: !ProcOutcome
  , coStdout :: !(Either CaptureFailure DrainOutcome)
  , coStderr :: !(Either CaptureFailure DrainOutcome)
  }
  deriving (Eq, Show)

-- | Bound on joining drain completion after the child is reaped
-- (seconds). A reaped child does not prove end of stream, so this
-- bound -- not the reap event -- decides abandonment.
drainJoinSecs :: Double
drainJoinSecs = 5

-- | Fallback bound for collecting a box after leftover drainers were
-- killed (seconds). Killed drainers fill their box via 'finally';
-- this bound covers only the residual wedge.
collectBoundSecs :: Double
collectBoundSecs = 1

-- | Nonblocking waitpid poll slice (microseconds; same value as the
-- sibling adapter so deadline granularity matches).
pollSliceMicros :: Int
pollSliceMicros = 50000

-- | SIGTERM-grace poll budget before SIGKILL escalation (same value
-- as the sibling adapter: 100 slices of 50ms).
cancelGraceSlices :: Int
cancelGraceSlices = 100

-- | Post-SIGKILL reap budget (same value as the sibling adapter).
reapBoundSlices :: Int
reapBoundSlices = 100

-- | Refusal-shaped empty drain used when validation fails before
-- any byte could flow, or when a drainer is abandoned.
emptyFailure :: String -> Either CaptureFailure DrainOutcome
emptyFailure why =
  Left (CaptureFailure (DrainOutcome [] 0 False 0 True False) why)

-- | Validate caps and the adapter bound before any fork. All fields
-- are strict-checked now so a misconfigured caller spawns nothing.
checkCaps :: SupervisedRequest -> CaptureCaps -> Either String ()
checkCaps req caps = do
  _ <- validateCap (capStdout caps)
  _ <- validateDrainBound (drainStdout caps)
  _ <- validateCap (capStderr caps)
  _ <- validateDrainBound (drainStderr caps)
  checkAdapterSecs (srAdapterSecs req)

-- | Adapter-bound range check (same bounds the sibling adapter
-- enforces: whole-second granularity keeps poll accounting exact).
checkAdapterSecs :: Double -> Either String ()
checkAdapterSecs s
  | not (isFiniteDouble s) =
      Left "supervised-capture refused: adapter bound seconds must be finite"
  | s < minAdapterSecs || s > maxAdapterSecs =
      Left
        ("supervised-capture refused: adapter bound outside [1,3600]s: " ++ show s)
  | otherwise = Right ()

-- | Finite 'Double' seconds.
isFiniteDouble :: Double -> Bool
isFiniteDouble x = not (isNaN x) && not (isInfinite x)

-- | Forked-child body: close the read ends and the control write
-- end, wire the output write ends onto stdout\/stderr and the
-- control read end onto stdin, exec the supervisor. 'executeFile'
-- supplies @argv[0]@ itself, so the built argv's head is dropped
-- here; the builder output still carries the full frozen argv. Any
-- failure exits 126 (the frozen supervisor\/launch error code).
captureChild :: FilePath -> [String] -> Fd -> Fd -> Fd -> Fd -> Fd -> Fd -> IO ()
captureChild sup argv outR outW errR errW ctlR ctlW =
  catch childBody childFailed
  where
    childBody :: IO ()
    childBody = do
      closeFd outR
      closeFd errR
      closeFd ctlW
      _ <- dupTo outW stdOutput
      _ <- dupTo errW stdError
      _ <- dupTo ctlR stdInput
      if outW == stdOutput then return () else closeFd outW
      if errW == stdError then return () else closeFd errW
      if ctlR == stdInput then return () else closeFd ctlR
      case argv of
        [] -> exitImmediately (ExitFailure supervisorExitError)
        (_ : rest) -> executeFile sup False rest Nothing
      exitImmediately (ExitFailure supervisorExitError)

    childFailed :: SomeException -> IO ()
    childFailed _ = exitImmediately (ExitFailure supervisorExitError)

-- | Swallow cleanup-path failures: decided values must not be
-- replaced by exceptions.
ignoreIO :: IO () -> IO ()
ignoreIO act = catch act handleIgnored
  where
    handleIgnored :: SomeException -> IO ()
    handleIgnored _ = return ()

-- | Nonblocking reap poll marking ownership synchronously under
-- 'mask_'.
pollReap :: IORef Bool -> ProcessID -> IO (Maybe ProcessStatus)
pollReap reaped pid = mask_ $ do
  mst <- getProcessStatus False False pid
  case mst of
    Just _ -> writeIORef reaped True >> return mst
    Nothing -> return Nothing

-- | Bounded nonblocking reap.
boundedReap :: IORef Bool -> ProcessID -> Int -> IO (Maybe ProcessStatus)
boundedReap reaped pid = go
  where
    go :: Int -> IO (Maybe ProcessStatus)
    go n = do
      mst <- pollReap reaped pid
      case mst of
        Just _ -> return mst
        Nothing
          | n <= 0 -> return Nothing
          | otherwise -> threadDelay pollSliceMicros >> go (n - 1)

-- | Render a reaped status for refusal text.
showStatus :: ProcessStatus -> String
showStatus (Exited code) = "exited " ++ show code
showStatus (Terminated sig coreDumped) =
  "terminated by signal "
    ++ show (fromIntegral sig :: Int)
    ++ (if coreDumped then " (core dumped)" else "")
showStatus (Stopped sig) =
  "stopped by signal " ++ show (fromIntegral sig :: Int)

-- | Map a reaped status on the cancel path, mirroring the sibling
-- adapter against the same frozen header. A 125 exit is our own
-- deadline ('ProcTimeout') ONLY when the SIGTERM send succeeded.
mapCancelled :: Either String () -> ProcessStatus -> ProcOutcome
mapCancelled termRes st = case st of
  Exited code
    | code == ExitFailure supervisorExitCancelled -> case termRes of
        Right () -> ProcTimeout
        Left why ->
          ProcRefused
            ( "supervised-capture cancel unproven (cancel SIGTERM "
                ++ why
                ++ "); supervisor exited 125 without an ordered cancel"
            )
    | otherwise -> mapSupervisorExit code
  Terminated sig _ ->
    ProcRefused
      ( "supervised-capture SIGTERM cancel: supervisor died by signal "
          ++ show (fromIntegral sig :: Int)
          ++ "; group containment unproven"
          ++ case termRes of
            Left why -> "; cancel SIGTERM " ++ why
            Right () -> ""
      )
  Stopped sig ->
    ProcRefused
      ("supervisor unexpectedly stopped by signal " ++ show (fromIntegral sig :: Int))

-- | Map a reaped status on the natural (uncancelled) path: the
-- frozen exit vocabulary, signal deaths as kills.
mapNatural :: ProcessStatus -> ProcOutcome
mapNatural (Exited code) = mapSupervisorExit code
mapNatural (Terminated sig _) = ProcKilled (fromIntegral sig)
mapNatural (Stopped sig) =
  ProcRefused
    ("supervisor unexpectedly stopped by signal " ++ show (fromIntegral sig :: Int))

-- | One drain thread's handles: its identity (for the bounded-join
-- kill), its verdict box, and the read end it alone may close.
data Drainer = Drainer
  { drTid :: !ThreadId
  , drBox :: !(MVar (Either CaptureFailure DrainOutcome))
  , drFd :: !Fd
  }

-- | Drain-thread body: decide the verdict, THEN close the read end
-- (the parent never closes it early), then publish. The 'finally'
-- guarantees the box fills exactly once even under 'killThread':
-- the real verdict if the drain already decided, an abandonment
-- refusal otherwise. Only this thread ever writes its box.
drainer :: MVar (Either CaptureFailure DrainOutcome) -> Fd -> Int -> Int -> IO ()
drainer box fd cap drain =
  ( do
      verdict <- drainFd fd cap drain
      ignoreIO (closeFd fd)
      putMVar box verdict
  )
    `finally` ensureBox
  where
    ensureBox :: IO ()
    ensureBox =
      void
        ( tryPutMVar
            box
            (emptyFailure "drain abandoned before verdict (killed or torn down)")
        )

-- | Start both drainers BEFORE the wait loop (deadlock freedom). If
-- the second acquisition throws, the first drainer is killed (its
-- box fills via 'finally', nobody reads it, the thread dies: no
-- orphan) and both read ends are closed before rethrowing, so no fd
-- leaks either.
startDrainers :: Fd -> Fd -> CaptureCaps -> IO (Drainer, Drainer)
startDrainers outR errR caps = do
  outBox <- newEmptyMVar
  outTid <-
    forkIO
      (drainer outBox outR (capStdout caps) (drainStdout caps))
  (errBox, errTid) <-
    ( do
        errBox <- newEmptyMVar
        errTid <-
          forkIO
            (drainer errBox errR (capStderr caps) (drainStderr caps))
        return (errBox, errTid)
    )
      `onException` (killThread outTid
        >> ignoreIO (closeFd outR)
        >> ignoreIO (closeFd errR))
  return (Drainer outTid outBox outR, Drainer errTid errBox errR)

-- | Release drainers: kill leftovers (no-op on finished threads),
-- then close both read ends. Runs on every path, including
-- acquisition failure and async abandonment.
stopDrainers :: (Drainer, Drainer) -> IO ()
stopDrainers (out, err) = mask_ $ do
  killThread (drTid out)
  killThread (drTid err)
  ignoreIO (closeFd (drFd out))
  ignoreIO (closeFd (drFd err))

-- | Bounded drain join: wait until both boxes hold verdicts or
-- 'drainJoinSecs' passes. Leftovers are NOT waited on further; the
-- bracket release kills them and their 'finally' fills the boxes.
-- Returns True when both drains completed naturally.
joinDrainers :: (Drainer, Drainer) -> IO Bool
joinDrainers (out, err) = do
  start <- getMonotonicTime
  let deadline = start + drainJoinSecs
      go = do
        mOut <- tryReadMVar (drBox out)
        mErr <- tryReadMVar (drBox err)
        case (mOut, mErr) of
          (Just _, Just _) -> return True
          _ -> do
            now <- getMonotonicTime
            if now >= deadline
              then return False
              else threadDelay pollSliceMicros >> go
  go

-- | Collect a box after release killed the leftovers: their
-- 'finally' has filled it. Bounded by 'collectBoundSecs' against
-- the documented residual wedge; on expiry a synthetic
-- abandonment refusal stands in (the wedged thread is reported,
-- not denied).
collectBox :: String -> MVar (Either CaptureFailure DrainOutcome) -> IO (Either CaptureFailure DrainOutcome)
collectBox stream box = do
  start <- getMonotonicTime
  let deadline = start + collectBoundSecs
      go = do
        mVerdict <- tryReadMVar box
        case mVerdict of
          Just verdict -> return verdict
          Nothing -> do
            now <- getMonotonicTime
            if now >= deadline
              then
                return
                  ( emptyFailure
                      ("drain verdict uncollectable after bounded kill on "
                        ++ stream
                        ++ "; wedged in an uninterruptible read (residual, reported)")
                  )
              else threadDelay pollSliceMicros >> go
  go

-- | Bounded run: validate (pure refusal, no spawn), fork with two
-- output pipes plus the control-stdin pipe, drain both streams from
-- BEFORE the wait loop, enforce the adapter deadline through the
-- frozen cancel path, and always reap. Never throws: every failure
-- -- including acquisition throws outside the inner handler -- is a
-- 'ProcOutcome' or drain 'Left'.
runCaptured :: SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCaptured req caps = do
  result <-
    try runBody :: IO (Either SomeException CapturedOutcome)
  case result of
    Right outcome -> return outcome
    Left err ->
      -- Async cancellations land here too (same as the sibling
      -- adapter's outer 'try'): the masked handlers below already
      -- cancelled and reaped at most the owned child, so this value
      -- reports the abandonment instead of hanging the caller.
      -- Re-raise genuine async cancels instead of swallowing them:
      -- a caller that was killed must stay killed.
      case fromAsync err of
        Just async -> throwIO async
        Nothing ->
          return
            ( CapturedOutcome
                (ProcRefused ("supervised-capture internal failure (no exception escapes): " ++ show err))
                (emptyFailure (show err))
                (emptyFailure (show err))
            )
  where
    -- | Async cancels ('ThreadKilled', 'UserInterrupt', ...) propagate
    -- so a caller that killed THIS run stays killed; everything else
    -- becomes a refusal value.
    fromAsync :: SomeException -> Maybe AsyncException
    fromAsync = fromException

    runBody :: IO CapturedOutcome
    runBody = case checkCaps req caps of
      Left why ->
        return (CapturedOutcome (ProcRefused why) (emptyFailure why) (emptyFailure why))
      Right () -> case buildSupervisorArgv req of
        Left why ->
          return (CapturedOutcome (ProcRefused why) (emptyFailure why) (emptyFailure why))
        Right argv -> mask $ \restore -> do
          start <- getMonotonicTime
          let deadline = start + srAdapterSecs req
          reaped <- newIORef False
          let cleanupPipe (r, w) = ignoreIO (closeFd r) >> ignoreIO (closeFd w)
          bracketOnError createPipe cleanupPipe $ \(outR, outW) ->
            bracketOnError createPipe cleanupPipe $ \(errR, errW) ->
              bracketOnError createPipe cleanupPipe $ \(ctlR, ctlW) -> do
                pid <-
                  forkProcess
                    (captureChild (srSupervisor req) argv outR outW errR errW ctlR ctlW)
                -- Owned-child cleanup installed IMMEDIATELY after fork
                -- (still masked): any later failure cancels/reaps at
                -- most this child.
                let emergency :: IO ()
                    emergency =
                      catch
                        (cancelAndReap pid reaped >> return ())
                        (\(_ :: SomeException) -> return ())
                    supervised :: IO CapturedOutcome
                    supervised =
                      ( do
                          closeFd outW
                          closeFd errW
                          closeFd ctlR
                          restore (runSession pid reaped deadline outR errR ctlW)
                      )
                        `onException` emergency
                (supervised `finally` (ignoreIO (closeFd outW)
                  >> ignoreIO (closeFd errW)
                  >> ignoreIO (closeFd ctlR)
                  >> ignoreIO (closeFd ctlW)))
                  `catch` \(err :: SomeException) ->
                    case fromAsync err of
                      Just async -> throwIO async
                      Nothing ->
                        return
                          ( CapturedOutcome
                              (ProcRefused ("supervised-capture session failure: " ++ show err))
                              (emptyFailure (show err))
                              (emptyFailure (show err))
                          )

    -- | One session: drainers first, deadline wait, control-hold
    -- release on reap, bounded drain join. Drainer release (kill +
    -- close) runs on every exit; verdicts are collected after
    -- release so leftover kills have filled their boxes.
    runSession :: ProcessID -> IORef Bool -> Double -> Fd -> Fd -> Fd -> IO CapturedOutcome
    runSession pid reaped deadline outR errR ctlW =
      bracket (startDrainers outR errR caps) stopDrainers $ \drainers -> do
        proc <-
          (waitForChild pid reaped deadline `onException` cancelAndReap pid reaped)
            `finally` ignoreIO (closeFd ctlW)
        _ <- joinDrainers drainers
        outCome <- collectBox "stdout" (drBox (fst drainers))
        errCome <- collectBox "stderr" (drBox (snd drainers))
        return (CapturedOutcome proc outCome errCome)

    -- | Deadline wait: natural reap maps the frozen vocabulary;
    -- expiry takes the frozen SIGTERM cancel path.
    waitForChild :: ProcessID -> IORef Bool -> Double -> IO ProcOutcome
    waitForChild pid reaped deadline = do
      mst <- pollReap reaped pid
      case mst of
        Just st -> return (mapNatural st)
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then cancelAndReap pid reaped
            else threadDelay pollSliceMicros >> waitForChild pid reaped deadline

    -- | Frozen cancel entry. An already-reaped pid refuses
    -- immediately: the number may already identify an unrelated
    -- process, and burning grace budgets on it would only delay
    -- the verdict.
    cancelAndReap :: ProcessID -> IORef Bool -> IO ProcOutcome
    cancelAndReap pid reaped = do
      done <- mask_ (readIORef reaped)
      if done
        then
          return
            (ProcRefused "supervised-capture cancel skipped: supervisor already reaped; numeric pid may be reused")
        else do
          termRes <- mask_ $ do
            res <- try (signalProcess sigTERM pid) :: IO (Either SomeException ())
            case res of
              Right () -> return (Right ())
              Left err -> return (Left ("signal send failed: " ++ show err))
          graceLoop pid reaped termRes cancelGraceSlices

    graceLoop :: ProcessID -> IORef Bool -> Either String () -> Int -> IO ProcOutcome
    graceLoop pid reaped termRes n = do
      mst <- pollReap reaped pid
      case mst of
        Just st -> return (mapCancelled termRes st)
        Nothing
          | n <= 0 -> escalate pid reaped termRes
          | otherwise -> threadDelay pollSliceMicros >> graceLoop pid reaped termRes (n - 1)

    escalate :: ProcessID -> IORef Bool -> Either String () -> IO ProcOutcome
    escalate pid reaped termRes = do
      killRes <- mask_ $ do
        done <- readIORef reaped
        if done
          then return (Left "not signalled: supervisor already reaped; numeric pid may be reused")
          else do
            res <- try (signalProcess sigKILL pid) :: IO (Either SomeException ())
            case res of
              Right () -> return (Right ())
              Left err -> return (Left ("signal send failed: " ++ show err))
      mst <- boundedReap reaped pid reapBoundSlices
      let termNote = case termRes of
            Left why -> "; cancel SIGTERM " ++ why
            Right () -> ""
          killNote = case killRes of
            Left why -> "; escalation SIGKILL " ++ why
            Right () -> ""
          notes = termNote ++ killNote
      case mst of
        Just st ->
          return
            ( ProcRefused
                ( "supervised-capture deadline escalation: supervisor SIGKILLed (containment unproven); observed status "
                    ++ showStatus st
                    ++ "; escalation is always a refusal"
                    ++ notes
                )
            )
        Nothing ->
          return
            ( ProcRefused
                ( "supervised-capture deadline escalation: no status from supervisor within reap bound after SIGKILL"
                    ++ notes
                )
            )
