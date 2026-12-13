-- SPDX-License-Identifier: Apache-2.0
-- | Bounded supervised run with piped stdout/stderr capture.
--
-- 'ProcAdapter' deliberately leaves child output capture out of scope
-- (the tool inherits this process's fds there) and the frozen C
-- supervisor protocol
-- (@tools/supervisor/native/supervisor.h@ AS COMMITTED) offers no output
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
-- * Stream capture reuses ONLY 'Capture's pure accumulator
--   ('newCapture'\/'feedBytes'\/'captureKept'\/'captureCapped')
--   with the same bounds (kept prefix @<= cap@, total @<= cap +
--   drainBound + readChunkBytes@); the blocking 'Capture.drainFd'
--   loop itself is NOT used, because its safe kernel read is
--   exactly the cleanup wedge this module removes.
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
--   closes its own read end EXACTLY ONCE, in its 'finally' (never in
--   the body) -- so a kill landing between verdict and close cannot
--   leak the fd, and the 'finally' publishes the IORef-tracked
--   latest partial prefix rather than an empty fabrication. The
--   parent never closes a read end on any path where a drainer
--   started, so a fast child exit cannot race a still-buffered
--   drain into EBADF, truncated late bytes, or fd-number reuse.
-- * Bounded drain seam: each read end is set nonblocking and
--   drained event-first ('threadWaitRead' under a 'timeout' slice,
--   nonblocking 'fdReadBuf', EAGAIN resumes), so no drainer ever
--   sits in a blocking kernel read and 'killThread' is always
--   promptly deliverable -- there is no safe\/unsafe-FFI wedge for
--   cleanup to block behind. A reaped supervisor does NOT prove end
--   of stream (a descendant may hold a write end open, and SIGKILL
--   escalation is explicitly uncontained), so there is NO absolute
--   drain deadline (a healthy long tool is never truncated) and the
--   join is bounded by 'drainJoinSecs', never assumed. Leftovers are 'killThread'ed
--   and their boxes fill by a 'finally' guarantee (real verdict if
--   the drain already decided, abandonment refusal carrying the
--   accumulator's partial prefix otherwise), collected after
--   release: the join cannot hang, no drainer thread survives, and
--   the process outcome plus any completed stream is preserved
--   alongside the abandonment refusal.
-- * Centralized six-fd ownership (NO nested 'bracketOnError',
--   whose cleanups would double-close read ends their drainers
--   already closed on unwind): create failures close only owned
--   pairs; post-fork transfers run exactly once, still masked; the
--   idempotent ctlW token ('newCloseOnce') is called by BOTH the
--   normal path and the emergency with exactly one actual close;
--   read-end transfer markers ('StartedMarks', flipped only in the
--   masked acquire region) let the centralized emergency close
--   ONLY never-started read ends. The drainer starter itself never
--   closes: on second-fork failure it kills and bounded-joins the
--   started drainer (whose 'finally' owns its close) and rethrows.
-- * Masked acquisition with exhaustive cleanup: the reaped flag is
--   allocated BEFORE fork, drainer startup and transfer marking
--   happen BEFORE 'restore' (no async gap before the emergency is
--   installed), and owned-child cleanup is installed IMMEDIATELY
--   after fork. An outer 'try' converts every synchronous escape
--   into a refusal value; genuine async cancels are RE-RAISED (not
--   swallowed), so 'runCaptured' throws ONLY to propagate an
--   explicit kill of the calling thread -- never for its own
--   failures.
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
-- * Residual: 'collectBox' keeps a one-second backstop against a
--   pathologically undeliverable kill; on expiry a synthetic
--   abandonment refusal (naming the stream) stands in so the caller
--   is never hung by collection itself.
--
-- Toolchain (same discipline as the siblings): pinned oracle GHC
-- @/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc@,
-- @ghc --make -Wall@, deps base + unix only, no handwritten FFI.
module SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , drainJoinSecs
  , frontendStdoutBytes
  , frontendSuccessTerminal
  , runCaptured
  , runCapturedIn
  , runCapturedTimed
  , stripFrontendSuccessTerminal
  ) where

import BootPhaseTiming (withBootGap, withSupervisedWait, withUntimedFallback)
import Capture
  ( CaptureFailure (..)
  , CaptureState
  , DrainOutcome (..)
  , captureCapped
  , captureKept
  , captureKeptLen
  , feedBytes
  , newCapture
  , readChunkBytes
  , validateCap
  , validateDrainBound
  )

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'finishCounted' used to re-scan the kept prefix with 'length kept'
-- to derive 'doDrained': one O(cap) pass per drain verdict on top of
-- the per-chunk scans. The B3 shape reuses the strict kept counter
-- ('captureKeptLen') instead, so verdict construction is O(1) past
-- the kept spine already forced for 'doKept'. Same kept bytes,
-- same counts, same refusal text.
import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  , threadDelay
  , threadWaitRead
  , tryPutMVar
  , tryReadMVar
  )
import Control.Exception
  ( AsyncException
  , IOException
  , SomeException
  , bracket
  , catch
  , finally
  , fromException
  , mask
  , mask_
  , onException
  , throwIO
  , try
  )
import Control.Monad (unless, void)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import Foreign.C.Error (Errno (..), eAGAIN)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, castPtr)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Exception (ioe_errno)
import System.Timeout (timeout)
import PipelineTiming
  (Phase (BootJavaDrainJoin, BootJavaSupervisorReap, BootJavaSupervisorWait), Timing, noTiming)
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
import System.Posix.Directory (changeWorkingDirectory)
import System.Posix.Files (FileStatus, getFileStatus, isDirectory)
import System.Posix.IO
  ( FdOption (NonBlockingRead)
  , closeFd
  , createPipe
  , dupTo
  , fdReadBuf
  , setFdOption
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
import System.Posix.Types (ByteCount, Fd, ProcessID)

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

-- Note [Supervisor success terminal marker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The supervised capture appends exactly one terminal marker line
-- (@supervisor: tool-terminal si_code si_status 1 0\n@, see
-- 'DriverBinding.supervisorTerminal') to the frontend's own stderr.
-- It is wrapper chrome, never a GHC diagnostic: success-path
-- forwarding strips exactly that trailing line and nothing else
-- ('stripFrontendSuccessTerminal'), while frontend stdout rides
-- byte-verbatim ('frontendStdoutBytes') -- a marker-like line inside
-- dump output (for example a string literal in a @-ddump-types@
-- rendering) must survive. Only the byte-exact status-0 marker at
-- the very end strips: a mid-stream marker-like line or a
-- nonzero-status marker is genuine-or-foreign evidence and stays, so
-- it fails loudly in the golden compare instead of vanishing.
--
-- | Exact supervised-run terminal marker on a clean frontend run
-- (see Note [Supervisor success terminal marker]): wrapper chrome
-- the success path strips, never a GHC diagnostic.
frontendSuccessTerminal :: BS.ByteString
frontendSuccessTerminal =
  BS.pack (map (fromIntegral . fromEnum) "supervisor: tool-terminal si_code si_status 1 0\n")

-- | Strip exactly one trailing success terminal marker line from
-- captured frontend stderr; identity otherwise (see Note
-- [Supervisor success terminal marker]). Only the byte-exact
-- status-0 marker at the very end strips.
stripFrontendSuccessTerminal :: BS.ByteString -> BS.ByteString
stripFrontendSuccessTerminal bytes
  | frontendSuccessTerminal `BS.isSuffixOf` bytes =
      BS.take (BS.length bytes - BS.length frontendSuccessTerminal) bytes
  | otherwise = bytes

-- | Frontend stdout bytes ride byte-verbatim on the success path: no
-- marker strip applies here (see Note [Supervisor success terminal
-- marker]). The supervisor terminal marker lives on stderr only, so
-- a marker-like line inside compiler dump output is genuine GHC
-- evidence and must survive.
frontendStdoutBytes :: DrainOutcome -> BS.ByteString
frontendStdoutBytes = BS.pack . doKept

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
captureChild :: Maybe FilePath -> FilePath -> [String] -> Fd -> Fd -> Fd -> Fd -> Fd -> Fd -> IO ()
captureChild mCwd sup argv outR outW errR errW ctlR ctlW =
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
      -- Child-only working directory: set AFTER the fd wiring and
      -- only in the forked child, immediately before exec. A failure
      -- here exits 126 through the existing handler below (the
      -- parent never changes directory and never retries).
      case mCwd of
        Nothing -> return ()
        Just dir -> changeWorkingDirectory dir
      _ <- case argv of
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
-- kill) and its verdict box. The read end is owned cradle-to-grave
-- by the drain thread itself (closed exactly once there); the
-- parent never closes it on any path where a drainer started, so
-- there is no double-close fd-number-reuse race.
data Drainer = Drainer
  { drTid :: !ThreadId
  , drBox :: !(MVar (Either CaptureFailure DrainOutcome))
  }

-- | Build a success\/truncation outcome from accumulator state,
-- mirroring 'Capture.finish': kept spine forced, drained taken from
-- the strict kept counter ('captureKeptLen'), never from a 'length'
-- rescan, so the value holds no lazy pile.
-- See Note [B3 Prune Diag Perf].
finishCounted :: CaptureState -> Int -> Bool -> Bool -> DrainOutcome
finishCounted st consumed eof hitBound =
  let kept = captureKept st
   in DrainOutcome
        { doKept = kept
        , doTotal = consumed
        , doCapped = captureCapped st
        , doDrained = consumed - captureKeptLen st
        , doEOF = eof
        , doHitDrainBound = hitBound
        }

-- | Drain-thread body over an OWNED nonblocking read end. The
-- accumulator lives in an 'IORef' precisely so the 'finally'
-- below can see the LATEST partial prefix even when the kill lands
-- mid-loop: abandonment publishes the real partial bytes, count,
-- and reason -- never an empty fabrication. The fd closes EXACTLY
-- ONCE, in the 'finally' (never in the body): normal verdicts and
-- kills alike pass through it, and nobody else ever closes this
-- fd. Only this thread ever writes its box or closes its fd.
--
-- Every wait in the loop is interruptible: readiness via
-- 'threadWaitRead' under a 'timeout' slice, reads via nonblocking
-- 'fdReadBuf' (never a blocking kernel read, so no safe\/unsafe-FFI
-- wedge for 'killThread' to get stuck behind). EAGAIN after
-- readiness simply resumes the loop; any other read error keeps the
-- partial prefix, count, and reason. There is deliberately NO
-- absolute drain deadline here: drains cover the whole child
-- lifetime (EOF, drain bound, or error ends them); the BOUND lives
-- in the session join, where a held write end past reap becomes a
-- kill with the true partial -- not a silent 5s truncation.
drainer
  :: MVar (Either CaptureFailure DrainOutcome)
  -> Fd
  -> Int
  -> Int
  -> IO ()
drainer box fd cap drain = do
  accRef <- newIORef (newCapture cap, 0)
  finally
    ( do
        verdict <- allocaBytes readChunkBytes $ \buf -> go buf accRef
        putMVar box verdict
    )
    ( do
        (st, consumed) <- readIORef accRef
        ignoreIO (closeFd fd)
        void
          ( tryPutMVar
              box
              ( Left
                  ( CaptureFailure
                      (finishCounted st consumed False False)
                      "drain abandoned before verdict (killed or torn down); partial prefix preserved"
                  )
              )
          )
    )
  where
    bound :: Int
    bound = cap + drain

    -- | The platform's EAGAIN as the 'CInt' 'ioe_errno' reports:
    -- destructured from the pinned 'eAGAIN', never a literal.
    eagainCInt :: CInt
    eagainCInt = case eAGAIN of
      Errno n -> n

    stopError :: CaptureState -> Int -> String -> IO (Either CaptureFailure DrainOutcome)
    stopError st consumed why =
      return (Left (CaptureFailure (finishCounted st consumed False False) why))

    go :: Ptr Word8 -> IORef (CaptureState, Int) -> IO (Either CaptureFailure DrainOutcome)
    go buf accRef = do
      ready <- timeout pollSliceMicros (threadWaitRead fd)
      case ready of
        Nothing -> go buf accRef
        Just () -> do
          r <-
            try (fdReadBuf fd (castPtr buf) (fromIntegral readChunkBytes :: ByteCount))
              :: IO (Either IOException ByteCount)
          (st, consumed) <- readIORef accRef
          case r of
            Left e
              | ioe_errno e == Just eagainCInt ->
                  go buf accRef
              | otherwise -> stopError st consumed ("drain read failed: " ++ show e)
            Right raw
              | got <= 0 ->
                  return (Right (finishCounted st consumed True False))
              | otherwise -> do
                  bytes <- peekArray got (castPtr buf)
                  let !st' = feedBytes st bytes
                      !consumed' = consumed + got
                  writeIORef accRef (st', consumed')
                  if consumed' > bound
                    then return (Right (finishCounted st' consumed' False True))
                    else go buf accRef
              where
                got :: Int
                got = fromIntegral raw

-- | Per-run read-end transfer markers: True once that stream's
-- drainer exists (and therefore owns its read end's exactly-once
-- close). Written only in the masked acquire region, read by the
-- centralized emergency closer.
type StartedMarks = IORef (Bool, Bool)

-- | Idempotent fd close, allocated in two phases: the flag is
-- allocated BEFORE any pipe/fork acquire (so an allocation throw
-- happens with nothing owned yet), and the fd is bound later by
-- pure application. The close action masks itself, so async
-- cannot land between the atomic flag flip and the actual close
-- even when callers invoke it unmasked: exactly one actual close
-- no matter how many owners call it (normal path, emergency, or
-- both racing an unwind).
newCloseOnce :: IO (Fd -> IO ())
newCloseOnce = do
  ref <- newIORef False
  return $ \fd -> mask_ $ do
    done <- atomicModifyIORef' ref (\b -> (True, b))
    unless done (ignoreIO (closeFd fd))

-- | Start both drainers BEFORE the wait loop (deadlock freedom),
-- called ONLY in the masked acquire region (no async gap before
-- the emergency is installed). Read ends are set nonblocking
-- first. Transfer markers flip True per started drainer. This
-- function NEVER closes: setup\/fork failures only kill an
-- already-started drainer (its 'finally' closes its own read end)
-- and rethrow; the centralized emergency is the SOLE closer of
-- never-started read ends, decided by the markers -- so no path
-- closes an fd twice and no path leaks.
startDrainers :: Fd -> Fd -> CaptureCaps -> StartedMarks -> IO (Drainer, Drainer)
startDrainers outR errR caps marks = do
  setFdOption outR NonBlockingRead True
  setFdOption errR NonBlockingRead True
  outBox <- newEmptyMVar
  outTid <- forkIO (drainer outBox outR (capStdout caps) (drainStdout caps))
  writeIORef marks (True, False)
  -- The whole second-drainer acquire (box AND fork) sits inside ONE
  -- 'onException': if the box allocation itself throws, the already
  -- started out-drainer would otherwise orphan with its read end
  -- held open (the outer emergency only cancels the child and
  -- closes never-started ends, so an uncontained writer could hold
  -- outR forever and hang the join). Grouped here, the handler
  -- kills and bounded-joins it first.
  (errBox, errTid) <-
    ( do
        errBox <- newEmptyMVar
        errTid <- forkIO (drainer errBox errR (capStderr caps) (drainStderr caps))
        return (errBox, errTid)
    )
      `onException` ( do
                        killThread outTid
                        -- Bounded join: the kill is promptly
                        -- deliverable by the nonblocking seam; the
                        -- 'finally' then owns outR's close, so this
                        -- handler touches NO fd at all.
                        _ <- timeout 1000000 (takeMVar outBox)
                        return ()
                    )
  writeIORef marks (True, True)
  return (Drainer outTid outBox, Drainer errTid errBox)

-- | Release drainers: kill leftovers (no-op on finished threads).
-- Never closes: each read end is closed exactly once by its own
-- drainer. Runs on every path, including acquisition failure and
-- async abandonment; kills are promptly deliverable because no
-- drainer ever sits in a blocking kernel read.
stopDrainers :: (Drainer, Drainer) -> IO ()
stopDrainers (out, err) = mask_ $ do
  killThread (drTid out)
  killThread (drTid err)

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

-- | Validate an explicit child working directory BEFORE any pipe or
-- fork. Pure shape failures (empty, NUL, non-absolute) and a missing
-- or non-directory target are synchronous refusals that spawn
-- nothing. The accepted path is used as-is: canonical, owned, and
-- policy-readable binding is the CALLER's precondition (no
-- canonicalization here), and the pre-fork stat honestly races a
-- concurrent remover (a lost race fails safe at exec time, see
-- 'captureChild').
checkCwd :: FilePath -> IO (Either String ())
checkCwd dir
  | null dir =
      return (Left "supervised-capture refused: working directory is empty")
  | '\0' `elem` dir =
      return (Left "supervised-capture refused: working directory contains NUL")
  | not ("/" `isPrefixOf` dir) =
      return
        (Left ("supervised-capture refused: working directory is not absolute: " ++ dir))
  | otherwise = do
      st <- try (getFileStatus dir) :: IO (Either IOException FileStatus)
      case st of
        Left _ ->
          return
            (Left ("supervised-capture refused: working directory cannot be stated (missing?): " ++ dir))
        Right s
          | isDirectory s -> return (Right ())
          | otherwise ->
              return
                (Left ("supervised-capture refused: working directory is not a directory: " ++ dir))

-- | Bounded run: validate (pure refusal, no spawn), fork with two
-- output pipes plus the control-stdin pipe, drain both streams from
-- BEFORE the wait loop, enforce the adapter deadline through the
-- frozen cancel path, and always reap. Every SYNCHRONOUS failure --
-- including acquisition throws -- is a 'ProcOutcome' or drain
-- 'Left'; genuine async cancels are re-raised so a killed caller
-- stays killed (see 'fromAsync').
runCaptured :: SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCaptured = runCapturedTimed noTiming

-- | Timed bounded run. Today the ONLY timed caller is the boot
-- validator launch ('BootValidatorRun.launchTool'), so the gap
-- labels below are boot-scoped by construction; any future
-- non-boot timed caller needs its own phase labels first.
-- Under 'noTiming' this is exactly 'runCaptured'.
runCapturedTimed :: Timing -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedTimed timing = runCapturedWithTimed timing Nothing

-- | Bounded run with an explicit child working directory. The
-- directory is validated (absolute, NUL-free, existing directory)
-- before any pipe or fork; the change itself happens ONLY in the
-- forked child after fd wiring and before exec, so the calling
-- process (and its threads) never change directory.
runCapturedIn :: FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedIn dir = runCapturedWith (Just dir)

-- | Shared worker: 'Nothing' preserves the legacy no-chdir path
-- exactly; 'Just' adds the pre-fork validation above and threads the
-- directory to the forked child only.
runCapturedWith :: Maybe FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedWith = runCapturedWithTimed noTiming

-- | Shared timed worker. The 'Timing' threads into the wait, reap,
-- and drain-join gaps below; under 'noTiming' every wrapper is the
-- exact identity, so legacy behavior is unchanged.
runCapturedWithTimed :: Timing -> Maybe FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedWithTimed timing mCwd req caps = do
  result <-
    try runChecked :: IO (Either SomeException CapturedOutcome)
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

    -- | Cwd gate: 'Nothing' skips straight to the legacy body;
    -- 'Just' validates before any pipe or fork. 'mCwd' below is the
    -- worker's own binding, so the legacy body keeps its exact
    -- shape and the fork site reads it from the closure.
    runChecked :: IO CapturedOutcome
    runChecked = case mCwd of
      Nothing -> runBody
      Just dir -> do
        cwdOk <- checkCwd dir
        case cwdOk of
          Left why ->
            return (CapturedOutcome (ProcRefused why) (emptyFailure why) (emptyFailure why))
          Right () -> runBody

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
          -- Ownership refs allocated FIRST (before any pipe/fork
          -- acquire): a throw here owns nothing yet and propagates
          -- cleanly to the outer converter. The fd binds later by
          -- pure application below.
          marks <- newIORef (False, False)
          closeOnce <- newCloseOnce
          -- Explicit six-fd ownership (NO nested bracketOnError:
          -- its cleanups would double-close read ends whose
          -- drainers already closed them on async unwind). Each
          -- create failure closes ONLY the pairs already owned
          -- (no drainer, no child yet); after fork the single-shot
          -- transfers below run exactly once, still masked; every
          -- later handler touches only fds it still owns -- except
          -- through the idempotent token and the transfer markers
          -- below, which make even racing handlers safe.
          (outR, outW) <- createPipe
            `onException` return ()
          (errR, errW) <- createPipe
            `onException` (ignoreIO (closeFd outR) >> ignoreIO (closeFd outW))
          (ctlR, ctlW) <- createPipe
            `onException` ( ignoreIO (closeFd outR) >> ignoreIO (closeFd outW)
                            >> ignoreIO (closeFd errR) >> ignoreIO (closeFd errW)
                          )
          pid <-
            forkProcess
              (captureChild mCwd (srSupervisor req) argv outR outW errR errW ctlR ctlW)
              `onException` ( ignoreIO (closeFd outR) >> ignoreIO (closeFd outW)
                              >> ignoreIO (closeFd errR) >> ignoreIO (closeFd errW)
                              >> ignoreIO (closeFd ctlR) >> ignoreIO (closeFd ctlW)
                            )
          -- Single-shot transfer, exactly once: the parent's copies
          -- of the child-side ends close here and are never touched
          -- again by any later handler (async is still masked).
          ignoreIO (closeFd outW)
          ignoreIO (closeFd errW)
          ignoreIO (closeFd ctlR)
          -- Bind the pre-allocated idempotent token to ctlW (pure:
          -- cannot throw). Both the normal path and the emergency
          -- call it, with exactly one actual close either way; the
          -- transfer markers let the emergency close ONLY
          -- never-started read ends.
          let closeCtlW = closeOnce ctlW
          -- Owned-child cleanup installed IMMEDIATELY after fork:
          -- any later failure cancels/reaps at most this child,
          -- closes ctlW idempotently, and closes exactly the
          -- read ends no drainer ever owned.
          let emergency :: IO ()
              emergency =
                mask_ $
                  catch
                    ( do
                        result <- try (cancelAndReap pid reaped) :: IO (Either SomeException ProcOutcome)
                        closeCtlW
                        (startedOut, startedErr) <- readIORef marks
                        unless startedOut (ignoreIO (closeFd outR))
                        unless startedErr (ignoreIO (closeFd errR))
                        -- The reap core already ran (timed, or via its
                        -- untimed fallback) before any exception below:
                        -- the fd closes still run first, then a genuine
                        -- kill keeps propagating instead of being
                        -- swallowed into a refusal-shaped silence.
                        case result of
                          Left err -> case fromAsync err of
                            Just async -> throwIO async
                            Nothing -> return ()
                          Right _ -> return ()
                    )
                    (\err -> case fromAsync err of
                      Just async -> throwIO async
                      Nothing -> return ())
              supervised :: IO CapturedOutcome
              supervised =
                ( do
                    (proc, boxes) <-
                      bracket
                        (startDrainers outR errR caps marks)
                        stopDrainers
                        ( \drainers ->
                            restore (runWait pid reaped deadline closeCtlW drainers)
                              `onException` emergency
                        )
                    -- Post-release collection: leftover kills have
                    -- published by now (bounded by the kill
                    -- deliverability seam plus 'collectBoundSecs').
                    joined <- withBootGap timing BootJavaDrainJoin (do
                      outCome <- collectBox "stdout" (fst boxes)
                      errCome <- collectBox "stderr" (snd boxes)
                      return (outCome, errCome))
                    let (outCome, errCome) = joined
                    return (CapturedOutcome proc outCome errCome)
                )
                  `onException` emergency
          supervised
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

    -- | One wait: deadline wait, idempotent control-hold release,
    -- bounded drain join. Runs restored (async-deliverable); every
    -- unwind path lands in the centralized emergency, which owns
    -- exactly the still-unowned closes. Drains cover the whole
    -- child lifetime with no absolute deadline; the BOUND is the
    -- post-reap join ('drainJoinSecs'), so a healthy long tool is
    -- never truncated. Verdict boxes escape to the post-bracket
    -- collection below (after release killed leftovers).
    runWait
      :: ProcessID
      -> IORef Bool
      -> Double
      -> IO ()
      -> (Drainer, Drainer)
      -> IO (ProcOutcome, (MVar (Either CaptureFailure DrainOutcome), MVar (Either CaptureFailure DrainOutcome)))
    runWait pid reaped deadline closeCtlW drainers = do
      proc <- withSupervisedWait timing BootJavaSupervisorWait (waitForChild pid reaped deadline) `onException` cancelAndReap pid reaped
      closeCtlW
      _ <- joinDrainers drainers
      return (proc, (drBox (fst drainers), drBox (snd drainers)))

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
    --
    -- The timed attempt carries an untimed mandatory fallback: a
    -- timing/diagnostic fault at the reap BEGIN/END (including an
    -- async fault surfacing from the sink, which 'withPhase' would
    -- otherwise propagate without running the owned body) reruns the
    -- same untimed core masked, then the original exception is
    -- rethrown. Genuine cancellation still kills the caller, but
    -- never before the owned child is cancelled and reaped.
    cancelAndReap :: ProcessID -> IORef Bool -> IO ProcOutcome
    cancelAndReap pid reaped =
      withUntimedFallback timing BootJavaSupervisorReap
        (cancelAndReapCore pid reaped)
        (cancelAndReapCore pid reaped)

    -- | UNTIMED mandatory cancel/reap core: the only body that may own
    -- the child. Never wrapped in timing itself; both the timed
    -- attempt and the fallback run exactly this code.
    cancelAndReapCore :: ProcessID -> IORef Bool -> IO ProcOutcome
    cancelAndReapCore pid reaped = do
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
