-- SPDX-License-Identifier: Apache-2.0
-- | Native bounded-process adapter to the frozen C supervisor protocol.
--
-- Frozen seam (read-only, never edited by this slice):
-- @tools/supervisor/native/supervisor.h@ and the header comment of
-- @tools/supervisor/native/supervisor.c@ AS COMMITTED. The adapter builds
-- exactly the frozen argv:
--
-- @supervisor --timeout-ms N --cpu-seconds M -- ABSOLUTE_TOOL ARGS...@
--
-- and never invents protocol: the READY proof (exactly byte @0x52@),
-- the exec-failure sequence (@[0x52, 0x45]@), and the exit vocabulary
-- (tool exit @N -> N@; tool death by signal @S -> 128+S@; @124@
-- timeout; @125@ cancelled; @126@ supervisor\/launch\/protocol error;
-- a numeric @127@ always means the tool itself ran and exited 127)
-- are defined by that header alone and only mapped here, never
-- redefined.
--
-- Discipline:
--
-- * Absolute-tool enforcement: relative (or empty, or NUL-bearing)
--   supervisor\/tool paths are refused as values, never spawned.
-- * Range discipline: @--timeout-ms@\/@--cpu-seconds@ are derived
--   from finite 'Double' seconds; non-finite, negative, or over-cap
--   inputs are refused. When the adapter bound is shorter than the
--   supervisor timeout, the adapter cancel wins ('ProcTimeout' via
--   the frozen 125 cancel); callers that want the supervisor's own
--   124 verdict keep the adapter bound beyond the supervisor timeout
--   (at least past 'cancelGraceSecs').
-- * Spawn uses ONLY 'System.Posix.Process' (@forkProcess@,
--   @executeFile@, @getProcessStatus@) and 'System.Posix.Signals'
--   (@signalProcess@). The @process@ package is NOT used; there is no
--   handwritten FFI. There is deliberately NO process-global SIGALRM
--   timer: per-invocation deadlines use the monotonic clock
--   ('GHC.Clock.getMonotonicTime', base only) with bounded nonblocking
--   polling, so overlapping concurrent calls cannot disturb each
--   other or any preexisting ambient timer.
-- * The supervisor's control stdin (fd 0) is a pipe whose write end
--   this adapter holds open for the whole run, so ambient stdin EOF
--   can never cause a spurious 125 cancel.
-- * Deadline path uses the FROZEN cancel semantics: SIGTERM to the
--   supervisor lets it group-kill and reap the tool (exit 125, mapped
--   to 'ProcTimeout' because the cause was our deadline). Only if the
--   supervisor ignores SIGTERM past a grace bound is SIGKILL
--   escalated, and that path is ALWAYS 'ProcRefused' -- even if the
--   supervisor is later observed exiting 0 -- because the frozen C
--   header documents supervisor-SIGKILL as uncontained. The observed
--   post-escalation status is preserved inside the refusal text, never
--   mapped to success.
-- * Never a guessed PGID: only the direct supervisor pid is ever
--   signalled. Group containment is the supervisor's proven-pgid job,
--   never 'killpg' from here.
-- * Never-orphan and never-signal-after-reap: pipe/fork/parent-close
--   acquisition runs under 'mask' with bracket-style cleanup, and an
--   explicit live\/reaped ownership flag travels with the direct pid.
--   Every reaping poll marks the flag in the same masked step that
--   observes the status; every signal site refuses a reaped pid (the
--   number may already identify an unrelated process). Async
--   abandonment therefore kills and reaps at most the still-owned
--   child, never a stranger.
-- * Bounded waits only: every wait is a nonblocking
--   @getProcessStatus False@ poll; there is no blocking waitpid
--   anywhere, so cleanup cannot overshoot its bound. Signal-send
--   failures are carried in the refusal text, never silently dropped;
--   cleanup paths perform no blocking diagnostic IO, so a full
--   inherited stderr cannot stall a bounded cancel.
--
-- Scope honesty (NOT implemented, NOT claimed):
--
-- * Child output capture, draining, and byte caps do not exist here.
--   The tool inherits this process's stdout\/stderr (and all other
--   fds and the environment); nothing is piped, drained, or limited.
-- * Trusted-tool precondition: absolute-path enforcement proves path
--   shape, not safety. The tool -- and everything it transitively
--   execs, loads, or contacts -- must already be trusted compiler
--   tooling in a trustworthy environment: the supervisor execs it
--   directly with inherited fds and environment and provides no
--   sandbox of its own.
--
-- Toolchain (verified before use):
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc@
-- sha256 @4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483@,
-- @ghc --make -Wall@, deps base-4.22.0.0 + unix-2.8.8.0 only (global db
-- @..\/lib\/package.conf.d@ plus the wrapper-exposed unix-2.8.8.0 also
-- recorded at @cabal-store\/stage2\/host\/aarch64-apple-darwin\/package.conf.d\/unix-2.8.8.0.conf@).
-- No cabal, no extra packages, no handwritten FFI.
module ProcAdapter
  ( SupervisedRequest (..)
  , ProcOutcome (..)
  , maxTimeoutSecs
  , maxCpuSecs
  , maxAdapterSecs
  , minAdapterSecs
  , cancelGraceSecs
  , supervisorExitTimeout
  , supervisorExitCancelled
  , supervisorExitError
  , buildSupervisorArgv
  , mapSupervisorExit
  , runSupervised
  , runSupervisorArgv
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception
  ( SomeException
  , bracketOnError
  , catch
  , finally
  , mask
  , mask_
  , onException
  , try
  )
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)
import System.Posix.Files (fileAccess)
import System.Posix.IO (closeFd, createPipe, dupTo, stdInput)
import System.Posix.Process
  ( ProcessStatus (..)
  , executeFile
  , exitImmediately
  , forkProcess
  , getProcessStatus
  )
import System.Posix.Signals
  ( Signal
  , sigKILL
  , sigTERM
  , signalProcess
  )
import System.Posix.Types (Fd, ProcessID)

-- | One supervised invocation: absolute supervisor binary, absolute
-- tool plus args, wall-clock timeout and CPU-limit seconds for the
-- supervisor, and the adapter's own outer bound (must exceed the
-- supervisor timeout).
data SupervisedRequest = SupervisedRequest
  { srSupervisor :: FilePath
  , srTool :: FilePath
  , srToolArgs :: [String]
  , srTimeoutSecs :: Double
  , srCpuSecs :: Double
  , srAdapterSecs :: Double
  }
  deriving (Eq, Show)

-- | Coded outcomes. 'ProcOk' is tool exit 0. 'ProcExit' is the tool's
-- own nonzero exit (including 127, which per the frozen header always
-- means the tool ran). 'ProcTimeout' is supervisor 124 or our own
-- deadline cancel. 'ProcKilled' is death by signal outside any
-- adapter cancel. 'ProcRefused' is every other failure: argv refusal,
-- supervisor 125\/126, launch failure, or an uncontained escalation.
data ProcOutcome
  = ProcOk
  | ProcExit Int
  | ProcTimeout
  | ProcKilled Int
  | ProcRefused String
  deriving (Eq, Show)

-- | Cap on the supervisor wall-clock timeout (1 hour).
maxTimeoutSecs :: Double
maxTimeoutSecs = 3600

-- | Cap on the supervisor CPU-limit seconds (24 hours; @0@ disables,
-- matching the frozen C @cpu_seconds > 0@ gate for @setrlimit@).
maxCpuSecs :: Double
maxCpuSecs = 86400

-- | Cap on the adapter's own outer bound (1 hour).
maxAdapterSecs :: Double
maxAdapterSecs = 3600

-- | Floor on the adapter bound: whole-second granularity keeps the
-- poll loop and the supervisor timeout-ms argv exact, so
-- sub-second outer bounds are refused.
minAdapterSecs :: Double
minAdapterSecs = 1

-- | Grace after the adapter's SIGTERM before SIGKILL escalation
-- (100 polls of 50ms).
cancelGraceSecs :: Double
cancelGraceSecs = 5

-- | Frozen exit vocabulary (supervisor.h, single definition).
supervisorExitTimeout :: Int
supervisorExitTimeout = 124

-- | Frozen exit vocabulary: cancelled (control-stdin EOF or
-- SIGTERM\/SIGINT to the supervisor).
supervisorExitCancelled :: Int
supervisorExitCancelled = 125

-- | Frozen exit vocabulary: supervisor-side failure, including the
-- @[0x52, 0x45]@ tool-exec-failure sequence.
supervisorExitError :: Int
supervisorExitError = 126

-- | Nonblocking waitpid poll slice (microseconds).
pollSliceMicros :: Int
pollSliceMicros = 50000

-- | SIGTERM-grace poll budget before SIGKILL escalation.
cancelGraceSlices :: Int
cancelGraceSlices = 100

-- | Post-SIGKILL reap budget (100 polls of 50ms). The escalation reap
-- is nonblocking and bounded like every other wait here; worst-case
-- wall time past the adapter deadline is 'cancelGraceSecs' plus this
-- bound (10s total).
reapBoundSlices :: Int
reapBoundSlices = 100

-- | Live\/reaped ownership of the direct supervisor pid. 'False' means
-- the numeric pid is still reserved for our unreaped child and may be
-- signalled; 'True' means we already reaped it, the number may since
-- identify an unrelated process, and it must NEVER be signalled
-- again. Only the supervising thread transitions it, and the
-- reap-observing poll marks it in the same masked step, so no async
-- exception can land between "reaped" and "recorded".
type Reaped = IORef Bool

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The argv builder used to materialize a seven-element prefix list
-- and then copy it with @(++)@ onto the tool arguments: one extra
-- spine copy plus the prefix list itself per invocation. The B3
-- shape below conses the fixed flags directly onto 'srToolArgs',
-- allocating one spine total with no intermediate. Same frozen argv,
-- element for element.
--
-- | Build exactly the frozen supervisor argv. 'Left' is the refusal
-- reason and spawns nothing.
-- See Note [B3 Prune Diag Perf].
buildSupervisorArgv :: SupervisedRequest -> Either String [String]
buildSupervisorArgv req = do
  sup <- checkAbsolute "supervisor" (srSupervisor req)
  tool <- checkAbsolute "tool" (srTool req)
  mapM_ checkCleanArg (srToolArgs req)
  timeoutMs <- checkTimeoutSecs (srTimeoutSecs req)
  cpuSecs <- checkCpuSecs (srCpuSecs req)
  checkAdapterSecs (srAdapterSecs req)
  return
    (sup : "--timeout-ms" : show timeoutMs : "--cpu-seconds" : show cpuSecs : "--" : tool : srToolArgs req)

-- | Absolute-path enforcement shared by supervisor and tool paths.
checkAbsolute :: String -> FilePath -> Either String FilePath
checkAbsolute role path = case path of
  ('/' : _) | '\0' `notElem` path -> Right path
  _ -> Left (refusalReason role path)

-- | Refusal wording for a rejected supervisor\/tool path.
refusalReason :: String -> FilePath -> String
refusalReason role path
  | null path =
      "proc-adapter refused: " ++ role ++ " path is empty; an absolute path is required"
  | '\0' `elem` path = "proc-adapter refused: " ++ role ++ " path contains NUL"
  | otherwise = "proc-adapter refused: relative " ++ role ++ " path: " ++ path

-- | Tool arguments may be anything except NUL (exec would fail).
checkCleanArg :: String -> Either String ()
checkCleanArg arg
  | '\0' `elem` arg = Left "proc-adapter refused: tool argument contains NUL"
  | otherwise = Right ()

-- | Finite 'Double' seconds.
isFiniteDouble :: Double -> Bool
isFiniteDouble x = not (isNaN x) && not (isInfinite x)

-- | Positive timeout seconds within cap, rendered as whole
-- milliseconds (@ceiling@: any positive input yields at least 1ms).
checkTimeoutSecs :: Double -> Either String Integer
checkTimeoutSecs t
  | not (isFiniteDouble t) =
      Left "proc-adapter refused: timeout seconds must be finite"
  | t <= 0 =
      Left ("proc-adapter refused: timeout seconds must be positive: " ++ show t)
  | t > maxTimeoutSecs =
      Left ("proc-adapter refused: timeout seconds over cap 3600: " ++ show t)
  | otherwise = Right (ceiling (t * 1000))

-- | Non-negative CPU seconds within cap, rendered whole (@floor@:
-- never grants more CPU than requested; @0@ disables the limit).
-- Positive subsecond values are REFUSED rather than floored to 0:
-- flooring them would silently disable a limit the caller asked for.
checkCpuSecs :: Double -> Either String Integer
checkCpuSecs c
  | not (isFiniteDouble c) =
      Left "proc-adapter refused: cpu seconds must be finite"
  | c < 0 =
      Left ("proc-adapter refused: cpu seconds must be non-negative: " ++ show c)
  | c > maxCpuSecs =
      Left ("proc-adapter refused: cpu seconds over cap 86400: " ++ show c)
  | c > 0 && c < 1 =
      Left ("proc-adapter refused: cpu seconds below 1s would silently disable the limit: " ++ show c)
  | otherwise = Right (floor c)

-- | Adapter bound within [@minAdapterSecs@, @maxAdapterSecs@].
-- Deliberately unordered against the supervisor timeout: a shorter
-- adapter bound is the adapter-cancel path, not an error.
checkAdapterSecs :: Double -> Either String ()
checkAdapterSecs adapterSecs
  | not (isFiniteDouble adapterSecs) =
      Left "proc-adapter refused: adapter bound seconds must be finite"
  | adapterSecs < minAdapterSecs =
      Left ("proc-adapter refused: adapter bound below 1s: " ++ show adapterSecs)
  | adapterSecs > maxAdapterSecs =
      Left ("proc-adapter refused: adapter bound over cap 3600: " ++ show adapterSecs)
  | otherwise = Right ()

-- | Pure map of a supervisor exit code onto outcomes, per the frozen
-- header. Note: 125 here means a cancel this adapter did NOT order
-- (ordered cancels are mapped to 'ProcTimeout' by 'mapStatus').
mapSupervisorExit :: ExitCode -> ProcOutcome
mapSupervisorExit ExitSuccess = ProcOk
mapSupervisorExit (ExitFailure n)
  | n == supervisorExitTimeout = ProcTimeout
  | n == supervisorExitCancelled =
      ProcRefused
        "supervisor cancelled (125): control-stdin EOF or SIGTERM/SIGINT to the supervisor"
  | n == supervisorExitError =
      ProcRefused
        "supervisor error (126): usage, launch, tool exec failure [0x52,0x45], protocol, drain or reap failure"
  | n < 0 || n > 255 =
      ProcRefused
        ("supervisor exit code out of range (tool exit codes are 0-255): " ++ show n)
  | otherwise = ProcExit n

-- | Signal number for 'ProcKilled'.
signalNumber :: Signal -> Int
signalNumber = fromIntegral

-- | Map a reaped supervisor status. The flag records whether the
-- adapter sent SIGTERM first (cancel path): only then is a 125 exit
-- our own deadline ('ProcTimeout'); signal deaths on the cancel path
-- are refusals because containment is unproven.
mapStatus :: Bool -> ProcessStatus -> ProcOutcome
mapStatus weSignalled status = case status of
  Exited code
    | weSignalled && code == ExitFailure supervisorExitCancelled -> ProcTimeout
    | otherwise -> mapSupervisorExit code
  Terminated sig _
    | weSignalled ->
        ProcRefused
          ( "adapter SIGTERM cancel: supervisor died by signal "
              ++ show (signalNumber sig)
              ++ "; group containment unproven"
          )
    | otherwise -> ProcKilled (signalNumber sig)
  Stopped sig ->
    ProcRefused
      ("supervisor unexpectedly stopped by signal " ++ show (signalNumber sig))

-- | Swallow cleanup-path failures: the outcome value is already
-- decided and must not be replaced by an exception.
ignoreIO :: IO () -> IO ()
ignoreIO act = catch act handleIgnored
  where
    handleIgnored :: SomeException -> IO ()
    handleIgnored _ = return ()

-- | Forked-child body: wire the control pipe read end to stdin and
-- exec the supervisor. (There is no timer disposition to reset: the
-- parent installs no process-global handler.) Note 'executeFile'
-- supplies @argv[0]@ (the command basename) itself, so the built
-- argv's head is dropped here; the builder output still carries the
-- full frozen argv. Any failure exits 126 immediately (launch failure
-- is a refusal, and 126 is the frozen supervisor\/launch error code).
supervisorChild :: FilePath -> [String] -> Fd -> Fd -> IO ()
supervisorChild sup argv pipeR pipeW = catch childBody childFailed
  where
    childBody :: IO ()
    childBody = do
      closeFd pipeW
      _ <- dupTo pipeR stdInput
      if pipeR == stdInput then return () else closeFd pipeR
      _ <- case argv of
        [] -> exitImmediately (ExitFailure supervisorExitError)
        (_ : rest) -> executeFile sup False rest Nothing
      exitImmediately (ExitFailure supervisorExitError)

    childFailed :: SomeException -> IO ()
    childFailed _ = exitImmediately (ExitFailure supervisorExitError)

-- | Render a reaped status for refusal text (the observed status is
-- preserved, never silently dropped).
showStatus :: ProcessStatus -> String
showStatus (Exited code) = "exited " ++ show code
showStatus (Terminated sig coreDumped) =
  "terminated by signal "
    ++ show (signalNumber sig)
    ++ (if coreDumped then " (core dumped)" else "")
showStatus (Stopped sig) = "stopped by signal " ++ show (signalNumber sig)

-- | Nonblocking reap poll that marks ownership synchronously under
-- 'mask_': observing @Just@ and recording the reap is one atomic
-- step against async exceptions, so cleanup after a post-reap
-- exception sees the flag and never signals the (possibly reused)
-- numeric pid.
pollReap :: Reaped -> ProcessID -> IO (Maybe ProcessStatus)
pollReap reaped pid = mask_ $ do
  mst <- getProcessStatus False False pid
  case mst of
    Just _ -> writeIORef reaped True >> return mst
    Nothing -> return Nothing

-- | Signal only while ownership is still live. The send result is
-- returned -- never thrown, never ignored; after a reap the pid is
-- never touched, with the reason given.
signalLive :: Reaped -> ProcessID -> Signal -> IO (Either String ())
signalLive reaped pid sig = mask_ $ do
  done <- readIORef reaped
  if done
    then
      return
        ( Left
            "not signalled: supervisor already reaped; numeric pid may be reused"
        )
    else do
      res <- try (signalProcess sig pid) :: IO (Either SomeException ())
      case res of
        Right () -> return (Right ())
        Left err -> return (Left ("signal send failed: " ++ show err))

-- | Bounded nonblocking reap: at most @n@ poll slices, never a
-- blocking waitpid, so cleanup cannot overshoot its bound.
boundedReap :: Reaped -> ProcessID -> Int -> IO (Maybe ProcessStatus)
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

-- | Map a reaped status on the adapter-cancel path. A 125 exit is our
-- own deadline ('ProcTimeout') ONLY when the SIGTERM send succeeded;
-- when the send failed the cancel is unproven and 125 stays a
-- refusal. Other send failures are preserved in refusal text.
mapCancelled :: Either String () -> ProcessStatus -> ProcOutcome
mapCancelled termRes st = case st of
  Exited code
    | code == ExitFailure supervisorExitCancelled -> case termRes of
        Right () -> ProcTimeout
        Left why ->
          ProcRefused
            ( "adapter cancel unproven (cancel SIGTERM "
                ++ why
                ++ "); supervisor exited 125 without an ordered cancel"
            )
    | otherwise -> mapSupervisorExit code
  _ -> case (mapStatus True st, termRes) of
    (ProcRefused s, Left why) ->
      ProcRefused (s ++ "; also, cancel SIGTERM " ++ why)
    (other, _) -> other

-- | Spawn an already-built supervisor argv with an outer bound in
-- seconds. Holds the supervisor control-stdin pipe open for the run,
-- polls against a per-invocation monotonic deadline, SIGTERMs (frozen
-- cancel) then conditionally SIGKILLs on expiry, and always reaps.
-- Acquisition runs under 'mask': ownership bookkeeping is allocated
-- BEFORE fork, the pipe is held by 'bracketOnError' (a fork failure
-- closes both ends), and owned-child cleanup is installed IMMEDIATELY
-- after fork with the parent-close INSIDE the emergency coverage.
-- Async abandonment at any point therefore kills (via the containing
-- cancel path, so the tool group is contained) and reaps at most the
-- still-owned child, closes both pipe ends, and converts the failure
-- to a 'ProcRefused' value.
runSupervisorArgv :: FilePath -> [String] -> Double -> IO ProcOutcome
runSupervisorArgv sup argv adapterSecs
  | not (isFiniteDouble adapterSecs) =
      return (ProcRefused "proc-adapter refused: adapter bound seconds must be finite")
  | adapterSecs < minAdapterSecs || adapterSecs > maxAdapterSecs =
      return
        ( ProcRefused
            ("proc-adapter refused: adapter bound outside [1,3600]s: " ++ show adapterSecs)
        )
  | otherwise = mask $ \restore -> do
      hFlush stdout
      hFlush stderr
      start <- getMonotonicTime
      let deadline = start + adapterSecs
      -- Ownership bookkeeping BEFORE fork: a throw from fork (or
      -- anything after) still finds a valid flag for the handler.
      reaped <- newIORef False
      let cleanupPipe (pipeR, pipeW) =
            ignoreIO (closeFd pipeR) >> ignoreIO (closeFd pipeW)
      bracketOnError createPipe cleanupPipe $ \(pipeR, pipeW) -> do
        pid <- forkProcess (supervisorChild sup argv pipeR pipeW)
        -- Owned-child cleanup installed IMMEDIATELY after fork (still
        -- masked, so no async gap): any later failure cancels/reaps at
        -- most this child. The parent-close sits INSIDE the emergency
        -- coverage, so its failure still cancels and reaps the child.
        let emergency :: IO ()
            emergency =
              catch
                (cancelSupervised pid reaped >> return ())
                (\(_ :: SomeException) -> return ())
            supervised :: IO ProcOutcome
            supervised =
              (closeFd pipeR >> restore (waitForSupervisor pid reaped deadline))
                `onException` emergency
        (supervised `finally` ignoreIO (closeFd pipeW))
          `catch` \(err :: SomeException) ->
            return
              ( ProcRefused
                  ( "adapter wait failed ("
                      ++ show err
                      ++ "); supervisor cancelled and reaped (best effort)"
                  )
              )
  where
    waitForSupervisor :: ProcessID -> Reaped -> Double -> IO ProcOutcome
    waitForSupervisor pid reaped deadline = do
      mst <- pollReap reaped pid
      case mst of
        Just st -> return (mapStatus False st)
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then cancelSupervised pid reaped
            else threadDelay pollSliceMicros >> waitForSupervisor pid reaped deadline

    cancelSupervised :: ProcessID -> Reaped -> IO ProcOutcome
    cancelSupervised pid reaped = do
      -- No diagnostic IO here: 'termRes' already travels in the
      -- outcome via 'mapCancelled'/'sendNotes'; blocking on an
      -- inherited stderr could stall a bounded cancel.
      termRes <- signalLive reaped pid sigTERM
      graceLoop pid reaped termRes cancelGraceSlices

    graceLoop :: ProcessID -> Reaped -> Either String () -> Int -> IO ProcOutcome
    graceLoop pid reaped termRes n = do
      mst <- pollReap reaped pid
      case mst of
        Just st -> return (mapCancelled termRes st)
        Nothing
          | n <= 0 -> escalateSupervised pid reaped termRes
          | otherwise -> threadDelay pollSliceMicros >> graceLoop pid reaped termRes (n - 1)

    -- | SIGKILL escalation is ALWAYS a refusal -- even if the
    -- supervisor is later observed exiting 0 -- because group
    -- containment is unproven once the supervisor itself is SIGKILLed.
    -- The observed status is preserved in the text.
    escalateSupervised :: ProcessID -> Reaped -> Either String () -> IO ProcOutcome
    escalateSupervised pid reaped termRes = do
      -- No diagnostic IO here: both send results travel in the outcome
      -- via 'sendNotes'; blocking on an inherited stderr could stall a
      -- bounded escalation.
      killRes <- signalLive reaped pid sigKILL
      mst <- boundedReap reaped pid reapBoundSlices
      case mst of
        Just st ->
          return
            ( ProcRefused
                ( "adapter deadline escalation: supervisor SIGKILLed (containment unproven); observed status "
                    ++ showStatus st
                    ++ "; escalation is always a refusal"
                    ++ sendNotes termRes killRes
                )
            )
        Nothing ->
          return
            ( ProcRefused
                ( "adapter deadline escalation: no status from supervisor within reap bound after SIGKILL"
                    ++ sendNotes termRes killRes
                )
            )

    sendNotes :: Either String () -> Either String () -> String
    sendNotes termRes killRes = termNote termRes ++ killNote killRes
      where
        termNote (Right ()) = ""
        termNote (Left why) = "; cancel SIGTERM " ++ why
        killNote (Right ()) = ""
        killNote (Left why) = "; escalation SIGKILL " ++ why

-- | Full request: validate (pure refusal, no spawn), pre-flight the
-- supervisor's executability, then spawn and supervise. Never throws:
-- every failure is a 'ProcRefused' value.
runSupervised :: SupervisedRequest -> IO ProcOutcome
runSupervised req = do
  guarded <- try runBody :: IO (Either SomeException ProcOutcome)
  case guarded of
    Left err ->
      return (ProcRefused ("adapter internal failure (no exception escapes): " ++ show err))
    Right outcome -> return outcome
  where
    runBody :: IO ProcOutcome
    runBody = case buildSupervisorArgv req of
      Left why -> return (ProcRefused why)
      Right argv -> do
        executable <- fileAccess (srSupervisor req) True False True
        if executable
          then runSupervisorArgv (srSupervisor req) argv (srAdapterSecs req)
          else return (ProcRefused ("supervisor not readable/executable: " ++ srSupervisor req))
