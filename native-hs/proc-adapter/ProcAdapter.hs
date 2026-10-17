-- SPDX-License-Identifier: Apache-2.0
-- | Native bounded-process adapter to the frozen C supervisor protocol.
--
-- Frozen seam (read-only, never edited by this slice):
-- @jvm/compiler/native/supervisor.h@ and the header comment of
-- @jvm/compiler/native/supervisor.c@ AS COMMITTED. The adapter builds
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
--   (@scheduleAlarm@-based deadline, @signalProcess@). The @process@
--   package is NOT used; there is no handwritten FFI.
-- * The supervisor's control stdin (fd 0) is a pipe whose write end
--   this adapter holds open for the whole run, so ambient stdin EOF
--   can never cause a spurious 125 cancel.
-- * Deadline path uses the FROZEN cancel semantics: SIGTERM to the
--   supervisor lets it group-kill and reap the tool (exit 125, mapped
--   to 'ProcTimeout' because the cause was our deadline). Only if the
--   supervisor ignores SIGTERM past a grace bound is SIGKILL
--   escalated, and that path reports 'ProcRefused' because the frozen
--   C header documents supervisor-SIGKILL as uncontained.
-- * Never a guessed PGID: only the direct supervisor pid is ever
--   signalled. Group containment is the supervisor's proven-pgid job,
--   never 'killpg' from here.
-- * Never-orphan: every path reaps the direct child (exit observed via
--   a reaping poll; deadline paths kill then blocking-reap). Every
--   failure is an explicit 'ProcRefused' value; no exception escapes
--   'runSupervised'.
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
import Control.Exception (SomeException, catch, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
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
  ( Handler (..)
  , Signal
  , installHandler
  , scheduleAlarm
  , sigALRM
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

-- | Floor on the adapter bound: 'scheduleAlarm' granularity is whole
-- seconds, so sub-second outer bounds are refused.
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

-- | Build exactly the frozen supervisor argv. 'Left' is the refusal
-- reason and spawns nothing.
buildSupervisorArgv :: SupervisedRequest -> Either String [String]
buildSupervisorArgv req = do
  sup <- checkAbsolute "supervisor" (srSupervisor req)
  tool <- checkAbsolute "tool" (srTool req)
  mapM_ checkCleanArg (srToolArgs req)
  timeoutMs <- checkTimeoutSecs (srTimeoutSecs req)
  cpuSecs <- checkCpuSecs (srCpuSecs req)
  checkAdapterSecs (srAdapterSecs req)
  return
    ([sup, "--timeout-ms", show timeoutMs, "--cpu-seconds", show cpuSecs, "--", tool]
      ++ srToolArgs req)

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
checkCpuSecs :: Double -> Either String Integer
checkCpuSecs c
  | not (isFiniteDouble c) =
      Left "proc-adapter refused: cpu seconds must be finite"
  | c < 0 =
      Left ("proc-adapter refused: cpu seconds must be non-negative: " ++ show c)
  | c > maxCpuSecs =
      Left ("proc-adapter refused: cpu seconds over cap 86400: " ++ show c)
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

-- | Forked-child body: reset the inherited SIGALRM disposition, wire
-- the control pipe read end to stdin, and exec the supervisor. Note
-- 'executeFile' supplies @argv[0]@ (the command basename) itself, so
-- the built argv's head is dropped here; the builder output still
-- carries the full frozen argv. Any failure exits 126 immediately
-- (launch failure is a refusal, and 126 is the frozen
-- supervisor\/launch error code).
supervisorChild :: FilePath -> [String] -> Fd -> Fd -> IO ()
supervisorChild sup argv pipeR pipeW = catch childBody childFailed
  where
    childBody :: IO ()
    childBody = do
      _ <- installHandler sigALRM Default Nothing
      closeFd pipeW
      _ <- dupTo pipeR stdInput
      if pipeR == stdInput then return () else closeFd pipeR
      case argv of
        [] -> exitImmediately (ExitFailure supervisorExitError)
        (_ : rest) -> executeFile sup False rest Nothing
      exitImmediately (ExitFailure supervisorExitError)

    childFailed :: SomeException -> IO ()
    childFailed _ = exitImmediately (ExitFailure supervisorExitError)

-- | Spawn an already-built supervisor argv with an outer bound in
-- seconds. Holds the supervisor control-stdin pipe open for the run,
-- polls with a 'scheduleAlarm' deadline, SIGTERMs (frozen cancel)
-- then conditionally SIGKILLs on expiry, and always reaps.
runSupervisorArgv :: FilePath -> [String] -> Double -> IO ProcOutcome
runSupervisorArgv sup argv adapterSecs
  | not (isFiniteDouble adapterSecs) =
      return (ProcRefused "proc-adapter refused: adapter bound seconds must be finite")
  | adapterSecs < minAdapterSecs || adapterSecs > maxAdapterSecs =
      return
        ( ProcRefused
            ("proc-adapter refused: adapter bound outside [1,3600]s: " ++ show adapterSecs)
        )
  | otherwise = do
      hFlush stdout
      hFlush stderr
      fired <- newIORef False
      oldHandler <- installHandler sigALRM (Catch (writeIORef fired True)) Nothing
      _ <- scheduleAlarm (max 1 (ceiling adapterSecs))
      (pipeR, pipeW) <- createPipe
      pid <- forkProcess (supervisorChild sup argv pipeR pipeW)
      closeFd pipeR
      guarded <- try (waitForSupervisor pid fired) :: IO (Either SomeException ProcOutcome)
      outcome <- case guarded of
        Right o -> return o
        Left _ -> do
          ignoreIO (signalProcess sigKILL pid)
          ignoreIO (reapOnce pid)
          return
            ( ProcRefused
                "adapter wait failed internally; supervisor SIGKILLed and reaped (best effort)"
            )
      ignoreIO (scheduleAlarm 0 >> return ())
      ignoreIO (installHandler sigALRM oldHandler Nothing >> return ())
      ignoreIO (closeFd pipeW)
      return outcome
  where
    reapOnce :: ProcessID -> IO ()
    reapOnce pid = do
      _ <- getProcessStatus True False pid
      return ()

    waitForSupervisor :: ProcessID -> IORef Bool -> IO ProcOutcome
    waitForSupervisor pid fired = do
      mst <- getProcessStatus False False pid
      case mst of
        Just st -> return (mapStatus False st)
        Nothing -> do
          expired <- readIORef fired
          if expired
            then cancelSupervised pid
            else threadDelay pollSliceMicros >> waitForSupervisor pid fired

    cancelSupervised :: ProcessID -> IO ProcOutcome
    cancelSupervised pid = do
      ignoreIO (signalProcess sigTERM pid)
      graceLoop pid cancelGraceSlices

    graceLoop :: ProcessID -> Int -> IO ProcOutcome
    graceLoop pid n = do
      mst <- getProcessStatus False False pid
      case mst of
        Just st -> return (mapStatus True st)
        Nothing
          | n <= 0 -> escalateSupervised pid
          | otherwise -> threadDelay pollSliceMicros >> graceLoop pid (n - 1)

    escalateSupervised :: ProcessID -> IO ProcOutcome
    escalateSupervised pid = do
      ignoreIO (signalProcess sigKILL pid)
      mst <- getProcessStatus True False pid
      case mst of
        Just (Exited code) -> return (mapSupervisorExit code)
        Just st -> return (mapStatus True st)
        Nothing ->
          return (ProcRefused "adapter deadline: no status from supervisor after SIGKILL reap")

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
