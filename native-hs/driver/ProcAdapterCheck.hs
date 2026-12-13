-- SPDX-License-Identifier: Apache-2.0
-- | Bounded checks for 'ProcAdapter' (base + unix only).
--
-- Fixtures are owned executables created under /tmp at check time
-- (@exit-0@, @exit-3@, @sleep-30@, @ignore-term@); the supervisor binary under test
-- is built from the FROZEN @tools/supervisor/native/supervisor.c@ AS
-- COMMITTED:
--
-- @cc -O2 -std=c11 -Wall -Wextra -o /tmp/proc-adapter-fixtures/supervisor tools/supervisor/native/supervisor.c@
--
-- (pass its path as argv[1] to run elsewhere). No real compiler tool
-- is ever supervised, and nothing touches the network. Deps and
-- toolchain are exactly the ones recorded in 'ProcAdapter'.
module Main (main) where

import Control.Concurrent
  ( forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  , threadDelay
  )
import Control.Exception (SomeException, catch, mask, try)
import Data.List (isInfixOf)
import ProcAdapter
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.Posix.Directory (createDirectory)
import System.Posix.Files
  ( fileAccess
  , ownerExecuteMode
  , ownerReadMode
  , ownerWriteMode
  , setFileMode
  , unionFileModes
  )
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (..)
  , closeFd
  , defaultFileFlags
  , dupTo
  , openFd
  , stdOutput
  )
import System.Posix.Process
  ( ProcessStatus (..)
  , executeFile
  , exitImmediately
  , forkProcess
  , getProcessStatus
  )
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Time (epochTime)
import System.Timeout (timeout)
import System.Posix.Types (EpochTime, FileMode, ProcessID)

-- | Pinned invocation: @ghc --make -Wall@ with the toolchain recorded
-- in 'ProcAdapter'; base + unix only.

-- | Fixture mode 0700 without a numeric literal.
fixtureMode :: FileMode
fixtureMode = unionFileModes ownerReadMode (unionFileModes ownerWriteMode ownerExecuteMode)

-- | Best-effort setup step (e.g. mkdir over an existing dir).
tolerateIO :: IO () -> IO ()
tolerateIO act = catch act handleSetupFailure
  where
    handleSetupFailure :: SomeException -> IO ()
    handleSetupFailure _ = return ()

-- | Fail-fast check line.
check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

-- | True for 'Left'.
isRefusal :: Either String a -> Bool
isRefusal (Left _) = True
isRefusal _ = False

-- | Elapsed whole seconds between two 'epochTime' readings.
epochDiff :: EpochTime -> EpochTime -> Int
epochDiff now before = fromEnum (now - before)

-- | Write the owned fixture executables (absolute paths only).
writeFixtures :: FilePath -> IO ()
writeFixtures dir = do
  writeFile (dir ++ "/exit-0") "#!/bin/sh\nexit 0\n"
  writeFile (dir ++ "/exit-3") "#!/bin/sh\nexit 3\n"
  writeFile (dir ++ "/sleep-30") "#!/bin/sh\n/bin/sleep 30\n"
  writeFile (dir ++ "/ignore-term") "#!/bin/sh\ntrap '' TERM\nexec /bin/sleep 30\n"
  setFileMode (dir ++ "/exit-0") fixtureMode
  setFileMode (dir ++ "/exit-3") fixtureMode
  setFileMode (dir ++ "/sleep-30") fixtureMode
  setFileMode (dir ++ "/ignore-term") fixtureMode

-- | Base request; fields overridden per check.
baseReq :: FilePath -> FilePath -> SupervisedRequest
baseReq sup tool =
  SupervisedRequest
    { srSupervisor = sup
    , srTool = tool
    , srToolArgs = []
    , srTimeoutSecs = 30
    , srCpuSecs = 0
    , srAdapterSecs = 60
    }

main :: IO ()
main = do
  args <- getArgs
  let sup = case args of
        (s : _) -> s
        [] -> "/tmp/proc-adapter-fixtures/supervisor"
  let dir = "/tmp/proc-adapter-fixtures"
  tolerateIO (createDirectory dir fixtureMode)
  writeFixtures dir
  let exit0 = dir ++ "/exit-0"
  let exit3 = dir ++ "/exit-3"
  let sleep30 = dir ++ "/sleep-30"

  -- Pure argv shape: exactly the frozen form.
  check
    "argv-shape"
    ( buildSupervisorArgv (baseReq sup exit0)
        == Right [sup, "--timeout-ms", "30000", "--cpu-seconds", "0", "--", exit0]
    )
  check
    "argv-carries-tool-args"
    ( buildSupervisorArgv ((baseReq sup exit0) {srToolArgs = ["-O2", "--", "x"]})
        == Right [sup, "--timeout-ms", "30000", "--cpu-seconds", "0", "--", exit0, "-O2", "--", "x"]
    )
  check "relative-tool-refused" (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTool = "rel/tool"})))
  check "relative-supervisor-refused" (isRefusal (buildSupervisorArgv ((baseReq "rel/sup" exit0))))
  check "empty-tool-refused" (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTool = ""})))
  check
    "nan-timeout-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = 0 / 0})))
  check
    "infinite-timeout-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = 1 / 0})))
  check
    "negative-timeout-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = -1})))
  check
    "over-cap-timeout-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = 7200})))
  check
    "negative-cpu-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srCpuSecs = -1})))
  check
    "shorter-adapter-allowed-at-build"
    ( buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = 120, srAdapterSecs = 3})
        == Right [sup, "--timeout-ms", "120000", "--cpu-seconds", "0", "--", exit0]
    )
  check
    "subsecond-adapter-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srTimeoutSecs = 0.1, srAdapterSecs = 0.5})))

  -- Pure status mapping per the frozen exit vocabulary.
  check "map-ok" (mapSupervisorExit ExitSuccess == ProcOk)
  check "map-124-timeout" (mapSupervisorExit (ExitFailure 124) == ProcTimeout)
  check "map-127-is-tool-exit" (mapSupervisorExit (ExitFailure 127) == ProcExit 127)
  check "map-3-is-tool-exit" (mapSupervisorExit (ExitFailure 3) == ProcExit 3)
  check "map-126-refused" (mapSupervisorExit (ExitFailure 126) == ProcRefused expected126)
  check "map-125-refused" (mapSupervisorExit (ExitFailure 125) == ProcRefused expected125)

  -- Fixtures really are executable (else the live runs prove nothing).
  exe0 <- fileAccess exit0 True False True
  exe3 <- fileAccess exit3 True False True
  exeSleep <- fileAccess sleep30 True False True
  check "fixtures-executable" (exe0 && exe3 && exeSleep)

  -- Live runs through the real frozen supervisor.
  outcome0 <- runSupervised (baseReq sup exit0)
  check "live-exit-0-ok" (outcome0 == ProcOk)
  outcome3 <- runSupervised (baseReq sup exit3)
  check "live-exit-3" (outcome3 == ProcExit 3)
  outcomeMissing <- runSupervised (baseReq sup (dir ++ "/no-such-tool"))
  check "live-missing-tool-refused" (isProcRefused outcomeMissing)
  outcomeRel <- runSupervised (baseReq sup "rel/tool")
  check "live-relative-tool-refused" (isProcRefused outcomeRel)
  outcomeBadTimeout <- runSupervised ((baseReq sup exit0) {srTimeoutSecs = 0 / 0})
  check "live-bad-timeout-refused" (isProcRefused outcomeBadTimeout)

  -- Supervisor-timeout path: 30s sleeper under a 1s supervisor
  -- timeout must be killed and reaped (124 -> Timeout), returning in
  -- a fraction of the sleep.
  t0 <- epochTime
  outcomeSleep <- runSupervised ((baseReq sup sleep30) {srTimeoutSecs = 1})
  t1 <- epochTime
  check "live-sleep-past-deadline-timeout" (outcomeSleep == ProcTimeout)
  check "live-sleep-killed-and-reaped" (epochDiff t1 t0 < 25)

  -- Adapter-deadline path: supervisor bound (120s) far beyond the
  -- adapter bound (3s); the adapter SIGTERMs (frozen cancel, 125) and
  -- the sleeper group is contained by the supervisor, not orphaned.
  t2 <- epochTime
  outcomeCancel <-
    runSupervised ((baseReq sup sleep30) {srTimeoutSecs = 120, srAdapterSecs = 3})
  t3 <- epochTime
  check "live-adapter-deadline-timeout" (outcomeCancel == ProcTimeout)
  check "live-adapter-cancel-bounded" (epochDiff t3 t2 < 25)

  -- SIGKILL-escalation path: the "supervisor" ignores SIGTERM, so the
  -- adapter grace expires and escalates. Escalation is ALWAYS a
  -- refusal (containment unproven), the observed status is preserved
  -- in the text (send results travel in the outcome, never via
  -- blocking diagnostic IO), and the run stays bounded.
  let ignoreTerm = dir ++ "/ignore-term"
  exeIgn <- fileAccess ignoreTerm True False True
  check "ignore-term-fixture-executable" exeIgn
  tEsc0 <- epochTime
  outcomeEsc <-
    runSupervised ((baseReq ignoreTerm exit0) {srTimeoutSecs = 120, srAdapterSecs = 1})
  tEsc1 <- epochTime
  check "live-escalation-uncontained-refused" (isProcRefused outcomeEsc)
  check "live-escalation-bounded" (epochDiff tEsc1 tEsc0 < 25)

  -- Subsecond CPU limits are refused, never floored into disabling.
  check
    "fractional-cpu-refused"
    (isRefusal (buildSupervisorArgv ((baseReq sup exit0) {srCpuSecs = 0.5})))
  check
    "zero-cpu-allowed"
    ( buildSupervisorArgv ((baseReq sup exit0) {srCpuSecs = 0})
        == Right [sup, "--timeout-ms", "30000", "--cpu-seconds", "0", "--", exit0]
    )
  check
    "one-cpu-allowed"
    ( buildSupervisorArgv ((baseReq sup exit0) {srCpuSecs = 1})
        == Right [sup, "--timeout-ms", "30000", "--cpu-seconds", "1", "--", exit0]
    )

  -- Overlapping concurrent calls share no process-global timer: a
  -- slow run under its own deadline proceeds while a fast run
  -- completes, and both outcomes are exact.
  slowVar <- newEmptyMVar
  _ <- forkIO (runSupervised ((baseReq sup sleep30) {srTimeoutSecs = 120, srAdapterSecs = 3}) >>= putMVar slowVar)
  threadDelay 500000
  fastOutcome <- runSupervised (baseReq sup exit0)
  check "concurrent-fast-ok" (fastOutcome == ProcOk)
  t4 <- epochTime
  slowOutcome <- takeMVar slowVar
  t5 <- epochTime
  check "concurrent-slow-timeout" (slowOutcome == ProcTimeout)
  check "concurrent-slow-bounded" (epochDiff t5 t4 < 25)

  -- Async abandonment racing acquisition: the victim masks only the
  -- handshake and handler install, then runs restored, so the kill
  -- (sent right after the handshake) lands in pre-flight or
  -- pipe/fork/parent-close. Masking the prefix closes the delivery
  -- gap that an unmasked victim has between thread start and handler
  -- install (a kill landing there would kill the victim with no
  -- handler and wedge 'takeMVar' with 'BlockedIndefinitelyOnMVar',
  -- as observed once). Wherever the kill lands, the outcome is a
  -- refusal: our 'try' converts a pre-adapter kill, the adapter's own
  -- handlers convert any later one (cancelling/reaping at most the
  -- owned child via the masked bracket). Both takes are bounded: a
  -- timeout is a loud FAIL, never a hang or vacuous pass. This leg
  -- discriminates acquisition-window faults; the 1s leg below covers
  -- only steady-state abandonment mid-wait.
  raceVar <- newEmptyMVar
  startedVar <- newEmptyMVar
  racer <-
    forkIO
      ( mask $ \restore -> do
          putMVar startedVar ()
          r <-
            try (restore (runSupervised ((baseReq sup sleep30) {srTimeoutSecs = 120, srAdapterSecs = 60}))) ::
              IO (Either SomeException ProcOutcome)
          putMVar raceVar (either (const raceAbandoned) id r)
      )
  mstarted <- timeout 15000000 (takeMVar startedVar)
  case mstarted of
    Nothing -> do
      putStrLn "FAIL abandoned-during-acquisition-refused (victim never started)"
      exitFailure
    Just _ -> do
      killThread racer
      mraced <- timeout 30000000 (takeMVar raceVar)
      case mraced of
        Just raced -> check "abandoned-during-acquisition-refused" (isProcRefused raced)
        Nothing -> do
          putStrLn "FAIL abandoned-during-acquisition-refused (bounded take timed out)"
          exitFailure

  -- Async abandonment after fork: the abandoned call still cancels
  -- (SIGTERM containment, then reap), closes the control pipe, and
  -- converts to a refusal -- with no stray sleeper left behind.
  victimVar <- newEmptyMVar
  victim <-
    forkIO (runSupervised ((baseReq sup sleep30) {srTimeoutSecs = 120, srAdapterSecs = 60}) >>= putMVar victimVar)
  threadDelay 1000000
  killThread victim
  abandoned <- takeMVar victimVar
  check "abandoned-refused" (isProcRefused abandoned)
  threadDelay 1000000
  stray <- psSeesSleeper dir
  case stray of
    Nothing -> putStrLn "SKIP abandoned-no-stray-sleeper (ps probe unavailable or inconclusive here)"
    Just False -> putStrLn "PASS abandoned-no-stray-sleeper"
    Just True -> do
      putStrLn "FAIL abandoned-no-stray-sleeper"
      exitFailure

  putStrLn "ALL PROC-ADAPTER CHECKS PASSED"

-- | True when a @sleep-30@ fixture process is still visible via
-- @/bin/ps@; 'Nothing' when the probe itself cannot run (environment
-- lacks @/bin/ps@), in which case the caller skips instead of
-- claiming coverage.
psSeesSleeper :: FilePath -> IO (Maybe Bool)
psSeesSleeper dir = do
  psOk <- fileAccess "/bin/ps" True False True
  if not psOk
    then return Nothing
    else do
      let out = dir ++ "/ps-snapshot.txt"
      pid <- forkProcess (psChild out)
      pst <- boundedWait pid 100
      case pst of
        -- The probe itself must prove it ran (ps exit 0); any other
        -- end state (blocked exec, signal death, timeout) kills and
        -- reaps the OWNED probe child (never leaked, never left a
        -- zombie) and is a SKIP, never a vacuous PASS.
        Just (Exited ExitSuccess) -> do
          content <- catch (readFile out >>= \s -> length s `seq` return (Just s)) (\(_ :: SomeException) -> return Nothing)
          case content of
            Nothing -> return Nothing
            -- The fixture runs @/bin/sleep 30@ via @/bin/sh@: match
            -- the real exec'd command as well as the wrapper path.
            Just s -> return (Just (("sleep-30" `isInfixOf` s) || ("/bin/sleep 30" `isInfixOf` s)))
        -- Abnormal but already-reaped probe end: nothing to kill;
        -- SKIP without touching the (reused-number-risk) pid again.
        Just _ -> return Nothing
        -- Timeout: the owned probe child may still run: SIGKILL and
        -- reap it (never leaked, never a zombie), then SKIP.
        Nothing -> do
          catch (signalProcess sigKILL pid) (\(_ :: SomeException) -> return ())
          _ <- boundedWait pid 100
          return Nothing
  where
    psChild :: FilePath -> IO ()
    psChild out =
      catch
        ( do
            writeFile out ""
            fd <- openFd out WriteOnly (defaultFileFlags {trunc = True})
            _ <- dupTo fd stdOutput
            if fd == stdOutput then return () else closeFd fd
            _ <- executeFile "/bin/ps" False ["-ax", "-o", "command="] Nothing
            exitImmediately (ExitFailure 1)
        )
        (\(_ :: SomeException) -> exitImmediately (ExitFailure 1))
    boundedWait :: ProcessID -> Int -> IO (Maybe ProcessStatus)
    boundedWait pid n = do
      mst <- getProcessStatus False False pid
      case mst of
        Just _ -> return mst
        Nothing
          | n <= 0 -> return Nothing
          | otherwise -> threadDelay 50000 >> boundedWait pid (n - 1)

-- | Expected refusal strings (kept adjacent so wording drift fails).
expected126 :: String
expected126 =
  "supervisor error (126): usage, launch, tool exec failure [0x52,0x45], protocol, drain or reap failure"

-- | Expected refusal strings (kept adjacent so wording drift fails).
expected125 :: String
expected125 =
  "supervisor cancelled (125): control-stdin EOF or SIGTERM/SIGINT to the supervisor"

-- | True for 'ProcRefused'.
isProcRefused :: ProcOutcome -> Bool
isProcRefused (ProcRefused _) = True
isProcRefused _ = False

-- | Refusal recorded when abandonment lands before the adapter's own
-- handlers can observe it (no child can exist yet, so there is
-- nothing to cancel or reap).
raceAbandoned :: ProcOutcome
raceAbandoned =
  ProcRefused "adapter wait abandoned during acquisition (thread killed before supervise)"
