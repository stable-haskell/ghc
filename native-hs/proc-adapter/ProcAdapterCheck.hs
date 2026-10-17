-- SPDX-License-Identifier: Apache-2.0
-- | Bounded checks for 'ProcAdapter' (base + unix only).
--
-- Fixtures are owned executables created under /tmp at check time
-- (@exit-0@, @exit-3@, @sleep-30@); the supervisor binary under test
-- is built from the FROZEN @jvm/compiler/native/supervisor.c@ AS
-- COMMITTED:
--
-- @cc -O2 -std=c11 -Wall -Wextra -o /tmp/proc-adapter-fixtures/supervisor jvm/compiler/native/supervisor.c@
--
-- (pass its path as argv[1] to run elsewhere). No real compiler tool
-- is ever supervised, and nothing touches the network. Deps and
-- toolchain are exactly the ones recorded in 'ProcAdapter'.
module Main (main) where

import Control.Exception (SomeException, catch)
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
import System.Posix.Time (epochTime)
import System.Posix.Types (EpochTime, FileMode)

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
  setFileMode (dir ++ "/exit-0") fixtureMode
  setFileMode (dir ++ "/exit-3") fixtureMode
  setFileMode (dir ++ "/sleep-30") fixtureMode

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

  putStrLn "ALL PROC-ADAPTER CHECKS PASSED"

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
