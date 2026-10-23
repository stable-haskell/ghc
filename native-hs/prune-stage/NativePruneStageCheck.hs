-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-plumbing checks for the additive native prune-stage route.
--
-- This fixture uses itself as a controlled fake Java tool and native planner,
-- launched through the real supervisor/capture path. It checks ordering,
-- exact argv, evidence retention and refusal boundaries only. It is not Java,
-- ZIP, semantic-pruning, oracle, or installed-compiler qualification.
--
-- Build with -threaded -Wall -Werror and the existing boot packages. Runtime
-- invocation is deliberately external and must provide an owned work root,
-- the bound C supervisor, a pinned PATH, and each exact read-only runtime
-- dependency needed by the test executable. Those are explicit command-line
-- bindings; this check never grants a whole tool directory. Execution is
-- UNRUN for this source delivery. The fixture digest provider returns fixed
-- caller-bound tokens; those tokens check receipt plumbing, not file hashing.
module Main (main) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception (IOException, bracket, onException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.List (intercalate, nub)
import DriverBinding (supervisorTerminal)
import Numeric (showHex)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import PruneStage
import ProcAdapter (ProcOutcome (..))
import StagePolicyIO (PolicyBind)
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..))
import System.Directory (canonicalizePath, createDirectory, doesPathExist, removeDirectoryRecursive)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath ((</>), isAbsolute, searchPathSeparator, takeDirectory)
import System.IO (hFlush, hPutStrLn, stderr)
import System.Posix.Files (createLink, setFileMode, setFileSize)
import Text.Read (readMaybe)

data Mode
  = Good | ExportNoise | PlannerExit | ApplyExit | BadStagedAttestation
  | ExportBoundInputAlias
  deriving (Eq, Read, Show)

data Fixture = Fixture
  { fxMode :: !Mode, fxOriginal :: !FilePath, fxStage :: !FilePath
  , fxExport :: !FilePath, fxPlan :: !FilePath, fxLog :: !FilePath
  , fxControl :: !FilePath, fxPlanner :: !FilePath, fxRuntimeInput :: !FilePath
  } deriving (Read, Show)

sourceSha, exportSha, planSha, stagedSha, helperSha :: String
sourceSha = replicate 64 'a'
exportSha = replicate 64 'b'
planSha = replicate 64 'c'
stagedSha = replicate 64 'd'
helperSha = replicate 64 'e'

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path = BS.writeFile path . Encoding.encodeUtf8 . Text.pack

jsonString :: String -> String
jsonString value = '"' : concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | ord c < 0x20 = "\\u" ++ replicate (4 - length hex) '0' ++ hex
             | otherwise = [c]
      where hex = let raw = showHex (ord c) ""
                  in replicate (max 0 (4 - length raw)) '0' ++ raw

attestation :: FilePath -> String -> String
attestation path sha = "{\"validated\":true,\"jar\":" ++ jsonString path
  ++ ",\"sha256\":" ++ jsonString sha ++ "}"

appendPhase :: Fixture -> String -> IO ()
appendPhase f name = appendFile (fxLog f) (name ++ "\n")

fakeTool :: [String] -> IO ()
fakeTool args = case args of
  "-Xmx1g" : "-XX:ActiveProcessorCount=4" : tmp : "-cp" : cp : rest -> do
    raw <- BS.readFile (takeWhile (/= searchPathSeparator) cp)
    config <- case readMaybe (Text.unpack (Encoding.decodeUtf8 raw)) of
      Nothing -> failFixture "invalid fixture configuration"
      Just value -> pure value
    unless (tmp == "-Djava.io.tmpdir=" ++ fxStage config)
      (failFixture "Java temporary directory changed")
    unless (cp == fxControl config) (failFixture "Java classpath/control binding changed")
    javaStep config rest
  -- GHC consumes +RTS/-RTS before getArgs; the stage receipt separately
  -- asserts those exact flags in the original helper argv.
  "--export" : exported : "--out" : plan : [] -> do
    config <- readFixtureFromArgs exported plan
    appendPhase config "planner"
    case fxMode config of
      PlannerExit -> hPutStrLn stderr "planned refusal" >> exitWith (ExitFailure 7)
      _ -> writeUtf8 plan "controlled native plan\n"
  _ -> failFixture "unexpected executable argv"

-- The export and plan paths share a parent; the configuration file is found
-- by the test process in phase logs rather than guessed from ambient cwd.
readFixtureFromArgs :: FilePath -> FilePath -> IO Fixture
readFixtureFromArgs exported plan = do
  let config = takeDirectory (takeDirectory exported) </> "fixture.config"
  raw <- BS.readFile config
  case readMaybe (Text.unpack (Encoding.decodeUtf8 raw)) of
    Just f | fxExport f == exported && fxPlan f == plan -> pure f
    _ -> failFixture "planner paths/configuration changed"

javaStep :: Fixture -> [String] -> IO ()
javaStep f rest = case rest of
  ["ghcjvm.rts.PrePruneValidate", "--jar", path]
    | path == fxOriginal f -> do
        appendPhase f "validate-original"
        putStrLn (attestation path sourceSha)
  ["ghcjvm.compiler.prune.MetadataArchive", "export", "--program", path,
    "--validated-sha256", sha, "--out", out]
    | path == fxOriginal f && sha == sourceSha && out == fxExport f -> do
        appendPhase f "export"
        case fxMode f of
          ExportNoise -> putStrLn "unexpected export output"
          ExportBoundInputAlias -> createLink (fxStage f </> ".bound-runtime-input") out
          _ -> writeUtf8 out "controlled metadata export\n"
  ["ghcjvm.compiler.prune.MetadataArchive", "apply", "--program", path,
    "--validated-sha256", sha, "--plan", plan, "--out", out]
    | path == fxOriginal f && sha == sourceSha && plan == fxPlan f
        && out == (fxStage f </> "pruned.jar") -> do
        appendPhase f "apply"
        case fxMode f of
          ApplyExit -> hPutStrLn stderr "apply refused" >> exitWith (ExitFailure 8)
          _ -> writeUtf8 out "controlled staged JAR\n"
  ["ghcjvm.rts.PrePruneValidate", "--jar", path]
    | path == (fxStage f </> "pruned.jar") -> do
        appendPhase f "validate-staged"
        putStrLn (attestation path (if fxMode f == BadStagedAttestation then sourceSha else stagedSha))
  _ -> failFixture "unexpected Java argv"

failFixture :: String -> IO a
failFixture why = hPutStrLn stderr why >> exitWith (ExitFailure 99)

check :: String -> Bool -> IO Int
check label ok = do
  if ok then putStrLn ("PASS " ++ label) else hPutStrLn stderr ("FAIL " ++ label)
  pure (if ok then 0 else 1)

-- Failure-only observations, emitted before the enclosing bracket removes the
-- fixture. Keep the actual reason first, not buried in a large derived Show.
-- No verdict, expected argv/digest, capture predicate or check count changes.
checkResult :: Either PruneFailure PrunedStage -> [String] -> String -> Bool -> IO Int
checkResult result phases label ok = do
  unless ok $ do
    diagnostic "check" label
    case result of
      Left failure -> case failure of
        PruneUsage why -> diagnostic "result" ("PruneUsage: " ++ why)
        PruneAttestation _ _ why -> diagnostic "result" ("PruneAttestation: " ++ why)
        PruneFilter _ _ _ _ why -> diagnostic "result" ("PruneFilter: " ++ why)
        PruneStagedDigest _ _ _ _ why -> diagnostic "result" ("PruneStagedDigest: " ++ why)
        PruneNative _ why -> diagnostic "result" ("PruneNative: " ++ why)
      Right got -> do
        diagnostic "result" "Right PrunedStage (success/evidence predicate did not match)"
        diagnostic "staged_jar" (show (psStagedJar got))
        diagnostic "success_digests" (show (psOriginalSha256 got, psPrunedSha256 got))
    diagnostic "actual_phases" (show phases)
    case result of
      Left (PruneNative evidence _) -> diagnosticEvidence evidence
      Right got -> case psNativeEvidence got of
        Just evidence -> diagnosticEvidence evidence
        Nothing -> do
          diagnostic "native_evidence" "Nothing"
          diagnosticStep "attestation" (psValidateArgv got)
            (psValidateActualArgv got) (Just (psAttestOutcome got))
          diagnosticStep "prune" (psPruneArgv got)
            (psPruneActualArgv got) (Just (psPruneOutcome got))
      Left (PruneAttestation argv outcome _) -> diagnosticStep "attestation" argv Nothing outcome
      Left (PruneFilter argv outcome pruneArgv pruneOutcome _) -> do
        diagnosticStep "attestation" argv Nothing (Just outcome)
        diagnosticStep "prune" pruneArgv Nothing pruneOutcome
      Left (PruneStagedDigest argv outcome pruneArgv pruneOutcome _) -> do
        diagnosticStep "attestation" argv Nothing (Just outcome)
        diagnosticStep "prune" pruneArgv Nothing (Just pruneOutcome)
      Left (PruneUsage _) -> pure ()
    hFlush stderr
  check label ok

-- Each field has an explicit rendered-character bound. The bounded prefix
-- carries an explicit truncation flag; bytes are shown escaped, never decoded
-- as terminal control sequences. These are captured child streams, not env.
diagnostic :: String -> String -> IO ()
diagnostic field value = do
  let prefix = take 8193 value
      truncated = length prefix > 8192
  hPutStrLn stderr ("DIAGNOSTIC " ++ field ++ " truncated=" ++ show truncated
    ++ " " ++ take 8192 prefix)

diagnosticEvidence :: NativePruneEvidence -> IO ()
diagnosticEvidence evidence = do
  diagnostic "observed_digests" (show
    (npePlanner evidence, npeExport evidence, npePlan evidence))
  let steps = npeSteps evidence
  diagnostic "steps_truncated" (show (length steps > 5))
  mapM_ (\step -> diagnosticStep (show (npsPhase step)) (npsArgv step)
    (npsActualArgv step) (npsOutcome step)) (take 5 steps)

diagnosticStep :: String -> [String] -> Maybe [String] -> Maybe CapturedOutcome -> IO ()
diagnosticStep phase argv actual outcome = do
  diagnostic "step" phase
  diagnostic "original_argv" (show argv)
  diagnostic "actual_argv" (show actual)
  case outcome of
    Nothing -> diagnostic "capture" "Nothing (no returned capture)"
    Just capturedOutcome -> do
      diagnostic "process_outcome" (show (coProc capturedOutcome))
      diagnosticStream "stdout" (coStdout capturedOutcome)
      diagnosticStream "stderr" (coStderr capturedOutcome)

diagnosticStream :: String -> Either CaptureFailure DrainOutcome -> IO ()
diagnosticStream name stream = do
  drained <- case stream of
    Right value -> diagnostic (name ++ "_capture") "Right" >> pure value
    Left failure -> do
      diagnostic (name ++ "_capture") ("Left: " ++ cfReason failure)
      pure (cfPartial failure)
  diagnostic (name ++ "_metadata") (show
    (doTotal drained, doDrained drained, doEOF drained,
     doCapped drained, doHitDrainBound drained))
  let bytes = doKept drained
  diagnostic (name ++ "_kept_bytes") (show (length bytes))
  diagnostic (name ++ "_bytes_truncated") (show (length bytes > 4096))
  diagnostic (name ++ "_bytes") (show (BS.pack (take 4096 bytes)))

clean :: CapturedOutcome -> Bool
clean c = all cleanDrain [coStdout c, coStderr c]
  where
    cleanDrain (Right b) = doEOF b && not (doCapped b) && not (doHitDrainBound b)
    cleanDrain _ = False

complete :: Maybe CapturedOutcome -> Bool
complete (Just c) = coProc c == ProcOk && clean c
complete Nothing = False

quiet :: Maybe CapturedOutcome -> Bool
quiet (Just c) = complete (Just c) && stdoutEmpty c && stderrToolIs c 0 ""
quiet Nothing = False

-- Seventeen pure controls for this fixture's raw-capture oracle. Together
-- with the original thirteen supervisor-backed cases this declares thirty
-- checks; the latter separately exercise the production stage path.
-- No stderr bytes are discarded: exact payload + one final, status-bound
-- supervisor record is required, including for explicit tool failures.
quietCaptureChecks :: IO Int
quietCaptureChecks = do
  quietFailures <- mapM one cases
  payloadFailures <- mapM payloadCase payloadCases
  pure (sum quietFailures + sum payloadFailures)
  where
    drained :: String -> DrainOutcome
    drained text = let bytes = BS.unpack (Encoding.encodeUtf8 (Text.pack text))
      in DrainOutcome bytes (length bytes) False 0 True False
    outcome code out err = CapturedOutcome code (Right (drained out)) (Right (drained err))
    good = outcome ProcOk "" supervisorTerminal
    changedErr change = good {coStderr = Right (change (drained supervisorTerminal))}
    cases =
      [ ("quiet capture accepts exact supervisor success record", True, good)
      , ("quiet capture refuses missing record", False, outcome ProcOk "" "")
      , ("quiet capture refuses duplicate record", False,
          outcome ProcOk "" (supervisorTerminal ++ supervisorTerminal))
      , ("quiet capture refuses wrong terminal status", False,
          outcome ProcOk "" (terminalFor 7))
      , ("quiet capture refuses malformed record", False,
          outcome ProcOk "" "supervisor: tool-terminal si_code si_status 1 zero\n")
      , ("quiet capture refuses tool stderr before record", False,
          outcome ProcOk "" ("unexpected tool stderr\n" ++ supervisorTerminal))
      , ("quiet capture refuses noise after record", False,
          outcome ProcOk "" (supervisorTerminal ++ "unexpected tail\n"))
      , ("quiet capture refuses nonempty stdout", False,
          outcome ProcOk "unexpected stdout\n" supervisorTerminal)
      , ("quiet capture refuses process/status mismatch", False,
          outcome (ProcExit 7) "" supervisorTerminal)
      , ("quiet capture refuses capped stderr", False,
          changedErr (\value -> value {doCapped = True}))
      , ("quiet capture refuses stderr without EOF", False,
          changedErr (\value -> value {doEOF = False}))
      , ("quiet capture refuses stderr drain-bound hit", False,
          changedErr (\value -> value {doHitDrainBound = True}))
      , ("quiet capture refuses failed stderr capture", False,
          good {coStderr = Left (CaptureFailure (drained supervisorTerminal) "controlled capture refusal")})
      ]
    payloadCases =
      [ ("tool exit 7 retains payload and exact final record", True,
          outcome (ProcExit 7) "" ("planned refusal\n" ++ terminalFor 7), 7, "planned refusal\n")
      , ("tool exit 8 retains payload and exact final record", True,
          outcome (ProcExit 8) "" ("apply refused\n" ++ terminalFor 8), 8, "apply refused\n")
      , ("tool failure refuses wrong final status", False,
          outcome (ProcExit 7) "" ("planned refusal\n" ++ terminalFor 8), 7, "planned refusal\n")
      , ("tool failure refuses duplicate final record", False,
          outcome (ProcExit 8) "" ("apply refused\n" ++ terminalFor 8 ++ terminalFor 8), 8, "apply refused\n")
      ]
    one (label, expected, observed) =
      checked label (quiet (Just observed) == expected) observed
    payloadCase (label, expected, observed, status, payload) =
      checked label (stderrToolIs observed status payload == expected) observed
    checked label ok observed = do
      unless ok $ do
        diagnostic "pure_capture_case" label
        diagnostic "process_outcome" (show (coProc observed))
        diagnosticStream "stdout" (coStdout observed)
        diagnosticStream "stderr" (coStderr observed)
        hFlush stderr
      check label ok

captured :: Maybe CapturedOutcome -> Bool
captured (Just c) = all drainComplete [coStdout c, coStderr c]
  where
    drainComplete (Right drained) = doEOF drained && not (doCapped drained) && not (doHitDrainBound drained)
    drainComplete _ = False
captured Nothing = False

doKeptOutcome :: CapturedOutcome -> Maybe BS.ByteString
doKeptOutcome outcome = case coStdout outcome of
  Right drained | doEOF drained && not (doCapped drained) && not (doHitDrainBound drained) ->
    Just (BS.pack (doKept drained))
  _ -> Nothing

expectedJavaCommon :: PruneRequest -> FilePath -> [String]
expectedJavaCommon req stage =
  [ptJava (prTools req), "-Xmx1g", "-XX:ActiveProcessorCount=4",
   "-Djava.io.tmpdir=" ++ stage, "-cp",
   intercalate [searchPathSeparator] (ptClasspath (prTools req))]

makeCase :: FilePath -> FilePath -> [FilePath] -> String -> FilePath -> String -> Mode
  -> IO (PruneRequest, PolicyBind, Fixture)
makeCase root supervisor externalReads pathVar self name mode = do
  let dir = root </> name
      stage = dir </> "stage"
      original = dir </> "original.jar"
      staged = stage </> "pruned.jar"
      planner = dir </> "native-planner"
      control = dir </> "fixture.config"
      runtimeInput = dir </> "bound-runtime-input.bin"
  createDirectory dir
  setFileMode dir 0o700
  createDirectory stage
  setFileMode stage 0o700
  writeUtf8 original "source input\n"
  when (mode == ExportBoundInputAlias) $ do
    writeUtf8 runtimeInput "preserve bound runtime input\n"
    -- Prepare the alias before sandbox entry: the child links only within
    -- its writable stage, while the original remains independently read-bound.
    createLink runtimeInput (stage </> ".bound-runtime-input")
  createLink self planner
  source <- canonicalizePath original
  stageAbs <- canonicalizePath stage
  java <- canonicalizePath self
  plannerAbs <- canonicalizePath planner
  let f = Fixture mode source stageAbs (stageAbs </> "metadata-export.json")
        (stageAbs </> "metadata-plan.json") (stageAbs </> "phases.log")
        control plannerAbs runtimeInput
  writeUtf8 control (show f)
  let provider path
        | path == source = pure (Right sourceSha)
        | path == plannerAbs = pure (Right helperSha)
        | path == fxExport f = pure (Right exportSha)
        | path == fxPlan f = pure (Right planSha)
        | path == staged = pure (Right stagedSha)
        | otherwise = pure (Left ("unexpected digest request: " ++ path))
      req = PruneRequest
        { prTools = PruneTools java [control]
        , prSupervisor = supervisor, prAssembledJar = source, prStageDir = stageAbs
        , prTimeoutSecs = 60, prCpuSecs = 60, prAdapterSecs = 80
        , prCaps = CaptureCaps 4096 4096 8192 8192, prDigest = provider }
      caseReads = if mode == ExportBoundInputAlias then [runtimeInput] else []
      boundReads = nub ([java, plannerAbs, supervisor, source, control] ++ externalReads ++ caseReads)
  pure (req, Just (Right (boundReads, pathVar)), f)

readPhases :: Fixture -> IO [String]
readPhases f = do
  exists <- doesPathExist (fxLog f)
  if exists then lines <$> readFile (fxLog f) else pure []

runChecks :: FilePath -> FilePath -> [FilePath] -> String -> FilePath -> IO Int
runChecks root supervisor externalReads pathVar self = do
  protocol <- quietCaptureChecks
  positives <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "positive" Good
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind req
    phases <- readPhases f
    let expected = ["validate-original", "export", "planner", "apply", "validate-staged"]
        expectedArgvs = expectedNativeArgvs req f
        valid = case result of
          Right got -> psOriginalSha256 got == sourceSha && psPrunedSha256 got == stagedSha
            && maybe False (evidenceMatches f expectedArgvs) (psNativeEvidence got)
          Left _ -> False
    ok <- checkResult result phases "five-stage order, argv, complete captures and bound digests" (valid && phases == expected)
    pure ok
  failures <- sequence
    [ failureCase "export-noise-stops-before-planner" ExportNoise 2
    , failureCase "planner-exit-stops-before-apply" PlannerExit 3
    , failureCase "apply-exit-stops-before-postvalidation" ApplyExit 4
    , failureCase "staged-attestation-mismatch-is-final-phase-refusal" BadStagedAttestation 5
    ]
  boundAlias <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self
      "bound-runtime-output-alias" ExportBoundInputAlias
    before <- BS.readFile (fxRuntimeInput f)
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind req
    phases <- readPhases f
    after <- BS.readFile (fxRuntimeInput f)
    let expected = take 2 (expectedNativeArgvs req f)
        independentBinding = case bind of
          Just (Right (boundReads, _)) -> fxRuntimeInput f `elem` boundReads
            && fxRuntimeInput f `notElem`
              ([fxOriginal f, fxPlanner f, prSupervisor req, ptJava (prTools req)]
                ++ ptClasspath (prTools req))
          _ -> False
        refusedByAliasGuard = case result of
          Left (PruneNative ev why) -> why == "native prune output aliases another artifact"
            && failureEvidence f ExportBoundInputAlias expected ev
          _ -> False
    checkResult result phases "export hardlink to bound runtime input refuses before planner and digest"
      (independentBinding && refusedByAliasGuard
        && phases == ["validate-original", "export"] && before == after)
  missingTool <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "missing-helper-binding" Good
    let badBind = case bind of
          Just (Right (boundReads, boundPath)) ->
            Just (Right (filter (/= fxPlanner f) boundReads, boundPath))
          other -> other
    result <- runPruneStageWithNativePlanner (fxPlanner f) badBind req
    phases <- readPhases f
    checkResult result phases "unbound planner refuses before original validation" (isLeft result && null phases)
  noPolicy <- do
    (req, _, f) <- makeCase root supervisor externalReads pathVar self "no-policy" Good
    result <- runPruneStageWithNativePlanner (fxPlanner f) Nothing req
    phases <- readPhases f
    checkResult result phases "missing staged policy refuses before initial validator" (isLeft result && null phases)
  collision <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "existing-staged-leaf" Good
    let output = fxStage f </> "pruned.jar"
    writeUtf8 output "preserve existing output\n"
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind req
    phases <- readPhases f
    kept <- BS.readFile output
    checkResult result phases "existing staged output refuses before child and is preserved"
      (isLeft result && null phases && kept == Encoding.encodeUtf8 (Text.pack "preserve existing output\n"))
  alias <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "original-output-alias" Good
    let output = fxStage f </> "pruned.jar"
    createLink (fxOriginal f) output
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind
      (req {prAssembledJar = output})
    phases <- readPhases f
    checkResult result phases "original/staged path alias refuses before initial validator" (isLeft result && null phases)
  oversized <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "oversized-original" Good
    setFileSize (fxOriginal f) (128 * 1024 * 1024 + 1)
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind req
    phases <- readPhases f
    checkResult result phases "oversized source refuses before initial validator" (isLeft result && null phases)
  deadline <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "insufficient-budget" Good
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind
      (req {prTimeoutSecs = 17, prAdapterSecs = 17.5})
    phases <- readPhases f
    checkResult result phases "insufficient operation floor refuses before child" (isLeft result && null phases)
  aggregate <- do
    (req, bind, f) <- makeCase root supervisor externalReads pathVar self "aggregate-capture-bound" Good
    let firstBytes = BS.length (Encoding.encodeUtf8 (Text.pack (attestation (fxOriginal f) sourceSha ++ "\n")))
        lastBytes = BS.length (Encoding.encodeUtf8 (Text.pack (attestation (fxStage f </> "pruned.jar") stagedSha ++ "\n")))
        aggregateCap = firstBytes + lastBytes - 1
        caps = (prCaps req) {capStdout = aggregateCap}
    result <- runPruneStageWithNativePlanner (fxPlanner f) bind (req {prCaps = caps})
    phases <- readPhases f
    let retainedCapFailure = case result of
          Left (PruneNative ev _) -> case reverse (npeSteps ev) of
            step : _ -> case npsOutcome step of
              Just outcome -> capped (coStdout outcome)
              Nothing -> False
            [] -> False
          _ -> False
    checkResult result phases "capture cap applies across the whole five-stage sequence"
      (retainedCapFailure && length phases == 5)
  pure (protocol + sum (positives : failures) + boundAlias + missingTool + noPolicy + collision + alias
        + oversized + deadline + aggregate)
  where
    evidenceMatches f expectedArgvs evidence =
      npePlanner evidence == Just (fxPlanner f, helperSha)
        && npeExport evidence == Just (fxExport f, exportSha)
        && npePlan evidence == Just (fxPlan f, planSha)
        && case npeSteps evidence of
          [original, exported, planned, applied, stagedValidation] ->
            map npsPhase [original, exported, planned, applied, stagedValidation]
                == [NativeOriginalValidation, NativeExport, NativePlanning, NativeApply, NativeStagedValidation]
              && map npsArgv [original, exported, planned, applied, stagedValidation] == expectedArgvs
              && all (\step -> maybe False (wrappedAs (npsArgv step)) (npsActualArgv step))
                   [original, exported, planned, applied, stagedValidation]
              && all (complete . npsOutcome) [original, exported, planned, applied, stagedValidation]
              && all (quiet . npsOutcome) [exported, planned, applied]
              && doKeptOutcomeFor original == Just (Encoding.encodeUtf8
                   (Text.pack (attestation (fxOriginal f) sourceSha ++ "\n")))
              && doKeptOutcomeFor stagedValidation == Just (Encoding.encodeUtf8
                   (Text.pack (attestation (fxStage f </> "pruned.jar") stagedSha ++ "\n")))
          _ -> False
    doKeptOutcomeFor step = case npsOutcome step of
      Just outcome -> doKeptOutcome outcome
      Nothing -> Nothing
    wrappedAs original actual = take 2 actual == ["/usr/bin/env", "-i"]
      && "/usr/bin/sandbox-exec" `elem` actual && endsWith original actual
    failureCase label mode reached = do
      (req, bind, f) <- makeCase root supervisor externalReads pathVar self (filterName label) mode
      result <- runPruneStageWithNativePlanner (fxPlanner f) bind req
      phases <- readPhases f
      let expected = take reached (expectedNativeArgvs req f)
          failureLooksRight = case result of
            Left (PruneNative ev _) -> failureEvidence f mode expected ev
            _ -> False
          expectedPrefix = take reached ["validate-original", "export", "planner", "apply", "validate-staged"]
      checkResult result phases label (failureLooksRight && phases == expectedPrefix)
    failureEvidence f mode expected ev =
      case npeSteps ev of
        [] -> False
        steps ->
          map npsArgv steps == expected
            && all (\step -> maybe False (wrappedAs (npsArgv step)) (npsActualArgv step)) steps
            && all (captured . npsOutcome) steps
            && npePlanner ev == Just (fxPlanner f, helperSha)
            && priorDigests f mode ev
            && phaseEvidence f mode steps
    priorDigests f mode ev = case mode of
      ExportNoise -> npeExport ev == Nothing && npePlan ev == Nothing
      PlannerExit -> npeExport ev == Just (fxExport f, exportSha) && npePlan ev == Nothing
      ApplyExit -> npeExport ev == Just (fxExport f, exportSha)
        && npePlan ev == Just (fxPlan f, planSha)
      BadStagedAttestation -> npeExport ev == Just (fxExport f, exportSha)
        && npePlan ev == Just (fxPlan f, planSha)
      ExportBoundInputAlias -> npeExport ev == Nothing && npePlan ev == Nothing
      Good -> False
    phaseEvidence f mode steps = case (mode, steps) of
      (ExportNoise, [original, exported]) -> validOriginal f original
        && failureOutcome f mode (npsOutcome exported)
      (PlannerExit, [original, exported, planned]) -> validOriginal f original
        && quiet (npsOutcome exported) && failureOutcome f mode (npsOutcome planned)
      (ApplyExit, [original, exported, planned, applied]) -> validOriginal f original
        && quiet (npsOutcome exported) && quiet (npsOutcome planned)
        && failureOutcome f mode (npsOutcome applied)
      (BadStagedAttestation, [original, exported, planned, applied, stagedValidation]) ->
        validOriginal f original && quiet (npsOutcome exported) && quiet (npsOutcome planned)
        && quiet (npsOutcome applied) && failureOutcome f mode (npsOutcome stagedValidation)
      (ExportBoundInputAlias, [original, exported]) -> validOriginal f original
        && failureOutcome f mode (npsOutcome exported)
      _ -> False
    validOriginal f step = complete (npsOutcome step)
      && case npsOutcome step of
        Just c -> stdoutIs c (attestation (fxOriginal f) sourceSha ++ "\n") && stderrToolIs c 0 ""
        Nothing -> False
    failureOutcome f mode maybeOutcome = case (mode, maybeOutcome) of
      (ExportNoise, Just c) -> coProc c == ProcOk && stdoutIs c "unexpected export output\n" && stderrToolIs c 0 ""
      (PlannerExit, Just c) -> coProc c == ProcExit 7
        && stdoutEmpty c && stderrToolIs c 7 "planned refusal\n"
      (ApplyExit, Just c) -> coProc c == ProcExit 8
        && stdoutEmpty c && stderrToolIs c 8 "apply refused\n"
      (BadStagedAttestation, Just c) -> coProc c == ProcOk
        && stdoutIs c (attestation (fxStage f </> "pruned.jar") sourceSha ++ "\n")
        && stderrToolIs c 0 ""
      (ExportBoundInputAlias, Just c) -> coProc c == ProcOk
        && stdoutEmpty c && stderrToolIs c 0 ""
      _ -> False
    filterName = map (\c -> if c == ' ' then '-' else c)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

endsWith :: Eq a => [a] -> [a] -> Bool
endsWith suffix whole = reverse suffix `prefixOf` reverse whole
  where prefixOf [] _ = True
        prefixOf _ [] = False
        prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys

expectedNativeArgvs :: PruneRequest -> Fixture -> [[String]]
expectedNativeArgvs req f =
  let common = expectedJavaCommon req (fxStage f)
      staged = fxStage f </> "pruned.jar"
  in [ common ++ ["ghcjvm.rts.PrePruneValidate", "--jar", fxOriginal f]
     , common ++ ["ghcjvm.compiler.prune.MetadataArchive", "export", "--program", fxOriginal f,
         "--validated-sha256", sourceSha, "--out", fxExport f]
     , [fxPlanner f, "+RTS", "-M384m", "-N1", "-RTS", "--export", fxExport f, "--out", fxPlan f]
     , common ++ ["ghcjvm.compiler.prune.MetadataArchive", "apply", "--program", fxOriginal f,
         "--validated-sha256", sourceSha, "--plan", fxPlan f, "--out", staged]
     , common ++ ["ghcjvm.rts.PrePruneValidate", "--jar", staged]
     ]

capped :: Either CaptureFailure DrainOutcome -> Bool
capped (Left failure) = doCapped (cfPartial failure)
capped (Right drained) = doCapped drained

stdoutIs :: CapturedOutcome -> String -> Bool
stdoutIs outcome expected = doKeptOutcome outcome == Just (Encoding.encodeUtf8 (Text.pack expected))

stderrIs :: CapturedOutcome -> String -> Bool
stderrIs outcome expected = case coStderr outcome of
  Right drained | doEOF drained && not (doCapped drained) && not (doHitDrainBound drained) ->
    BS.pack (doKept drained) == Encoding.encodeUtf8 (Text.pack expected)
  _ -> False

terminalFor :: Int -> String
terminalFor 0 = supervisorTerminal
terminalFor status = "supervisor: tool-terminal si_code si_status 1 " ++ show status ++ "\n"

stderrToolIs :: CapturedOutcome -> Int -> String -> Bool
stderrToolIs outcome status payload =
  coProc outcome == (if status == 0 then ProcOk else ProcExit status)
    && stderrIs outcome (payload ++ terminalFor status)

stdoutEmpty :: CapturedOutcome -> Bool
stdoutEmpty outcome = case coStdout outcome of
  Right drained -> doEOF drained && not (doCapped drained) && not (doHitDrainBound drained)
    && null (doKept drained)
  _ -> False

main :: IO ()
main = do
  args <- getArgs
  case args of
    "-Xmx1g" : _ -> fakeTool args
    "--export" : _ -> fakeTool args
    "--supervisor" : supervisor : "--work" : work : "--path-var" : pathVar : bindings
      | all isAbsolute [supervisor, work] && not (null pathVar) -> case readBindings bindings of
          Just externalReads -> do
            self <- getExecutablePath >>= canonicalizePath
            result <- try (bracket (do
                createDirectory work
                (setFileMode work 0o700 >> canonicalizePath work)
                  `onException` removeDirectoryRecursive work)
              removeDirectoryRecursive (\root -> runChecks root supervisor externalReads pathVar self))
              :: IO (Either IOException Int)
            case result of
              Left err -> hPutStrLn stderr ("setup/cleanup failed: " ++ show err) >> exitFailure
              Right failures -> when (failures /= 0) exitFailure
          Nothing -> usage
    _ -> usage
  where
    readBindings [] = Just []
    readBindings ("--read" : path : rest)
      | isAbsolute path = (path :) <$> readBindings rest
    readBindings _ = Nothing
    usage = do
      hPutStrLn stderr "usage: NativePruneStageCheck --supervisor ABSOLUTE --work ABSENT_OWNED_DIR --path-var PINNED_PATH [--read ABSOLUTE_RUNTIME_FILE ...]"
      exitWith (ExitFailure 2)
