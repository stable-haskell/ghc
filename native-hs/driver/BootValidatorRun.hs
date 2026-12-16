-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Supervised all-boot-Java validation consumer (CURRENT INTERMEDIATE).
--
-- This is the CURRENT-profile intermediate route for boot documents the
-- native 1MiB envelope cannot read: one supervised ValidatorCli invocation
-- over private immutable snapshots, with launch preflight and contract
-- pinning before validation and exact ordered coverage after. Native
-- in-envelope verdicts stay authoritative: this consumer never runs after
-- a native failure to make it pass, and native 'Fail'/'Uncovered' never
-- reach it as inputs. Goal29 native-equivalent validation and Goal30 stay
-- UNSATISFIED; this helper is not final completion and claims no verdict
-- parity.
--
-- Caller prerequisites: the exact R5-built validator/compiler artifacts
-- bound by path (installed resource-relative libexec/ghc-jvm/jvm/*.jar,
-- never historical tmp), the supervisor binary, a same-envelope-or-tighter
-- Java deadline below the supervisor timeout, bounded capture caps, an
-- owned empty 0700 staging directory for snapshots, the ordered document
-- list with expected SHA-256 hex, and a digest provider over snapshot
-- paths. The tool reads exactly the private snapshot paths; snapshots are
-- content-verified copies (never symlinks), digested before the run
-- against the index expectation and re-digested after EVERY completed
-- invocation, then removed. No receipt is minted, migrated or spoofed.
-- The executor inherits nothing sensitive: the tool runs under
-- /usr/bin/env -i with an explicit LC_ALL=C and caller PATH only.
--
-- Source status only: the opt-in 'runSourceToJarBootJava' entry calls
-- this consumer (UNRUN, uncompiled by any strict window so far), while
-- the normal installed CLI does not wire it yet -- so this module
-- claims nothing about production connection, and the read-only-child
-- point is NOT fixed here. The 0500 stage lock around every invocation
-- (0400 snapshots inside) is a tripwire only: a same-uid child can
-- chmod both back as owner, so modes prove nothing about what a child
-- could do. Pre/post digests are tamper-evidence over a cooperative
-- tool, not an immutability proof. When the caller binds 'riPolicyDir',
-- both the version pin and the validation run execute under the exact
-- fixed deny-write/no-network sandbox with the policy staged outside
-- the snapshot stage; attempted-child-write controls are still owed to
-- the bounded caller integration before any production use. Execution
-- is UNRUN and no Java positive is claimed.
--
-- Closure needs base + directory + filepath + unix (same consumer set
-- as native-jar-check-build); this module is NOT in the base-only
-- validator-CLI contract check closure. Execution is UNRUN.
module BootValidatorRun
  ( RunInput (..)
  , RunRefusal (..)
  , runBootValidation
  , runBootValidationTimed
  , applyPostEvidence
  , decodeUtf8
  , exactOutputLines
  , interpretValidation
  , interpretVersion
  , restoreSnapshotPaths
  , requireStream
  , refusalDiagnostic
  , sandboxPlan
  , sandboxedArgv
  , supervisorAdapterSecs
  ) where

import BootValidatorCli (CliContract (..), DocVerdict (..), ExitMeaning (..), aggregateResults, deadlineFits, firstRefusalRow, parseResultLine, parseVersionLine)
import BootValidatorLaunch (LaunchSpec (..), buildLaunchArgv, buildVersionArgv, validateLaunchSpec)
import BootValidatorPolicyFile (withValidatorPolicyFile)
import BootValidatorSandbox (wrapValidatorArgv)
import BootValidatorSnapshot (SnapshotRefusal (..), cleanupSnapshots, lockStageForChild, restoreStageWritable, snapshotDocumentsTimed)
import BootPhaseTiming (withBootCleanup, withUntimedFallback)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception (IOException, catch, finally, mask, onException)
import Data.Char (chr, isControl, ord)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, sortOn)
import Data.Word (Word8)
import Numeric (showHex)
import PipelineTiming
  (Phase (BootJavaCleanup, BootValidatorSnapshot, BootValidatorValidationTool, BootValidatorVersionTool), Timing, noTiming, withPhase)
import System.FilePath (normalise, splitDirectories)
import System.Info (os)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..), cancelGraceSecs, maxAdapterSecs, minAdapterSecs)
import SupervisedCapture (CaptureCaps, CapturedOutcome (..), runCapturedTimed)

-- | Everything the run needs, all caller-bound. No paths, versions, hashes
-- or budgets are invented here.
data RunInput = RunInput
  { riLaunch :: !LaunchSpec
  , riContract :: !CliContract
  , riSupervisor :: !FilePath
  , riEnvTool :: !FilePath
  , riPathVar :: !String
  , riTimeoutSecs :: !Double
  , riCpuSecs :: !Double
  , riAdapterSecs :: !Double
  , riCaps :: !CaptureCaps
  , riStageDir :: !FilePath
  -- ^ Caller-owned staging directory: not a symlink, a directory owned
  -- by the effective uid, mode 0700 (nothing to group/other), and
  -- empty. Enforced by 'snapshotDocuments'. Modes are tripwires, not
  -- enforcement: a same-uid child can chmod them back as owner.
  , riDocs :: ![(FilePath, String)]
  , riDigest :: !(FilePath -> IO (Either String String))
  , riPolicyDir :: !(Maybe FilePath)
  -- ^ Caller-owned private policy directory for the fixed deny-write
  -- sandbox: canonical, absolute, empty, mode 0700, OUTSIDE the snapshot
  -- stage (a policy inside the stage would be reachable by the child it
  -- constrains and would share the stage lock lifecycle). 'Just' wraps
  -- BOTH the version pin and the validation run under sandbox-exec with
  -- the exact fixed policy on Darwin; anywhere else a bound policy fails
  -- closed instead of running unsandboxed. 'Nothing' runs the tool
  -- directly and is only for off-Darwin and tool-free legs: on Darwin a
  -- missing policy is a refusal, never a raw launch. The policy file is
  -- created for one invocation and removed before the call returns; the
  -- supervised child is reaped inside the policy extent, never after.
  }

-- | Typed refusals. A Java-side verdict against a document is carried with
-- the exact rule/path/message the CLI reported; anything else is executor,
-- contract, coverage, snapshot or immutability evidence, never a verdict.
data RunRefusal
  = RunContract !String
  | RunDeadline !String
  | RunVersionPin !String
  | RunPolicy !String
  | RunSnapshot !String
  | RunDigest !FilePath !String
  | RunCoverage !String
  | RunJavaRefused !FilePath !String !String !String
  | RunJavaTimeout
  | RunExecutor !String
  deriving (Eq, Show)

-- | Snapshot triple: caller path, private snapshot path, index digest.
type StagedDoc = (FilePath, FilePath, String)

-- | One supervised version-pin plus one supervised validation run over
-- private snapshots. Staging files are removed on every path, including
-- abandonment: cleanup runs under 'finally' and never alters the result.
--
-- Untimed default entry: behaviorally identical to the timed entry,
-- since 'withPhase' 'noTiming' is the identity. Timing-off stays the
-- default; callers opt in explicitly via 'runBootValidationTimed'.
runBootValidation :: RunInput -> IO (Either RunRefusal ())
runBootValidation = runBootValidationTimed noTiming

-- | Additive timed entry. The timed intervals are exactly the actual
-- snapshot creation ('snapshotDocuments'), the supervised
-- version-tool invocation, and the supervised validation-tool
-- invocation. Each tool interval INCLUDES its sandbox-policy setup
-- plus the supervised launch (the policy callback lifecycle is
-- untouched, not split) -- so a tool interval is never pure Java
-- time and is never claimed as such. Snapshot digest checks before
-- and after each invocation stay OUTSIDE the tool intervals, and
-- stage lock/cleanup fall in the untimed gaps. Caps, refusals,
-- order, and cleanup are unchanged.
--
-- Ownership handoff: the staged set is recorded in a local reference
-- INSIDE the timed snapshot action, before any phase-END diagnostic
-- can throw, and an outer 'onException' removes exactly that set if
-- cancellation lands after snapshot success but before (or during)
-- the inner 'finally' registration. Recording runs under a second,
-- inner mask (only snapshot creation itself is restored), so the
-- success-to-slot handoff has no unmasked gap. The whole handoff runs masked
-- except the deliberately interruptible operations (snapshot
-- creation, phase diagnostics, stage lock, supervised runs), so
-- genuine async still propagates and the original errors and
-- refusals are untouched. Cleanup is best-effort and idempotent, so
-- a late duplicate removal is harmless.
runBootValidationTimed :: Timing -> RunInput -> IO (Either RunRefusal ())
runBootValidationTimed timing input =
  case validateLaunchSpec (riLaunch input) of
    Left reason -> return (Left (RunContract ("launch bindings invalid: " ++ reason)))
    Right ()
      | not (deadlineFits (cliDeadlineMs (riContract input)) (riTimeoutSecs input)) ->
          return (Left (RunDeadline "java deadline must be strictly below the supervisor timeout"))
      | null (riDocs input) -> return (Left (RunContract "at least one document is required"))
      | otherwise -> mask $ \restore -> do
          slot <- newIORef Nothing
          let releaseSlot = readIORef slot >>= mapM_ (cleanupSnapshots . map stagedSnap)
          -- Mandatory cleanup core (UNTIMED): restore owner-write on the
          -- stage, then remove the staged snapshots. Best-effort and
          -- idempotent; the 'finally' below runs this same core as its
          -- masked fallback on the exception path.
          let cleanupStage staged = do
                _ <- restoreStageWritable (riStageDir input)
                cleanupSnapshots (map stagedSnap staged)
          -- Inner mask: snapshot creation itself runs restored
          -- (interruptible, keeps its own discard discipline); recording
          -- a Right result into the cleanup slot stays masked, so no
          -- asynchronous exception can land between a successful
          -- snapshot and slot ownership.
          let stageAndNote = mask $ \restoreSlot -> do
                result <- restoreSlot (snapshotDocumentsTimed timing (riStageDir input) (riDocs input))
                case result of
                  Left _ -> return result
                  Right snaps -> do
                    writeIORef slot (Just snaps)
                    return result
          (do snapped <- restore (withPhase timing BootValidatorSnapshot stageAndNote)
              case snapped of
                Left (SnapshotRefusal reason) -> return (Left (RunSnapshot reason))
                Right snaps ->
                  (do locked <- restore (withBootCleanup timing BootJavaCleanup (lockStageForChild (riStageDir input)))
                      case locked of
                        Left (SnapshotRefusal reason) -> return (Left (RunSnapshot reason))
                        Right () -> restore (runSnapped timing input snaps))
                    -- Timed attempt with the same core as untimed
                    -- masked fallback: an async fault at this BEGIN/END
                    -- still restores the stage and removes the snapshots
                    -- before the original exception propagates.
                    `finally` withUntimedFallback timing BootJavaCleanup (cleanupStage snaps) (cleanupStage snaps))
            `onException` releaseSlot

stagedSnap :: StagedDoc -> FilePath
stagedSnap (_, snap, _) = snap

runSnapped :: Timing -> RunInput -> [StagedDoc] -> IO (Either RunRefusal ())
runSnapped timing input snaps = do
  pinned <- runVersionPin timing input snaps
  case pinned of
    Left refusal -> return (Left refusal)
    Right () -> do
      pre <- checkSnapDigests input snaps "pre-run snapshot digest differs from the index expectation"
      case pre of
        Left refusal -> return (Left refusal)
        Right () -> runValidation timing input snaps

-- | One supervised version-pin. The tool interval covers the
-- sandbox-policy setup plus the supervised launch (not pure Java
-- time). The snapshot post-check runs after the invocation on EVERY
-- path -- including executor refusals -- before the outcome is
-- returned; see 'applyPostEvidence'.
runVersionPin :: Timing -> RunInput -> [StagedDoc] -> IO (Either RunRefusal ())
runVersionPin timing input snaps = do
  outcome <- withPhase timing BootValidatorVersionTool
    (runToolArgs timing input (buildVersionArgv (riLaunch input)))
  post <- checkSnapDigests input snaps "document changed during version pin"
  return (applyPostEvidence post (outcome >>= interpretVersion (riContract input)))

-- | Pure version-pin reading: exactly one output line pinning the contract.
interpretVersion :: CliContract -> (Int, String, String) -> Either RunRefusal ()
interpretVersion contract (code, outText, _) =
  case (code, exactOutputLines outText) of
    (0, Right [version]) -> case parseVersionLine contract version of
      Right () -> Right ()
      Left reason -> Left (RunVersionPin reason)
    (0, Right _) -> Left (RunVersionPin "version output is not exactly one line")
    (0, Left reason) -> Left (RunVersionPin reason)
    _ -> Left (RunVersionPin ("version run exited " ++ show code))

-- | Evidence precedence after a completed invocation. An immutability
-- break dominates any tool-derived outcome -- reporting a verdict or
-- refusal from inputs that demonstrably changed mid-flight would be a
-- false verdict. When the evidence is intact, the original outcome
-- stands untouched: refusals are preserved, never converted.
applyPostEvidence
  :: Either RunRefusal () -> Either RunRefusal a -> Either RunRefusal a
applyPostEvidence (Left digestRefusal) _ = Left digestRefusal
applyPostEvidence (Right ()) original = original

-- | Pre-run pin: every snapshot must digest to its index expectation.
-- The tool has not run yet, so these bytes are exactly what it will read.
checkSnapDigests :: RunInput -> [StagedDoc] -> String -> IO (Either RunRefusal ())
checkSnapDigests input snaps mismatchMessage = go snaps
  where
    go [] = return (Right ())
    go ((caller, snap, expected) : rest) = do
      actual <- catchDigest (riDigest input snap)
      case actual of
        Left reason -> return (Left (RunDigest snap ("digest provider failed for " ++ caller ++ ": " ++ reason)))
        Right sha
          | sha == expected -> go rest
          | otherwise -> return (Left (RunDigest snap (mismatchMessage ++ " for " ++ caller)))

catchDigest :: IO (Either String String) -> IO (Either String String)
catchDigest action = action `catch` handler
  where
    handler :: IOException -> IO (Either String String)
    handler err = return (Left ("digest IO failed: " ++ take 256 (show err)))

-- | One supervised validation run. The tool interval covers the
-- sandbox-policy setup plus the supervised launch (not pure Java
-- time); the surrounding digest checks stay outside it.
runValidation :: Timing -> RunInput -> [StagedDoc] -> IO (Either RunRefusal ())
runValidation timing input snaps =
  case buildLaunchArgv (riLaunch input) (riContract input) (map stagedSnap snaps) of
    Left reason -> return (Left (RunContract reason))
    Right toolArgs -> do
      outcome <- withPhase timing BootValidatorValidationTool
        (runToolArgs timing input toolArgs)
      post <- checkSnapDigests input snaps "document changed during validation"
      return (applyPostEvidence post (outcome >>= interpretValidation (riContract input) snaps))

-- | Pure validation reading: exact lines, parsed rows, snapshot paths
-- restored to caller paths, exact ordered coverage, settled meaning.
interpretValidation :: CliContract -> [StagedDoc] -> (Int, String, String) -> Either RunRefusal ()
interpretValidation _contract snaps (code, outText, _) =
  case exactOutputLines outText of
    Left reason -> Left (RunExecutor reason)
    Right rows -> case parseAll parseResultLine rows of
      Left reason -> Left (RunExecutor ("unparsable validator output: " ++ reason))
      Right verdicts -> case restoreSnapshotPaths snaps verdicts of
        Left reason -> Left (RunCoverage reason)
        Right callerVerdicts ->
          case aggregateResults code (map stagedCaller snaps) callerVerdicts of
            Left reason -> Left (RunCoverage reason)
            Right meaning -> settleMeaning meaning callerVerdicts

stagedCaller :: StagedDoc -> FilePath
stagedCaller (caller, _, _) = caller

-- B3: tail-recursive single pass with a reversed accumulator. The
-- old right-nested shape held call-stack depth proportional to the
-- row count; results and the first-failure position are unchanged.
parseAll :: (a -> Either String b) -> [a] -> Either String [b]
parseAll f = go []
  where
    go acc [] = Right (reverse acc)
    go acc (x : xs) = case f x of
      Left reason -> Left reason
      Right y -> go (y : acc) xs

-- | Settle a validated meaning. Stderr completeness was already proven
-- in 'runToolArgs'; its content is diagnostic-only per the CLI contract
-- and is not a verdict input. Post-invocation evidence is applied by
-- the caller ('applyPostEvidence'), never here.
settleMeaning :: ExitMeaning -> [DocVerdict] -> Either RunRefusal ()
settleMeaning ExitAllValid _ = Right ()
settleMeaning (ExitUsage reason) _ = Left (RunExecutor reason)
settleMeaning (ExitNoEvidence reason) _ = Left (RunExecutor reason)
settleMeaning ExitTimeout _ = Left RunJavaTimeout
settleMeaning ExitRefused verdicts = case firstRefusalRow verdicts of
  Just (DocRefused path rule stage message) ->
    Left (RunJavaRefused path rule stage message)
  _ -> Left (RunExecutor "exit refused with no refusal row")

-- | Rewrite snapshot paths in verdicts back to caller paths. A verdict
-- naming a path outside the staged set is a coverage failure, never
-- silently dropped or passed through.
restoreSnapshotPaths :: [StagedDoc] -> [DocVerdict] -> Either String [DocVerdict]
restoreSnapshotPaths snaps = mapM restore
  where
    -- (snapshot, caller) pairs sorted by snapshot path; built once per
    -- run instead of rescanning the staged list per verdict. The
    -- ordered scan below bails out at the first greater key, and an
    -- adjacent duplicate still refuses exactly like the old
    -- non-singleton match.
    ordered :: [(FilePath, FilePath)]
    ordered = sortBySnap [(snap, caller) | (caller, snap, _) <- snaps]
    sortBySnap = sortOn fst
    restore (DocValid path) = DocValid <$> lookupSnap path
    restore (DocRefused path rule stage message) =
      (\caller -> DocRefused caller rule stage message) <$> lookupSnap path
    lookupSnap path = go ordered
      where
        go [] = Left ("validator reported an unstaged path: " ++ path)
        go ((snap, caller) : rest) = case compare path snap of
          EQ -> case rest of
            ((snap2, _) : _)
              | snap2 == path -> Left ("validator reported an unstaged path: " ++ path)
            _ -> Right caller
          LT -> Left ("validator reported an unstaged path: " ++ path)
          GT -> go rest

-- | Exact line split: 'lines' already drops one normal trailing newline,
-- so any remaining blank row -- trailing-extra or interior -- is a
-- protocol deviation and refuses. Blank rows are never silently dropped.
exactOutputLines :: String -> Either String [String]
exactOutputLines text
  | any null rows = Left "validator output contains a blank row"
  | otherwise = Right rows
  where
    rows = lines text

-- | Pure sandbox plan over an injected platform name, so checks drive
-- every branch without spawning. 'Nothing' runs direct ONLY off
-- Darwin: on Darwin a missing policy is a refusal, never a raw launch.
sandboxPlan :: String -> Maybe FilePath -> FilePath -> Either RunRefusal (Maybe FilePath)
sandboxPlan platform policyDir stageDir = case policyDir of
  Nothing
    | platform == "darwin" ->
        Left (RunPolicy "a Darwin run requires a bound validator policy directory")
    | otherwise -> Right Nothing
  Just directory
    | platform /= "darwin" ->
        Left (RunPolicy "a bound validator policy requires Darwin sandbox-exec")
    | insideStage directory stageDir ->
        Left (RunPolicy "policy directory must be outside the snapshot stage")
    | otherwise -> Right (Just directory)
  where
    -- Lexical containment on normalised components: the policy dir
    -- must be neither the stage itself nor nested anywhere inside it
    -- (a sibling sharing a name prefix such as @/stage2@ is outside).
    insideStage policy stage =
      splitDirectories (normalise stage) `isPrefixOf` splitDirectories (normalise policy)

-- | Adapter outer bound for one supervised tool run: the supervisor
-- timeout plus the documented cancel grace, so the supervisor's own
-- 124 verdict wins the race instead of the adapter's 125 cancel.
-- Refuses non-finite/non-positive timeouts and graced bounds outside
-- the adapter floor/cap; total deadlines and hard caps are unchanged.
supervisorAdapterSecs :: Double -> Either RunRefusal Double
supervisorAdapterSecs timeoutSecs
  | isNaN timeoutSecs || isInfinite timeoutSecs || timeoutSecs <= 0 =
      Left (RunExecutor "supervisor timeout must be finite and positive")
  | bound > maxAdapterSecs =
      Left (RunExecutor "supervisor timeout plus cancel grace exceeds the adapter cap; refusing")
  | bound < minAdapterSecs =
      Left (RunExecutor "supervisor timeout plus cancel grace is below the adapter floor; refusing")
  | otherwise = Right bound
  where
    bound = timeoutSecs + cancelGraceSecs

-- | Pure argv composition: the env -i prefix stays outer and the
-- sandbox wraps the absolute Java tool argv (the wrapper requires the
-- first argument absolute, which the env flag is not). Pure so checks
-- pin the exact order for both the version and validation shapes.
sandboxedArgv :: [String] -> FilePath -> [String] -> Either RunRefusal [String]
sandboxedArgv prefix profile toolArgs = case wrapValidatorArgv profile toolArgs of
  Left why -> Left (RunPolicy why)
  Right wrapped -> Right (prefix ++ wrapped)

-- | Run one supervised tool invocation under env -i, returning the exit
-- code and the strictly-decoded stdout and stderr texts. BOTH streams
-- must be complete (EOF, no drain bound, no lost tail bytes); anything
-- less is an executor refusal, never a verdict over a valid prefix.
-- The sandbox plan refuses before any launch; see 'sandboxPlan'.
runToolArgs :: Timing -> RunInput -> [String] -> IO (Either RunRefusal (Int, String, String))
runToolArgs timing input toolArgs = do
  let prefix = ["-i", "LC_ALL=C", "PATH=" ++ riPathVar input]
  case sandboxPlan os (riPolicyDir input) (riStageDir input) of
    Left refusal -> return (Left refusal)
    Right Nothing -> launchTool timing input (prefix ++ toolArgs)
    Right (Just directory) -> do
      decided <- withValidatorPolicyFile directory $ \profile ->
        case sandboxedArgv prefix profile toolArgs of
          Left refusal -> return (Left refusal)
          -- The supervised launch is synchronous: the child is reaped
          -- inside the policy extent, so cleanup never unlinks the
          -- policy under a live child.
          Right argv -> launchTool timing input argv
      case decided of
        Left why -> return (Left (RunPolicy ("cannot stage validator policy: " ++ why)))
        Right outcome -> return outcome

launchTool :: Timing -> RunInput -> [String] -> IO (Either RunRefusal (Int, String, String))
launchTool timing input argv = do
  let request = SupervisedRequest
        { srSupervisor = riSupervisor input
        , srTool = riEnvTool input
        , srToolArgs = argv
        , srTimeoutSecs = riTimeoutSecs input
        , srCpuSecs = riCpuSecs input
        , srAdapterSecs = riAdapterSecs input
        }
  outcome <- runCapturedTimed timing request (riCaps input)
  case coProc outcome of
    ProcOk -> finishOutcome 0 outcome
    ProcExit code -> finishOutcome code outcome
    ProcTimeout -> return (Left RunJavaTimeout)
    ProcKilled signal -> return (Left (RunExecutor ("tool killed by signal " ++ show signal)))
    ProcRefused reason -> return (Left (refusalDiagnostic reason (coStderr outcome)))

-- B3: single diagnostic escaper hoisted out of the per-refusal
-- closure so every diagnostic path shares one definition. Kept total:
-- every control character has a defined expansion.
escapeDiagnosticChar :: Char -> String
escapeDiagnosticChar '\\' = "\\\\"
escapeDiagnosticChar '"' = "\\\""
escapeDiagnosticChar '\n' = "\\n"
escapeDiagnosticChar '\r' = "\\r"
escapeDiagnosticChar '\t' = "\\t"
escapeDiagnosticChar c
  | isControl c = "\\u{" ++ showHex (ord c) "}"
  | otherwise = [c]

-- B3: bounded diagnostic truncation fused with escaping. The old shape
-- escaped the whole stderr text ('concatMap') and truncated after, so
-- a multi-megabyte stream was fully expanded before the bound
-- applied; this version stops once the escaped budget is spent.
-- Output is byte-identical to the old 'take 256' after escaping: the
-- counted budget is escaped characters, and a final escape that would
-- overshoot contributes only the prefix that fits.
takeEscaped :: Int -> String -> String
takeEscaped budget = reverse . go budget []
  where
    go remaining acc _
      | remaining <= 0 = acc
    go _ acc [] = acc
    go remaining acc (c : rest) =
      go (remaining - length esc) (reverse (take remaining esc) ++ acc) rest
      where
        esc = escapeDiagnosticChar c

-- | Preserve the supervisor refusal as the verdict. A complete, strictly
-- decoded stderr stream may add bounded diagnostic context; incomplete,
-- capped, or malformed streams are ignored rather than treated as evidence.
-- This context is never parsed and cannot change the refusal into a verdict.
refusalDiagnostic
  :: String
  -> Either CaptureFailure DrainOutcome
  -> RunRefusal
refusalDiagnostic reason stderrCapture = RunExecutor (base ++ suffix)
  where
    base = "supervisor refused: " ++ take 256 reason
    suffix = case requireStream "stderr" stderrCapture of
      Left _ -> ""
      Right bytes -> case decodeUtf8 bytes of
        Left _ -> ""
        Right text
          | null text -> ""
          | otherwise -> "; stderr=\"" ++ takeEscaped 256 text ++ "\""

finishOutcome :: Int -> CapturedOutcome -> IO (Either RunRefusal (Int, String, String))
finishOutcome code outcome =
  case (requireStream "stdout" (coStdout outcome), requireStream "stderr" (coStderr outcome)) of
    (Left refusal, _) -> return (Left refusal)
    (_, Left refusal) -> return (Left refusal)
    (Right outBytes, Right errBytes) ->
      case (decodeUtf8 outBytes, decodeUtf8 errBytes) of
        (Left reason, _) -> return (Left (RunExecutor ("stdout is not strict UTF-8: " ++ reason)))
        (_, Left reason) -> return (Left (RunExecutor ("stderr is not strict UTF-8: " ++ reason)))
        (Right outText, Right errText) -> return (Right (code, outText, errText))

-- | Both-stream completeness gate over the real capture types. Kept
-- bytes are trusted only when the stream reached EOF inside its caps:
-- no EOF, a hit drain bound, a capped prefix, or a nonzero discarded
-- tail all refuse, so a valid prefix with a lost tail can never be
-- mistaken for complete output.
requireStream :: String -> Either CaptureFailure DrainOutcome -> Either RunRefusal [Word8]
requireStream name (Left failure) =
  Left (RunExecutor (name ++ " capture failed: " ++ take 256 (cfReason failure)))
requireStream name (Right drain)
  | not (doEOF drain) =
      Left (RunExecutor (name ++ " stream has no EOF: output incomplete"))
  | doHitDrainBound drain =
      Left (RunExecutor (name ++ " stream hit the drain bound: output truncated"))
  | doCapped drain || doDrained drain /= 0 =
      Left (RunExecutor (name ++ " stream lost tail bytes"))
  | otherwise = Right (doKept drain)

-- | Strict UTF-8 decoder for the CLI's Unicode path/message contract.
-- ASCII-only decoding would narrow real verdict rows; malformed input
-- (truncation, overlongs, surrogates, past U+10FFFF) refuses with a
-- precise scope instead of a semantic verdict.
-- B3: tail-recursive single pass with a reversed accumulator. The old
-- right-nested (<$>) chain held call-stack depth proportional to the
-- input length; this version runs in constant stack and decodes each
-- byte exactly once. Refusal positions and messages are unchanged.
decodeUtf8 :: [Word8] -> Either String String
decodeUtf8 = go []
  where
    go :: String -> [Word8] -> Either String String
    go acc [] = Right (reverse acc)
    go acc (b : rest)
      | b <= 0x7F = go (chr (fromIntegral b) : acc) rest
      | b >= 0xC2 && b <= 0xDF = cont 1 (fromIntegral b - 0xC0) acc rest
      | b >= 0xE0 && b <= 0xEF = case rest of
          (second : after)
            | inRange (loEdge b) (hiEdge b) second ->
                cont 2 (fromIntegral b - 0xE0) acc (second : after)
            | otherwise -> Left "bad 3-byte sequence"
          _ -> Left "truncated 3-byte sequence"
      | b >= 0xF0 && b <= 0xF4 = case rest of
          (second : after)
            | inRange (loEdge4 b) (hiEdge4 b) second ->
                cont 3 (fromIntegral b - 0xF0) acc (second : after)
            | otherwise -> Left "bad 4-byte sequence"
          _ -> Left "truncated 4-byte sequence"
      | otherwise = Left "bad leading byte"
    cont :: Int -> Int -> String -> [Word8] -> Either String String
    cont 0 code acc bytes = go (chr code : acc) bytes
    cont n code acc (x : xs)
      | x >= 0x80 && x <= 0xBF =
          cont (n - 1) (code * 64 + fromIntegral x - 0x80) acc xs
      | otherwise = Left "bad continuation byte"
    cont _ _ _ [] = Left "truncated sequence"
    inRange :: Word8 -> Word8 -> Word8 -> Bool
    inRange lo hi x = x >= lo && x <= hi
    loEdge :: Word8 -> Word8
    loEdge 0xE0 = 0xA0
    loEdge 0xED = 0x80
    loEdge _ = 0x80
    hiEdge :: Word8 -> Word8
    hiEdge 0xED = 0x9F
    hiEdge _ = 0xBF
    loEdge4 :: Word8 -> Word8
    loEdge4 0xF0 = 0x90
    loEdge4 _ = 0x80
    hiEdge4 :: Word8 -> Word8
    hiEdge4 0xF4 = 0x8F
    hiEdge4 _ = 0xBF
