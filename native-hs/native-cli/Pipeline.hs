-- SPDX-License-Identifier: Apache-2.0
-- | Compiler-owned native source pipeline: installed discovery,
-- integrity + admission, qualified-frontend binding, fresh-output
-- supervised frontend run, full-validation admission of the
-- produced JSTG, atomic publish.
--
-- This module CONSUMES the qualified pieces through their public
-- APIs only and adds the stage ordering plus the refusal
-- vocabulary -- no new validation, no new crypto, no new spawn
-- machinery:
--
-- 1. 'InstalledResources.discoverInstalledResources' (structural
--    discovery; refusal carries on).
-- 2. 'InstalledResources.verifyResourceDigests' with the
--    caller-bound established provider (no provider is a refusal;
--    snapshot-only digests stay observed, never authenticated).
-- 3. 'ResourceAdmission.admitResources' (snapshot-set equality
--    re-check; pending production checks carried as obligations,
--    never cleared).
-- 4. Frontend binding: the requested tool must be absolute AND
--    canonically EQUAL the discovered qualified frontend
--    executable ('frontendExe'). An unbound tool --
--    @\/bin\/true@ standing in for the frontend, a helper from
--    the compiler-helper tools record, a historical binary from
--    elsewhere -- refuses BEFORE anything runs, so a cached or
--    foreign document can never be validated as this run's
--    product. The tools record is never an allowlist.
-- 5. Freshness: the declared producer output must be ABSENT before
--    the run and present after a 'ProcOk' run. A pre-existing file
--    refuses (no validating a cached file); a missing file after
--    success refuses too. (Single-driver use: concurrent writers
--    to the same output path are outside this module's
--    containment, stated not assumed away.)
-- 6. 'SupervisedCapture.runCaptured' for the frontend tool run
--    (deadline\/cancel\/reap plus bounded two-stream capture). A
--    non-'ProcOk' outcome refuses with the captured outcome as
--    evidence -- the pipeline never validates output of a tool
--    run it did not observe succeeding.
-- 7. Bounded binary read of the fresh output through the frozen
--    'BoundedInput' helper: at most cap+1 bytes read, strict
--    UTF-8 decode via established boot libs (undecodable bytes
--    refuse loudly, never mojibake). Symlink/ownership policy is
--    the CALLER's (freshness above plus single-driver owned
--    producer path) -- the helper makes no TOCTOU promise and
--    neither does this module. Publication writes the EXACT
--    observed bytes ('rawBytes'), never a re-encoded String, so
--    the published artifact is byte-identical to what the
--    validation stages admitted; the byte count is exact UTF-8
--    bytes (not 'length' chars).
-- 8. 'FullValidation.validatePipeline' over the produced bytes
--    (canonical\/schema\/header\/all slices\/composed barriers).
--    Anything but 'Pass' refuses with the refusing stage.
-- 9. 'AtomicOutput.withAtomicOutput' publishes the admitted bytes:
--    observers see old or complete bytes, never partial; a publish
--    failure leaves any previous output intact.
--
-- Optional 'runPipelineTimed' observations do not change these stages or
-- attest their success. 'runPipeline' keeps timing disabled; the timed
-- validation interval forces the same verdict needed by the case below.
-- Failure discipline: every SYNCHRONOUS failure becomes a
-- 'PipelineFailure'; genuine async cancels propagate (a killed
-- caller stays killed) after owned cleanup.
--
-- Epoch-gated entry ('runPipelineWithEpoch') enforces INV-COMP-008
-- fail-closed epoch digests before discovery; see Note [Unified CLI
-- epoch validation].
--
-- 'PipelineSuccess' records the admission evidence (layout home,
-- digest count, carried obligations, exact invocation, byte
-- count, published path). It covers JSTG ADMISSION AND PUBLISH
-- ONLY -- explicitly not JAR building, not driver completion:
-- managed execution, RTS\/JVM behavior, and every production
-- obligation the admission carried stay outside this module.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base\/directory\/
-- filepath\/unix plus the committed sibling modules (imported
-- read-only, never edited).
module Pipeline
  ( PipelineRequest (..)
  , PipelineFailure (..)
  , PipelineSuccess (..)
  , defaultMaxJstgBytes
  , runPipeline
  , runPipelineTimed
  , runPipelineTimedIn
  , ResourceVerifier
  , runPipelineTimedWithVerifier
  , runPipelineTimedWithVerifierIn
  , runPipelineWithEpoch
  , validatePipelineEpoch
  , unifiedDaemonTokens
  , hasUnifiedDaemonToken
  , TargetTriple (..)
  , parseTargetTriple
  , checkAbsent
  , bindTool
  -- Success-path dump forwarding (See Note [Frontend dump output on
  -- success] in 'SourceToJar'): exported so the forwarding contract
  -- stays directly executable by tests, mirroring the exported
  -- 'SourceToJar' forwarders.
  , forwardFrontendStreams
  ) where

import qualified AtomicOutput
import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import qualified Data.ByteString as BS
import Control.Exception
  ( AsyncException
  , IOException
  , SomeException
  , catch
  , evaluate
  , fromException
  , throwIO
  , try
  )
import qualified FullValidation
import InstalledResources
  ( DigestProvider
  , DigestSnapshot
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , discoverInstalledResources
  , installHome
  , verifyResourceDigests
  )
import Jstg.Json (JVal (..))
import ProcAdapter
  ( ProcOutcome (..)
  , SupervisedRequest (..)
  , buildSupervisorArgv
  )
import qualified ResourceAdmission
import PipelineTiming (Phase (..), Timing, noTiming, withPhase)
import StagePolicyIO (StagedPolicy (..), wrapRequestArgv)
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , frontendStdoutBytes
  , runCaptured
  , runCapturedIn
  , stripFrontendSuccessTerminal
  )
import System.Directory (canonicalizePath, doesFileExist)
import System.IO (hFlush, stderr, stdout)
import Validate (Verdict (..))

-- | Bound on the frontend-produced JSTG file: refused before
-- reading when exceeded, so no unbounded file read exists here.
defaultMaxJstgBytes :: Integer
defaultMaxJstgBytes = 64 * 1024 * 1024

-- | One pipeline run request. The schema document and digest
-- provider are caller-bound (pinned hash \/ established tool);
-- this module never fetches either and never defaults them.
data PipelineRequest = PipelineRequest
  { plHome :: !(Maybe FilePath)
  , plDigestProvider :: !(Maybe DigestProvider)
  , plFrontend :: !SupervisedRequest
  , plCaps :: !CaptureCaps
  , plJstgOut :: !FilePath
  , plMaxJstgBytes :: !Integer
  , plSchema :: !JVal
  , plPublish :: !FilePath
  -- | Staged per-stage sandbox policy for the frontend child.
  -- 'Nothing' preserves the legacy unsandboxed launch (checks and
  -- callers that bind no policy); 'Just' wraps the bound frontend
  -- tool after 'bindTool' and before 'runCaptured', with the
  -- receipt reporting the actual wrapper argv (which embeds the
  -- original tool).
  , plStagePolicy :: !(Maybe StagedPolicy)
  }

-- | Exactly which stage refused, with that stage's own evidence.
data PipelineFailure
  = DiscoveryFailed !ResourceRefusal
  | IntegrityFailed !ResourceRefusal
  | AdmissionFailed !ResourceRefusal
  | ToolUnbound !FilePath !String
  | JstgNotFresh !FilePath !String
  | FrontendFailed !CapturedOutcome
  | JstgUnreadable !FilePath !String
  | ValidationFailed !String !Verdict
  | PublishFailed !FilePath !String
  deriving (Eq, Show)

-- | Admission evidence for one successful run: JSTG admitted and
-- published (byte count is exact UTF-8 bytes). Invocation receipt
-- binds the exact supervisor argv, tool, and output path, so a
-- substitution elsewhere in the chain cannot borrow this receipt.
data PipelineSuccess = PipelineSuccess
  { psHome :: !FilePath
  , psDigestCount :: !Int
  , psCarriedObligations :: ![String]
  , psTool :: !FilePath
  , psArgv :: ![String]
  , psJstgBytes :: !Int
  , psPublish :: !FilePath
  }
  deriving (Eq, Show)

-- | Async cancels propagate so a killed caller stays killed;
-- everything else becomes a refusal value.
fromAsync :: SomeException -> Maybe AsyncException
fromAsync = fromException

-- | Run the full pipeline: sync failures to values, async intent
-- preserved.
runPipeline :: PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipeline = runPipelineTimed noTiming

-- | Optional observations only; the existing entry remains timing-free.
runPipelineTimed :: Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipelineTimed timing req = protectPipeline req (runStages timing req)

-- | Integrity strategy over this invocation's freshly discovered resources.
-- The strategy must bind every requested digest; the existing admission stage
-- still checks its snapshots. It must not rediscover or cache the install tree.
-- Timing belongs to the pipeline, so a timed strategy uses 'noTiming' itself.
type ResourceVerifier = DiscoveredResources -> IO (Either ResourceRefusal [DigestSnapshot])

-- | Additive integrity strategy entry. Discovery, admission, tool binding and
-- every later stage are the same as 'runPipelineTimed'. Existing entries keep
-- the caller-bound per-file provider from 'PipelineRequest'.
runPipelineTimedWithVerifier :: Timing -> ResourceVerifier -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipelineTimedWithVerifier timing verifier req =
  protectPipeline req (runStagesWithVerifier timing verifier req)

-- | Additive child-directory entries. The directory threads ONLY to
-- the existing sole frontend capture; discovery, admission, tool
-- binding, validation, publishing, timing, receipt, and the
-- supervisor ABI are unchanged. Old entries default to 'Nothing'
-- (legacy no-chdir path); no constructor changed.
runPipelineTimedIn :: FilePath -> Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipelineTimedIn dir timing req =
  protectPipeline req (runStagesWithVerifierIn (Just dir) timing (verifyResourceDigests (plDigestProvider req)) req)

runPipelineTimedWithVerifierIn :: FilePath -> Timing -> ResourceVerifier -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipelineTimedWithVerifierIn dir timing verifier req =
  protectPipeline req (runStagesWithVerifierIn (Just dir) timing verifier req)

protectPipeline :: PipelineRequest -> IO (Either PipelineFailure PipelineSuccess) -> IO (Either PipelineFailure PipelineSuccess)
protectPipeline req action = do
  result <- try action :: IO (Either SomeException (Either PipelineFailure PipelineSuccess))
  case result of
    Right outcome -> return outcome
    Left err -> case fromAsync err of
      Just async -> throwIO async
      Nothing ->
        return (Left (PublishFailed (plPublish req) ("pipeline internal failure: " ++ show err)))

-- | The nine stages in order; the first refusal wins.
runStages :: Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runStages timing req =
  runStagesWithVerifier timing (verifyResourceDigests (plDigestProvider req)) req

runStagesWithVerifier :: Timing -> ResourceVerifier -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runStagesWithVerifier timing verifier req =
  runStagesWithVerifierIn Nothing timing verifier req

-- See Note [Frontend dump output on success] in 'SourceToJar':
-- forward genuine frontend streams on a clean frontend run -- the
-- captured stdout byte-verbatim to our own stdout (compiler dump
-- output: no marker strip, See Note [Supervisor success terminal
-- marker] in 'SupervisedCapture') and the captured stderr minus the
-- wrapper terminal marker to our own stderr (diagnostics). Capped,
-- incomplete, or failed streams refuse with the capture as evidence
-- ('FrontendFailed'): bytes the goldens compare byte-exactly must
-- never be silently truncated. Stdout forwards before stderr so a
-- combined golden still reads dump-then-diagnostic.
forwardFrontendStreams :: CapturedOutcome -> IO (Either PipelineFailure ())
forwardFrontendStreams captured =
  case (coStdout captured, coStderr captured) of
    (Right out, Right err)
      | doCapped out || doCapped err -> pure (Left (FrontendFailed captured))
      | not (doEOF out) || not (doEOF err) -> pure (Left (FrontendFailed captured))
      | otherwise -> do
          BS.hPut stdout (frontendStdoutBytes out)
          hFlush stdout
          BS.hPut stderr (stripFrontendSuccessTerminal (BS.pack (doKept err)))
          pure (Right ())
    _ -> pure (Left (FrontendFailed captured))

-- | Shared private MaybeCwd worker: old entries pass 'Nothing', the
-- 'In' entries pass 'Just'. The directory reaches only the existing
-- sole frontend capture below.
runStagesWithVerifierIn :: Maybe FilePath -> Timing -> ResourceVerifier -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runStagesWithVerifierIn mCwd timing verifier req = do
  discovered <- discoverInstalledResources (plHome req)
  case discovered of
    Left refusal -> return (Left (DiscoveryFailed refusal))
    Right disco -> do
      snapshots <- withPhase timing ResourceDigests $
        verifier disco
      case snapshots of
        Left refusal -> return (Left (IntegrityFailed refusal))
        Right snaps -> case ResourceAdmission.admitResources disco snaps of
          Left refusal -> return (Left (AdmissionFailed refusal))
          Right admitted -> do
            bound <- bindTool disco (srTool (plFrontend req))
            case bound of
              Left why -> return (Left (ToolUnbound (srTool (plFrontend req)) why))
              Right tool -> do
                -- The bound ORIGINAL frontend tool is wrapped after
                -- binding and before capture when the caller staged a
                -- policy ('bindTool' saw the original first). The
                -- receipt below reports the wrapped request, whose
                -- argv embeds the original tool, so original-tool
                -- identity is preserved alongside the wrapper argv.
                let frontendReq = case plStagePolicy req of
                      Nothing -> Right (plFrontend req)
                      Just staged ->
                        case wrapRequestArgv (spInputs staged) (spProfile staged)
                          (srTool (plFrontend req) : srToolArgs (plFrontend req)) of
                          Left why -> Left (ToolUnbound tool ("compiler stage policy refused: " ++ why))
                          Right [] -> Left (ToolUnbound tool "compiler stage policy produced empty argv")
                          Right (exe : args) -> Right ((plFrontend req) { srTool = exe, srToolArgs = args })
                case frontendReq of
                  Left failure -> return (Left failure)
                  Right fe -> do
                    fresh <- checkAbsent (plJstgOut req)
                    case fresh of
                      Left why -> return (Left (JstgNotFresh (plJstgOut req) why))
                      Right () -> do
                        captured <- withPhase timing Frontend $
                          case mCwd of
                            Nothing -> runCaptured fe (plCaps req)
                            Just dir -> runCapturedIn dir fe (plCaps req)
                        case coProc captured of
                          ProcOk -> do
                            -- See Note [Frontend dump output on success]
                            -- in 'SourceToJar': 'ProcOk' forwards the
                            -- genuine frontend stdout (dump output) and
                            -- stderr (diagnostics minus the wrapper
                            -- terminal marker) to our own streams before
                            -- any admission read, so @-ddump-*@ and @-W@*
                            -- bytes reach the driver exactly like the
                            -- oracle run. Capped, incomplete, or failed
                            -- streams refuse loudly ('FrontendFailed'),
                            -- never silently truncated.
                            forwarded <- forwardFrontendStreams captured
                            case forwarded of
                              Left failure -> return (Left failure)
                              Right () -> do
                                -- Migration-blocking read transport: the frozen
                                -- 'BoundedInput' helper owns the cap+1 bounded
                                -- binary read and strict UTF-8 via established
                                -- boot libs. The owned-producer-file
                                -- precondition is the caller's (freshness above
                                -- + single driver); no false TOCTOU claim here.
                                input <- readBoundedInput (plMaxJstgBytes req) (plJstgOut req)
                                case input of
                                  Left failure ->
                                    return (Left (JstgUnreadable (plJstgOut req) (show failure)))
                                  Right bounded -> do
                                    let content = decodedText bounded
                                        nBytes = byteCount bounded
                                        bytes = rawBytes bounded
                                    verdict <- withPhase timing FullValidation $
                                      evaluate (FullValidation.validatePipeline (plSchema req) content)
                                    case verdict of
                                          Pass -> case buildSupervisorArgv fe of
                                            -- Unreachable in practice: the same
                                            -- pure builder already succeeded
                                            -- inside the run above. Kept total
                                            -- (no 'error'): the observed
                                            -- outcome stands, receipt or not.
                                            Left _ -> return (Left (FrontendFailed captured))
                                            Right argv -> do
                                              published <- withPhase timing JstgPublication $
                                                tryPublish (plPublish req) bytes
                                              case published of
                                                Left why -> return (Left (PublishFailed (plPublish req) why))
                                                Right () ->
                                                  return
                                                    ( Right
                                                        ( PipelineSuccess
                                                            (installHome (ResourceAdmission.admittedLayout admitted))
                                                            (length snaps)
                                                            (ResourceAdmission.carriedObligations admitted)
                                                            tool
                                                            argv
                                                            nBytes
                                                            (plPublish req)
                                                        )
                                                    )
                                          refused ->
                                            return (Left (ValidationFailed (refusingStage (plSchema req) content) refused))
                          _ -> return (Left (FrontendFailed captured))

-- | Bind the requested tool to the EXACT discovered qualified
-- frontend executable ('frontendExe' of the discovered layout,
-- canonicalized both sides so symlinked prefixes such as
-- @\/tmp@-vs-@\/private\/tmp@ compare equal). Anything else --
-- relative paths, unresolvable paths, and any other absolute
-- executable INCLUDING helpers from the compiler-helper
-- directories listed in the frontend-tools record -- refuses
-- before anything runs. In particular the tools record is NEVER
-- an allowlist: it names compiler-helper directories, not the
-- qualified frontend.
bindTool :: DiscoveredResources -> FilePath -> IO (Either String FilePath)
bindTool disco tool
  | not (isAbsolutePath tool) =
      return (Left "frontend tool path is not absolute; refusing unbound tool")
  | otherwise = do
      want <- resolveExe (frontendExe (discoveredLayout disco))
      case want of
        Left why -> return (Left why)
        Right wantPath -> do
          got <- resolveExe tool
          case got of
            Left why -> return (Left why)
            Right gotPath
              | gotPath == wantPath -> return (Right tool)
              | otherwise ->
                  return
                    (Left
                      ("frontend tool is not the discovered qualified executable "
                        ++ wantPath ++ "; refusing unbound tool"))
  where
    isAbsolutePath :: FilePath -> Bool
    isAbsolutePath (c : _) = c == '/'
    isAbsolutePath [] = False
    resolveExe :: FilePath -> IO (Either String FilePath)
    resolveExe path = do
      resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
      case resolved of
        Left _ ->
          return (Left "frontend tool path cannot be resolved; refusing unbound tool")
        Right p -> return (Right p)

-- | Freshness: the declared producer output must be ABSENT before
-- the run, so a cached file can never pass as this run's product.
-- An unreadable check refuses closed (fail closed, never assume
-- absent). Exported alongside 'bindTool' so the refusal contract
-- stays directly executable by tests.
checkAbsent :: FilePath -> IO (Either String ())
checkAbsent path
  | null path =
      return (Left "pipeline envelope operand is empty; refusing cached file")
  | otherwise = do
      exists <- doesFileExist path `catch` handleIO
      if exists
        then return (Left "producer output already exists before the run; refusing cached file")
        else return (Right ())
  where
    handleIO :: IOException -> IO Bool
    handleIO _ = return True

-- Note [Unified pipeline target triples]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pipeline-linked entrypoints that cannot link the backend contract
-- ('describeBackendTarget' in 'UnifiedBackend', resolved in-process by
-- the unified driver) still validate target-triple shape here, the
-- same mirror pattern 'unifiedDaemonTokens' uses for serve-surface
-- words: shape only, never leg selection. 'parseTargetTriple' admits
-- exactly the canonical arch-vendor-os spelling -- three or more
-- hyphen-separated lowercase alphanumeric\/underscore components with
-- no empties ('aarch64-apple-darwin', 'x86_64-unknown-linux-gnu',
-- 'jvm-unknown-java25'); anything else ('""', short spellings such as
-- 'wasm32-wasi', empty components, uppercase or punctuated components)
-- refuses with the offending spelling as evidence. Leg resolution
-- stays with the backend registry; this gate only keeps malformed
-- targets from reaching discovery, binding, or publish. Every function
-- below is pure and total: no spawn, no file reads, no partial
-- functions.

-- | Canonical target triple for pipeline-linked entrypoints: the
-- architecture, the vendor, and the OS (with any extra hyphenated OS
-- release joined back, so 'x86_64-unknown-linux-gnu' keeps
-- 'linux-gnu'). Total.
data TargetTriple = TargetTriple
  { ttArch :: !String
  , ttVendor :: !String
  , ttOs :: !String
  }
  deriving (Eq, Show)

-- | Fail-closed parse of one target-triple spelling into its three
-- canonical components. See Note [Unified pipeline target triples].
parseTargetTriple :: String -> Either String TargetTriple
parseTargetTriple raw = assemble (splitTriple raw)
  where
    assemble (arch : vendor : osFirst : osRest)
      | all isTripleComponent (arch : vendor : osFirst : osRest) =
          Right (TargetTriple arch vendor (joinTripleOs osFirst osRest))
      | otherwise =
          Left ("invalid target triple: " ++ raw)
    assemble _ =
      Left ("invalid target triple: " ++ raw)

-- | Split a spelling on hyphens. Total: the result is never empty.
splitTriple :: String -> [String]
splitTriple input = case break (== '-') input of
  (chunk, []) -> [chunk]
  (chunk, _ : rest) -> chunk : splitTriple rest

-- | Join an OS head with its hyphenated tail. Total.
joinTripleOs :: String -> [String] -> String
joinTripleOs first rest = first ++ concatMap ('-' :) rest

-- | One triple component: nonempty lowercase alphanumeric\/underscore.
-- Total. Mirrors the character-class scans in 'isLanguageToggle'.
isTripleComponent :: String -> Bool
isTripleComponent component =
  not (null component) && all isTripleChar component
  where
    isTripleChar c =
      ('a' <= c && c <= 'z') || ('0' <= c && c <= '9') || c == '_'

-- | First refusing stage name for diagnostics, from the same
-- barrier order 'FullValidation' enforces. Falls back to
-- @"pipeline" when every stage passes (unreachable on a refusal
-- path, kept total).
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 audit: the stage list is consumed lazily and the scan stops at
-- the first refusal (no re-traversal, no per-stage accumulation),
-- so there is no quadratic shape to linearize here. The note pins
-- that verdict for the slice.
refusingStage :: JVal -> String -> String
refusingStage schema raw =
  case [name | (name, verdict) <- FullValidation.validatePipelineStages schema raw, verdict /= Pass] of
    (name : _) -> name
    [] -> "pipeline"

-- | Publish the EXACT observed bytes atomically: observers see the
-- old output or the complete new bytes, never partial; a failure
-- leaves any previous output intact. Synchronous IO trouble
-- becomes a refusal string; genuine async propagates after the
-- atomic helper's owned cleanup.
tryPublish :: FilePath -> BS.ByteString -> IO (Either String ())
tryPublish final bytes = do
  result <- try (AtomicOutput.withAtomicOutput final (`BS.writeFile` bytes)) :: IO (Either IOException ())
  case result of
    Left err -> return (Left ("atomic publish failed: " ++ show err))
    Right () -> return (Right ())

-- Produced-output reading is delegated ENTIRELY to the frozen
-- 'BoundedInput' helper ('readBoundedInput' owns the cap+1
-- bounded binary read and strict UTF-8 via established boot
-- libs). No local read reimplementation exists in this module
-- by design.

-- Note [Unified CLI epoch validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 (Strict Cache & Daemon Epoch Invalidation): whenever
-- compiler, RTS, codegen, or CAS-schema sources drift, no cached
-- artifact may be reused as current. The two epoch digests this
-- module binds are the active @.pkg-cas@ content fingerprint
-- (compiler + RTS + codegen + CAS-schema) and the active
-- @boot-archive@ stamp (compiler + RTS bytecode and source SHAs).
-- 'validatePipelineEpoch' compares one bound pair fail-closed: equal
-- nonempty digests admit, anything else (mismatch, empty expected,
-- empty observed) refuses with 'DigestMismatch' or
-- 'DigestUnavailable' carried as 'IntegrityFailed', so a stale
-- envelope can never be published as this run's product.
-- 'runPipelineWithEpoch' enforces both pairs BEFORE discovery, so a
-- stale epoch refuses before any tool runs, any file is read, or any
-- output is published. Unbound digests (empty strings) refuse: epoch
-- enforcement is opt-out by absence nowhere; callers that cannot bind
-- the active fingerprints must not use this entry.
--
-- Daemon routing mirrors the unified dispatch single source
-- ('daemonTokens' in 'UnifiedCli', served in-process by the linked
-- daemon implementation): 'unifiedDaemonTokens' names the same four
-- serve-surface tokens for pipeline-linked entrypoints that cannot
-- link the daemon contract, and 'hasUnifiedDaemonToken' scans the
-- whole argv exactly like 'hasDaemonToken', so a daemon-shaped word
-- in any position (including a value slot) never selects envelope
-- production. Every function below is pure and total: no spawn, no
-- file reads, no partial functions.

-- | Serve-surface tokens that never select envelope production. The
-- single source is 'daemonTokens' in 'UnifiedCli'; this list mirrors
-- it for pipeline-linked entrypoints that cannot link the daemon
-- contract. See Note [Unified CLI epoch validation].
unifiedDaemonTokens :: [String]
unifiedDaemonTokens = ["--daemon", "--lsp", "--dap", "--mcp"]

-- | True when argv carries any serve-surface token, in any position.
-- Total: no shape throws. See Note [Unified CLI epoch validation].
hasUnifiedDaemonToken :: [String] -> Bool
hasUnifiedDaemonToken args = any (`elem` unifiedDaemonTokens) args

-- | Fail-closed comparison of one bound epoch pair: the active
-- fingerprint the caller bound against the observed @.pkg-cas@ or
-- @boot-archive@ stamp. Equal nonempty digests admit; a mismatch
-- refuses with 'DigestMismatch', an empty side refuses with
-- 'DigestUnavailable' -- never an admit on stale or unbound state.
-- Total: no shape throws. See Note [Unified CLI epoch validation].
validatePipelineEpoch :: String -> String -> String -> Either ResourceRefusal ()
validatePipelineEpoch label expected observed
  | null expected = Left (ResourceRefusal DigestUnavailable label ("expected " ++ label ++ " digest is empty; refusing stale envelope"))
  | null observed = Left (ResourceRefusal DigestUnavailable label ("observed " ++ label ++ " digest is empty; refusing stale envelope"))
  | expected == observed = Right ()
  | otherwise =
      Left
        ( ResourceRefusal
            DigestMismatch
            label
            (label ++ " digest mismatch (expected " ++ expected ++ ", observed " ++ observed ++ "); refusing stale envelope")
        )

-- | Epoch-gated pipeline entry: both the @.pkg-cas@ pair and the
-- @boot-archive@ pair must validate before discovery runs. A stale
-- or unbound epoch answers 'Left (IntegrityFailed _)' having started
-- nothing, read nothing, and published nothing; a current epoch
-- pair runs the unchanged pipeline. See Note [Unified CLI epoch
-- validation].
runPipelineWithEpoch :: (String, String) -> (String, String) -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipelineWithEpoch (pkgExpected, pkgObserved) (bootExpected, bootObserved) req =
  case validatePipelineEpoch ".pkg-cas epoch" pkgExpected pkgObserved of
    Left refusal -> return (Left (IntegrityFailed refusal))
    Right () ->
      case validatePipelineEpoch "boot-archive epoch" bootExpected bootObserved of
        Left refusal -> return (Left (IntegrityFailed refusal))
        Right () -> runPipeline req
