-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Supervised original-Linker attestation, existing Java metadata pruning,
-- and a caller-provider digest receipt. This module does not implement an
-- archive, filtering, cryptography, publication, or another process adapter.
--
-- Caller prerequisites: bound trusted Java/compiler/RTS/provider tools and
-- environment; a regular assembled executable JAR; an exclusively owned stage
-- directory, with no concurrent writers; and an owned TMPDIR inherited by the
-- Java tools. This helper never changes process-global environment/cwd. The
-- stage path is caller-owned on every outcome, including cancellation: cleanup
-- and final atomic publication remain with the caller. No existing output is
-- removed. Filesystem checks are not a concurrent-writer containment promise.
--
-- The original production Linker validates before filtering. The Java pruner
-- rechecks the attested SHA on its own single original-byte snapshot. A digest
-- of the resulting staged file is only a receipt from the trusted provider,
-- never a comparison with an independent expected result or parity proof.
module PruneStage
  ( PruneTools (..), PruneRequest (..), PrunedStage (..), PruneFailure (..)
  , runPruneStage
  , NativePrunePhase (..), NativePruneStep (..), NativePruneEvidence (..)
  , runPruneStageWithNativePlanner
  ) where

import Capture (CaptureFailure (..), DrainOutcome (..), validateCap, validateDrainBound)
import CompilerPolicy (StageInputs (..))
import Control.Exception
  ( IOException, SomeAsyncException, SomeException, evaluate, fromException
  , throwIO, try )
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Word (Word8)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import DriverBinding (supervisorTerminal)
import InstalledResources (DigestProvider)
import Jstg.Json (JVal (..), parseJson)
import ProcAdapter
  ( ProcOutcome (..), SupervisedRequest (..), buildSupervisorArgv
  , minAdapterSecs )
import GHC.Clock (getMonotonicTime)
import StagePolicyIO
  ( PolicyBind
  , resolveExecTarget
  , withFreshPolicyRoot
  , withStagedPolicy
  , wrapRequestArgv
  )
import SupervisedCapture
  ( CaptureCaps (..), CapturedOutcome (..), runCaptured, runCapturedIn )
import System.Directory (canonicalizePath, getTemporaryDirectory)
import System.FilePath (takeDirectory, (</>), isAbsolute, searchPathSeparator)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( deviceID, fileID, fileSize, getFileStatus, getSymbolicLinkStatus
  , isDirectory, isRegularFile )

data PruneTools = PruneTools
  { ptJava :: !FilePath, ptClasspath :: ![FilePath] }
  deriving (Eq, Show)

data PruneRequest = PruneRequest
  { prTools :: !PruneTools
  , prSupervisor :: !FilePath
  , prAssembledJar :: !FilePath
  , prStageDir :: !FilePath
  , prTimeoutSecs :: !Double
  , prCpuSecs :: !Double
  , prAdapterSecs :: !Double
  , prCaps :: !CaptureCaps
  , prDigest :: DigestProvider
  }

-- | Full Java argv (executable included) and exact captured stage outcomes.
-- Nothing has been published when this value is returned.
data PrunedStage = PrunedStage
  { psStagedJar :: !FilePath
  , psOriginalSha256 :: !String
  , psPrunedSha256 :: !String
  , psValidateArgv :: ![String]
  , psPruneArgv :: ![String]
  , psValidateActualArgv :: !(Maybe [String])
  , psPruneActualArgv :: !(Maybe [String])
  , psAttestOutcome :: !CapturedOutcome
  , psPruneOutcome :: !CapturedOutcome
  , psNativeEvidence :: !(Maybe NativePruneEvidence)
  } deriving (Eq, Show)

-- | Failures retain each attempted Java argv and captured outcome. A Nothing
-- outcome means a synchronous failure before that invocation returned, not a
-- fabricated tool exit. PruneStagedDigest means provider failure/invalid digest,
-- never an independent expected-digest mismatch.
data NativePrunePhase
  = NativeOriginalValidation | NativeExport | NativePlanning
  | NativeApply | NativeStagedValidation
  deriving (Eq, Show)

data NativePruneStep = NativePruneStep
  { npsPhase :: !NativePrunePhase, npsArgv :: ![String]
  , npsActualArgv :: !(Maybe [String])
  , npsOutcome :: !(Maybe CapturedOutcome) }
  deriving (Eq, Show)

data NativePruneEvidence = NativePruneEvidence
  { npePlanner :: !(Maybe (FilePath, String))
  , npeExport :: !(Maybe (FilePath, String))
  , npePlan :: !(Maybe (FilePath, String))
  , npeSteps :: ![NativePruneStep] }
  deriving (Eq, Show)

data PruneFailure
  = PruneUsage !String
  | PruneAttestation ![String] !(Maybe CapturedOutcome) !String
  | PruneFilter ![String] !CapturedOutcome ![String] !(Maybe CapturedOutcome) !String
  | PruneStagedDigest ![String] !CapturedOutcome ![String] !CapturedOutcome !String
  | PruneNative !NativePruneEvidence !String
  deriving (Eq, Show)

-- | Synchronous failures become typed values; genuine async exceptions keep
-- their identity after the existing capture adapter's owned-child cleanup.
runPruneStage :: PolicyBind -> PruneRequest -> IO (Either PruneFailure PrunedStage)
runPruneStage bind req = do
  ready <- sync (prepare req)
  case ready of
    Left why -> pure (Left (PruneUsage why))
    Right (Left why) -> pure (Left (PruneUsage why))
    Right (Right (assembled, staged)) -> attest bind (req {prStageDir = takeDirectory staged}) assembled staged

-- No files are created here. Resolve parent aliases for output identity, keep
-- one exact canonical original spelling for both Java invocations/attestation.
prepare :: PruneRequest -> IO (Either String (FilePath, FilePath))
prepare req = case usage req of
  Left why -> pure (Left why)
  Right () -> do
    assembled <- canonicalizePath (prAssembledJar req)
    stage <- canonicalizePath (prStageDir req)
    src <- getFileStatus assembled
    dir <- getFileStatus stage
    if not (isRegularFile src) || not (isDirectory dir)
      then pure (Left "assembled JAR must be a regular file and stage an existing owned directory")
      else do
        let staged = stage </> "pruned.jar"
        if assembled == staged
          then pure (Left "staged output aliases the original assembled JAR")
          else do
            fresh <- absent staged
            pure ((\() -> (assembled, staged)) <$> fresh)

usage :: PruneRequest -> Either String ()
usage req = do
  mapM_ absolute [ptJava tools, prSupervisor req, prAssembledJar req, prStageDir req]
  unless (not (null (ptClasspath tools))) (Left "empty pruning classpath")
  mapM_ classEntry (ptClasspath tools)
  -- The adapter's own bound must leave the supervisor its full wall window.
  unless (prAdapterSecs req > prTimeoutSecs req)
    (Left "adapter deadline must exceed the supervisor deadline")
  _ <- buildSupervisorArgv (invocation req [])
  let caps = prCaps req
  _ <- validateCap (capStdout caps)
  _ <- validateCap (capStderr caps)
  _ <- validateDrainBound (drainStdout caps)
  _ <- validateDrainBound (drainStderr caps)
  pure ()
  where
    tools = prTools req
    absolute path = unless (isAbsolute path && '\0' `notElem` path)
      (Left "pruning paths must be nonempty absolute NUL-free paths")
    classEntry path = do
      absolute path
      unless (searchPathSeparator `notElem` path)
        (Left "classpath entry contains the platform separator and cannot be represented in -cp")

-- lstat, not doesFileExist: a dangling symlink/directory is existing caller
-- data too. Only ENOENT proves absence; no failure grants deletion rights.
absent :: FilePath -> IO (Either String ())
absent path = do
  seen <- try (getSymbolicLinkStatus path)
  case seen of
    Left err | isDoesNotExistError err -> pure (Right ())
             | otherwise -> pure (Left ("cannot prove staged output absent: " ++ show (err :: IOException)))
    Right _ -> pure (Left "staged output already exists; refusing to overwrite caller data")

invocation :: PruneRequest -> [String] -> SupervisedRequest
invocation req args = SupervisedRequest
  (prSupervisor req) (ptJava (prTools req)) args
  (prTimeoutSecs req) (prCpuSecs req) (prAdapterSecs req)

javaArgs :: PruneRequest -> [String]
javaArgs req = ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-Djava.io.tmpdir=" ++ prStageDir req, "-cp",
  intercalate [searchPathSeparator] (ptClasspath (prTools req))]

-- | Caller-bound per-stage inputs for both prune children. The
-- stage directory itself stays the single writable root (and the
-- forced TMPDIR and child cwd, matching the Java flags); the stage
-- is also an explicit readable path for cwd resolution. The policy file lives
-- in a fresh root because the stage is child-writable. Toolchain
-- reads arrive with the binding; 'Nothing' runs the legacy
-- unsandboxed launch (same canonical-target spelling caveat as
-- 'bracketPolicy'; fixture checks).
pruneStageInputs :: PruneRequest -> [FilePath] -> FilePath -> StageInputs
pruneStageInputs req toolReads pathVar =
  StageInputs
    { readablePaths = prAssembledJar req : ptClasspath (prTools req) ++ toolReads ++ [prStageDir req]
    , writableRoots = [prStageDir req]
    , allowedExecs = [prSupervisor req, ptJava (prTools req), "/usr/bin/env", "/usr/bin/sandbox-exec"]
    , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("HOME", prStageDir req), ("TMPDIR", prStageDir req)]
    }

-- | Bracket one staged policy over both prune children (policy
-- file must exist for both launches) or run legacy. 'Nothing'
-- runs the legacy unsandboxed launch (executables resolve to
-- canonical targets exactly as in the staged path, so only a
-- symlink spelling may differ); any staging or snapshot refusal
-- fails closed as an attestation refusal with the validate argv
-- as evidence, before anything runs.
bracketPolicy
  :: PolicyBind -> PruneRequest -> [String]
  -> (Maybe (StageInputs, FilePath) -> IO (Either PruneFailure PrunedStage))
  -> IO (Either PruneFailure PrunedStage)
bracketPolicy Nothing _ _ callback = callback Nothing
bracketPolicy (Just (Left why)) _ argv _ =
  pure (Left (PruneAttestation argv Nothing ("prune stage environment unavailable: " ++ why)))
bracketPolicy (Just (Right (toolReads, pathVar))) req argv callback = do
  parent <- getTemporaryDirectory
  outcome <- withFreshPolicyRoot parent "prune" $ \dir -> do
    let inputs = pruneStageInputs req toolReads pathVar
    staged <- withStagedPolicy dir inputs $ \pair -> callback (Just pair)
    pure $ case staged of
      Left why -> Left (PruneAttestation argv Nothing why) :: Either PruneFailure PrunedStage
      Right inner -> inner
  pure $ case outcome of
    Left why -> Left (PruneAttestation argv Nothing why)
    Right inner -> inner

-- | Wrap one prune child argv through the staged profile, or keep
-- the bound original request when no policy is staged. The wrapped
-- argv embeds the canonical tool target (the recorded alias stays
-- in the caller's request), so receipts keep tool identity
-- alongside the actual wrapper argv. 'actualFor' names the
-- actually-executed wrapper argv for a receipt: @Just@ the
-- launched @(tool : args)@ when a policy staged the child,
-- @Nothing@ for legacy unstaged launches (where the original argv
-- is what ran, already recorded alongside). Never mislabeled: the
-- wrapper spelling is captured while the profile exists.
actualFor :: Maybe (StageInputs, FilePath) -> SupervisedRequest -> Maybe [String]
actualFor Nothing _ = Nothing
actualFor (Just _) request = Just (srTool request : srToolArgs request)
wrapFor :: Maybe (StageInputs, FilePath) -> PruneRequest -> [String] -> Either String SupervisedRequest
wrapFor Nothing req args = Right (invocation req args)
wrapFor (Just (inputs, profile)) req args =
  case wrapRequestArgv inputs profile (ptJava (prTools req) : args) of
    Left why -> Left ("prune stage policy refused: " ++ why)
    Right [] -> Left "prune stage policy produced empty argv"
    Right (exe : rest) -> Right ((invocation req args) { srTool = exe, srToolArgs = rest })

attest :: PolicyBind -> PruneRequest -> FilePath -> FilePath -> IO (Either PruneFailure PrunedStage)
attest bind req assembled staged = do
  javaT <- resolveExecTarget (ptJava (prTools req))
  supT <- resolveExecTarget (prSupervisor req)
  case (javaT, supT) of
    (Left why, _) -> pure (Left (PruneAttestation [] Nothing ("prune java executable unresolvable: " ++ why)))
    (_, Left why) -> pure (Left (PruneAttestation [] Nothing ("prune supervisor unresolvable: " ++ why)))
    (Right jexe, Right sexec) -> do
      let reqT = req { prTools = (prTools req) { ptJava = jexe }, prSupervisor = sexec }
          args = javaArgs reqT ++ ["ghcjvm.rts.PrePruneValidate", "--jar", assembled]
          argv = jexe : args
      bracketPolicy bind reqT argv $ \mpol ->
        case wrapFor mpol reqT args of
          Left why -> pure (Left (PruneAttestation argv Nothing why))
          Right request -> do
            observed <- sync $ case mpol of
              Nothing -> runCaptured request (prCaps reqT)
              Just _ -> runCapturedIn (takeDirectory staged) request (prCaps reqT)
            case observed of
              Left why -> pure (Left (PruneAttestation argv Nothing why))
              Right captured -> do
                decided <- sync (forceDecision (complete captured >>= attestation assembled))
                case decided of
                  Left why -> pure (Left (PruneAttestation argv (Just captured) why))
                  Right (Left why) -> pure (Left (PruneAttestation argv (Just captured) why))
                  Right (Right sha) ->
                    filterStage mpol reqT assembled staged sha argv captured (actualFor mpol request)

filterStage :: Maybe (StageInputs, FilePath) -> PruneRequest -> FilePath -> FilePath -> String -> [String]
  -> CapturedOutcome -> Maybe [String] -> IO (Either PruneFailure PrunedStage)
filterStage mpol req assembled staged sha validateArgv validated validateActual = do
  let args = javaArgs req ++ ["ghcjvm.compiler.prune.Pruner", "--program", assembled,
        "--out", staged, "--validated-sha256", sha]
      argv = ptJava (prTools req) : args
      failed outcome why = Left (PruneFilter validateArgv validated argv outcome why)
  -- Recheck before the existing Java CLI (which owns the actual write).
  fresh <- sync (absent staged)
  case fresh of
    Left why -> pure (failed Nothing why)
    Right (Left why) -> pure (failed Nothing why)
    Right (Right ()) -> do
      case wrapFor mpol req args of
        Left why -> pure (failed Nothing why)
        Right request -> do
          observed <- sync $ case mpol of
            Nothing -> runCaptured request (prCaps req)
            Just _ -> runCapturedIn (takeDirectory staged) request (prCaps req)
          case observed of
            Left why -> pure (failed Nothing why)
            Right captured -> do
              decided <- sync (evaluate (complete captured))
              case decided of
                Left why -> pure (failed (Just captured) why)
                Right (Left why) -> pure (failed (Just captured) why)
                Right (Right _) -> do
                  output <- sync (checkOutput assembled staged)
                  case output of
                    Left why -> pure (failed (Just captured) why)
                    Right (Left why) -> pure (failed (Just captured) why)
                    Right (Right ()) -> do
                      digest <- sync $ do
                        result <- prDigest req staged
                        -- Force the provider's whole returned digest/reason inside
                        -- the synchronous boundary, not after returning a receipt.
                        _ <- forceDecision result
                        pure result
                      case digest of
                        Left why -> pure (Left (PruneStagedDigest validateArgv validated argv captured why))
                        Right (Left why) -> pure (Left (PruneStagedDigest validateArgv validated argv captured why))
                        Right (Right value)
                          | not (sha256 value) -> pure (Left (PruneStagedDigest validateArgv validated argv captured
                              "staged digest provider did not return 64 lowercase hexadecimal characters"))
                          | otherwise -> pure (Right (PrunedStage staged sha value validateArgv argv
                              validateActual (actualFor mpol request) validated captured Nothing))

-- | Additive, staged-policy-only native planner route. Caller exclusively owns
-- the immutable source and stage and independently binds all tool digests/runtime
-- reads. This source slice does not activate the installed CLI. The reference
-- route remains available, and has no native evidence.
runPruneStageWithNativePlanner :: FilePath -> PolicyBind -> PruneRequest -> IO (Either PruneFailure PrunedStage)
runPruneStageWithNativePlanner helper bind req = do
  start <- getMonotonicTime
  -- Local administrative receipt, never shared/global: policy postchecks and
  -- cleanup may fail after the callback returned. Keep its latest evidence on
  -- those failures too. Genuine async exceptions are rethrown by 'sync'.
  receipt <- newIORef (NativePruneEvidence Nothing Nothing Nothing [])
  nativeProtect receipt $ do
    prepared <- nativePrepare helper bind req
    case prepared of
      Left why -> nativeRefuse receipt why
      Right ctx -> do
        parent <- getTemporaryDirectory
        outcome <- withFreshPolicyRoot parent "native-prune" $ \dir -> do
          staged <- withStagedPolicy dir (nativeInputs ctx) $ \pair ->
            nativeStages start ctx pair receipt
          case staged of
            Left why -> nativeRefuse receipt why
            Right inner -> pure inner
        case outcome of
          Left why -> nativeRefuse receipt why
          Right (Left failure) -> pure (Left failure)
          Right (Right success) -> do
            now <- getMonotonicTime
            if now - start > prTimeoutSecs req || now - start > prAdapterSecs req - 1
              then nativeRefuse receipt "native prune policy cleanup exceeded operation window"
              else pure (Right success)

data NativeCtx = NativeCtx
  { ncHelper :: !FilePath, ncReq :: !PruneRequest
  , ncAssembled :: !FilePath, ncStaged :: !FilePath
  , ncExport :: !FilePath, ncPlan :: !FilePath
  , ncToolReads :: ![FilePath], ncPathVar :: !FilePath }

nativeSourceMaxBytes, nativeTransportMaxBytes :: Integer
nativeSourceMaxBytes = 128 * 1024 * 1024
nativeTransportMaxBytes = 64 * 1024 * 1024

nativeRtsArgs :: [String]
nativeRtsArgs = ["+RTS", "-M384m", "-N1", "-RTS"]

nativePrepare :: FilePath -> PolicyBind -> PruneRequest -> IO (Either String NativeCtx)
nativePrepare helper bind req = case bind of
  Nothing -> pure (Left "native prune requires a staged policy binding")
  Just (Left why) -> pure (Left ("native prune environment unavailable: " ++ why))
  Just (Right (toolReads, pathVar)) -> case usage req of
    Left why -> pure (Left why)
    Right () -> do
      helperResult <- resolveExecTarget helper
      javaResult <- resolveExecTarget (ptJava (prTools req))
      supResult <- resolveExecTarget (prSupervisor req)
      case (helperResult, javaResult, supResult) of
        (Left why, _, _) -> pure (Left why)
        (_, Left why, _) -> pure (Left why)
        (_, _, Left why) -> pure (Left why)
        (Right planner, Right java, Right supervisor)
          | planner `notElem` toolReads -> pure (Left "native planner missing exact caller read binding")
          | otherwise -> do
              assembled <- canonicalizePath (prAssembledJar req)
              stage <- canonicalizePath (prStageDir req)
              src <- getSymbolicLinkStatus assembled
              dir <- getSymbolicLinkStatus stage
              if not (isRegularFile src) || not (isDirectory dir)
                then pure (Left "source must be a regular JAR and stage an owned directory")
                else if fileSize src > fromIntegral nativeSourceMaxBytes
                  then pure (Left "source exceeds 128MiB native-prune bound")
                  else do
                    let staged = stage </> "pruned.jar"
                        exported = stage </> "metadata-export.json"
                        plan = stage </> "metadata-plan.json"
                    fresh <- mapM absent [staged, exported, plan]
                    case [why | Left why <- fresh] of
                      why : _ -> pure (Left why)
                      [] -> pure (Right (NativeCtx planner
                        (req { prTools = (prTools req) { ptJava = java }
                             , prSupervisor = supervisor, prAssembledJar = assembled
                             , prStageDir = stage })
                        assembled staged exported plan toolReads pathVar))

-- | B3: order-preserving set dedupe with 'nub' semantics (first
-- occurrence wins). Small helper, kept out of the per-launch hot
-- path: call sites share this one definition.
dedupeStable :: Ord a => [a] -> [a]
dedupeStable = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

nativeInputs :: NativeCtx -> StageInputs
nativeInputs ctx =
  let base = pruneStageInputs (ncReq ctx) (ncToolReads ctx) (ncPathVar ctx)
  -- B3: order-preserving set dedupe instead of the quadratic 'nub'
  -- scan; first occurrence wins, so tool identity is unchanged.
  in base { readablePaths = dedupeStable (ncHelper ctx : readablePaths base)
          , allowedExecs = dedupeStable (ncHelper ctx : allowedExecs base) }

nativeRefuse :: IORef NativePruneEvidence -> String -> IO (Either PruneFailure a)
nativeRefuse receipt why = do
  ev <- readIORef receipt
  pure (Left (PruneNative ev why))

nativeProtect :: IORef NativePruneEvidence -> IO (Either PruneFailure a) -> IO (Either PruneFailure a)
nativeProtect receipt action = do
  result <- sync action
  case result of
    Left why -> nativeRefuse receipt why
    Right inner -> pure inner

andThen :: IO (Either PruneFailure a) -> (a -> IO (Either PruneFailure b)) -> IO (Either PruneFailure b)
andThen action next = do
  result <- action
  case result of
    Left why -> pure (Left why)
    Right value -> next value

-- Every child reserves the SAME existing capture tail (10s cancel/reap,
-- 5s drain join, two 1s collection backstops) plus 1s final margin. Neither
-- work nor hard deadline is restarted after a stage or a refusal.
nativeClip :: Double -> PruneRequest -> Double -> Either String (Double, Double)
nativeClip start req now = do
  let work = prTimeoutSecs req - (now - start) - 18
      hard = prAdapterSecs req - (now - start) - 18
  unless (work > 0 && hard >= minAdapterSecs && hard > work)
    (Left "native prune operation has no remaining window above reserves/floors")
  pure (work, hard)

keptBytes :: Either CaptureFailure DrainOutcome -> Int
keptBytes (Left failure) = length (doKept (cfPartial failure))
keptBytes (Right bytes) = length (doKept bytes)

nativeLaunch :: Double -> NativeCtx -> (StageInputs, FilePath)
  -> IORef NativePruneEvidence -> NativePrunePhase -> [String]
  -> IO (Either PruneFailure NativePruneStep)
nativeLaunch start ctx (inputs, profile) receipt phase argv = nativeProtect receipt $ do
  ev <- readIORef receipt
  now <- getMonotonicTime
  let req = ncReq ctx
      originalCaps = prCaps req
      captures = [captured | step <- npeSteps ev, Just captured <- [npsOutcome step]]
      leftOut = capStdout originalCaps - sum (map (keptBytes . coStdout) captures)
      leftErr = capStderr originalCaps - sum (map (keptBytes . coStderr) captures)
  case nativeClip start req now of
    Left why -> nativeRefuse receipt why
    Right (work, hard)
      | leftOut <= 0 || leftErr <= 0 -> nativeRefuse receipt "native prune aggregate capture allowance exhausted"
      | otherwise -> do
          let attempted = NativePruneStep phase argv Nothing Nothing
              save step = modifyIORef' receipt (\v -> v { npeSteps = npeSteps ev ++ [step] })
          save attempted
          case wrapRequestArgv inputs profile argv of
            Left why -> nativeRefuse receipt why
            Right [] -> nativeRefuse receipt "native prune policy produced empty argv"
            Right (exe : args) -> do
              let launched = attempted { npsActualArgv = Just (exe : args) }
                  request = (invocation req [])
                    { srTool = exe, srToolArgs = args, srTimeoutSecs = work, srAdapterSecs = hard }
                  caps = originalCaps { capStdout = leftOut, capStderr = leftErr }
              -- Retain actual argv even if launch fails synchronously.
              save launched
              captured <- runCapturedIn (prStageDir req) request caps
              let finished = launched { npsOutcome = Just captured }
              save finished
              case complete captured of
                Left why -> nativeRefuse receipt why
                Right _ -> pure (Right finished)

-- O_EXCL producers and an exclusively owned directory are prerequisites.
-- Before any hash/read/validation, lstat the fixed leaf, bound its size and
-- reject symlinks/hardlinks to any other stage/input/tool artifact.
nativeFile :: NativeCtx -> FilePath -> Integer -> IO (Either String ())
nativeFile ctx path cap = do
  out <- getSymbolicLinkStatus path
  if not (isRegularFile out) || fileSize out > fromIntegral cap
    then pure (Left "native prune output is nonregular or exceeds its byte bound")
    else do
      let req = ncReq ctx
          others = filter (/= path) (dedupeStable
            ([ncAssembled ctx, ncHelper ctx, ncExport ctx, ncPlan ctx, ncStaged ctx,
              ptJava (prTools req), prSupervisor req]
              ++ ptClasspath (prTools req) ++ ncToolReads ctx))
      aliases <- mapM (aliasesOutput out) others
      pure $ if or aliases then Left "native prune output aliases another artifact" else Right ()
  where
    aliasesOutput out other = do
      status <- try (getFileStatus other)
      case status of
        Left err | isDoesNotExistError err -> pure False
                 | otherwise -> throwIO (err :: IOException)
        Right seen -> pure (deviceID out == deviceID seen && fileID out == fileID seen)

nativeDigest :: NativeCtx -> IORef NativePruneEvidence -> FilePath
  -> ((FilePath, String) -> NativePruneEvidence -> NativePruneEvidence)
  -> IO (Either PruneFailure String)
nativeDigest ctx receipt path retain = nativeProtect receipt $ do
  result <- prDigest (ncReq ctx) path >>= forceDecision
  case result of
    Left why -> nativeRefuse receipt why
    Right sha | not (sha256 sha) -> nativeRefuse receipt "native prune provider returned an invalid SHA256"
              | otherwise -> do
                  modifyIORef' receipt (retain (path, sha))
                  pure (Right sha)

nativeCheckFile :: NativeCtx -> IORef NativePruneEvidence -> FilePath -> Integer
  -> IO (Either PruneFailure ())
nativeCheckFile ctx receipt path cap = nativeProtect receipt $ do
  checked <- nativeFile ctx path cap
  case checked of
    Left why -> nativeRefuse receipt why
    Right () -> pure (Right ())

nativeEmptyStage :: Double -> NativeCtx -> (StageInputs, FilePath)
  -> IORef NativePruneEvidence -> NativePrunePhase -> [String]
  -> IO (Either PruneFailure NativePruneStep)
nativeEmptyStage start ctx pair receipt phase argv =
  nativeLaunch start ctx pair receipt phase argv `andThen` \step -> do
    -- The supervised tool is quiet, but raw stderr still includes the one
    -- mandatory C-supervisor success record. Preserve that capture verbatim;
    -- do not strip arbitrary lines or accept a marker with tool diagnostics.
    let empty = case npsOutcome step of
          Just captured -> case complete captured of
            Right [] -> case coStderr captured of
              Right drained -> BS.pack (doKept drained)
                == Encoding.encodeUtf8 (Text.pack supervisorTerminal)
              Left _ -> False
            _ -> False
          Nothing -> False
    if empty then pure (Right step)
      else nativeRefuse receipt "native prune transform emitted unexpected stdout/stderr"

nativeValidateStage :: Double -> NativeCtx -> (StageInputs, FilePath)
  -> IORef NativePruneEvidence -> NativePrunePhase -> FilePath
  -> IO (Either PruneFailure (String, NativePruneStep))
nativeValidateStage start ctx pair receipt phase target =
  nativeLaunch start ctx pair receipt phase argv `andThen` \step -> nativeProtect receipt $ do
    case npsOutcome step of
      Nothing -> nativeRefuse receipt "native prune validator capture missing"
      Just captured -> do
        parsed <- forceDecision (complete captured >>= attestation target)
        case parsed of
          Left why -> nativeRefuse receipt why
          Right sha -> pure (Right (sha, step))
  where
    req = ncReq ctx
    argv = ptJava (prTools req) : javaArgs req ++ ["ghcjvm.rts.PrePruneValidate", "--jar", target]

nativeFresh :: IORef NativePruneEvidence -> FilePath -> IO (Either PruneFailure ())
nativeFresh receipt path = nativeProtect receipt $ do
  result <- absent path
  case result of
    Left why -> nativeRefuse receipt why
    Right () -> pure (Right ())

nativeStages :: Double -> NativeCtx -> (StageInputs, FilePath)
  -> IORef NativePruneEvidence -> IO (Either PruneFailure PrunedStage)
nativeStages start ctx pair receipt =
  nativeDigest ctx receipt (ncHelper ctx) (\item ev -> ev { npePlanner = Just item }) `andThen` \_ ->
  nativeValidateStage start ctx pair receipt NativeOriginalValidation (ncAssembled ctx) `andThen` \(originalSha, validated) ->
  nativeFresh receipt (ncExport ctx) `andThen` \() ->
  nativeEmptyStage start ctx pair receipt NativeExport
    (java ["ghcjvm.compiler.prune.MetadataArchive", "export", "--program", ncAssembled ctx,
           "--validated-sha256", originalSha, "--out", ncExport ctx]) `andThen` \_ ->
  nativeCheckFile ctx receipt (ncExport ctx) nativeTransportMaxBytes `andThen` \() ->
  nativeDigest ctx receipt (ncExport ctx) (\item ev -> ev { npeExport = Just item }) `andThen` \_ ->
  nativeFresh receipt (ncPlan ctx) `andThen` \() ->
  nativeEmptyStage start ctx pair receipt NativePlanning
    (ncHelper ctx : nativeRtsArgs ++ ["--export", ncExport ctx, "--out", ncPlan ctx]) `andThen` \_ ->
  nativeCheckFile ctx receipt (ncPlan ctx) nativeTransportMaxBytes `andThen` \() ->
  nativeDigest ctx receipt (ncPlan ctx) (\item ev -> ev { npePlan = Just item }) `andThen` \_ ->
  nativeFresh receipt (ncStaged ctx) `andThen` \() ->
  nativeEmptyStage start ctx pair receipt NativeApply
    (java ["ghcjvm.compiler.prune.MetadataArchive", "apply", "--program", ncAssembled ctx,
           "--validated-sha256", originalSha, "--plan", ncPlan ctx, "--out", ncStaged ctx]) `andThen` \applied ->
  nativeCheckFile ctx receipt (ncStaged ctx) nativeSourceMaxBytes `andThen` \() ->
  nativeValidateStage start ctx pair receipt NativeStagedValidation (ncStaged ctx) `andThen` \(stagedSha, _) ->
  nativeDigest ctx receipt (ncStaged ctx) (\_ ev -> ev) `andThen` \finalSha ->
  if finalSha /= stagedSha
    then nativeRefuse receipt "final provider digest differs from staged-validation SHA"
    else do
      now <- getMonotonicTime
      ev <- readIORef receipt
      if now - start > prTimeoutSecs req || now - start > prAdapterSecs req - 1
        then nativeRefuse receipt "native prune final receipt exceeded operation window"
        else case (npsOutcome validated, npsOutcome applied) of
          (Just validatedCapture, Just appliedCapture) -> pure (Right
            (PrunedStage (ncStaged ctx) originalSha finalSha
              (npsArgv validated) (npsArgv applied)
              (npsActualArgv validated) (npsActualArgv applied)
              validatedCapture appliedCapture (Just ev)))
          _ -> nativeRefuse receipt "native prune completed without required captures"
  where
    req = ncReq ctx
    java args = ptJava (prTools req) : javaArgs req ++ args

-- No synthetic success for a missing output, symlink, or hard-link to the
-- original. The fixed owned-stage leaf is never a final publication path.
checkOutput :: FilePath -> FilePath -> IO (Either String ())
checkOutput assembled staged = do
  out <- getSymbolicLinkStatus staged
  src <- getFileStatus assembled
  pure $ if not (isRegularFile out)
    then Left "pruner did not produce a regular unaliased staged file"
    else if deviceID out == deviceID src && fileID out == fileID src
      then Left "pruner output aliases the original assembled file"
      else Right ()

-- ProcOk alone is insufficient: neither stream may have lost bytes, failed,
-- hit its drain bound, or been abandoned before EOF. Both complete captures
-- remain in the success/failure receipt, including nonempty diagnostics.
complete :: CapturedOutcome -> Either String [Word8]
complete captured = do
  unless (coProc captured == ProcOk) (Left ("pruning process did not succeed: " ++ show (coProc captured)))
  out <- stream (coStdout captured)
  _ <- stream (coStderr captured)
  pure (doKept out)
  where
    stream (Left why) = Left ("pruning diagnostics unavailable: " ++ show why)
    stream (Right bytes)
      | doCapped bytes || doHitDrainBound bytes || not (doEOF bytes)
          || doDrained bytes /= 0 || doTotal bytes /= length (doKept bytes) =
          Left "pruning diagnostics incomplete or over cap"
      | otherwise = Right bytes

-- One complete structured stdout record, not a regex/junk-line search and
-- never stderr. Duplicate REQUIRED keys refuse; unrelated fields are ignored.
attestation :: FilePath -> [Word8] -> Either String String
attestation assembled bytes = do
  text <- either (Left . ("attestation is not UTF-8: " ++) . show) Right
    (Encoding.decodeUtf8' (BS.pack bytes))
  value <- parseJson (Text.unpack text)
  case value of
    JObj fields -> do
      valid <- unique "validated" fields
      path <- unique "jar" fields
      hash <- unique "sha256" fields
      unless (valid == JBool True) (Left "attestation does not say validated:true")
      unless (path == JStr assembled) (Left "attestation jar is not the exact assembled path")
      case hash of
        JStr result | sha256 result -> Right result
        _ -> Left "attestation SHA must be 64 lowercase hexadecimal characters"
    _ -> Left "attestation is not a JSON object"
  where
    unique key fields = case [value | (name, value) <- fields, name == key] of
      [value] -> Right value
      _ -> Left ("attestation requires exactly one " ++ key)

-- B3: range dispatch instead of an 'elem' scan over the hex
-- spelling per digest character. See Note [B3 Native Driver Remaining Perf].
sha256 :: String -> Bool
sha256 value = length value == 64 && all isHexLower value
  where
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

forceDecision :: Either String String -> IO (Either String String)
forceDecision result = do
  _ <- evaluate (either forceString forceString result)
  pure result
  where
    forceString = foldr (\char rest -> char `seq` rest) ()

-- No process/pid ownership is duplicated here. The capture adapter owns its
-- cleanup; this boundary only classifies synchronous caller/provider/IO errors.
sync :: IO a -> IO (Either String a)
sync action = do
  result <- try (action >>= evaluate)
  case result of
    Right value -> pure (Right value)
    Left err -> case fromException err :: Maybe SomeAsyncException of
      Just _ -> throwIO (err :: SomeException)
      Nothing -> pure (Left (show err))
