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
--    live in one of the discovered qualified frontend tool
--    directories ('frontendToolsDirs'). An unbound tool --
--    @\/bin\/true@ standing in for the frontend, a historical
--    binary from elsewhere -- refuses BEFORE anything runs, so a
--    cached or foreign document can never be validated as this
--    run's product.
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
-- 7. Strict binary bounded read of the fresh output: symlink-safe
--    open ('O_NOFOLLOW'), regular-file kind check, size bound
--    enforced BEFORE reading, fully-forced strict-UTF-8 decode
--    (same discipline as the encoder's reader: undecodable bytes
--    refuse loudly, never mojibake). Byte length is exact UTF-8
--    bytes (not 'length' chars) and the same validated text is
--    what gets published (UTF-8 decode-then-encode is
--    byte-identical on well-formed input).
-- 8. 'FullValidation.validatePipeline' over the produced bytes
--    (canonical\/schema\/header\/all slices\/composed barriers).
--    Anything but 'Pass' refuses with the refusing stage.
-- 9. 'AtomicOutput.withAtomicOutput' publishes the admitted bytes:
--    observers see old or complete bytes, never partial; a publish
--    failure leaves any previous output intact.
--
-- Failure discipline: every SYNCHRONOUS failure becomes a
-- 'PipelineFailure'; genuine async cancels propagate (a killed
-- caller stays killed) after owned cleanup.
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
  ) where

import qualified AtomicOutput
import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import Control.Exception
  ( AsyncException
  , IOException
  , SomeException
  , catch
  , fromException
  , throwIO
  , try
  )
import qualified FullValidation
import InstalledResources
  ( DigestProvider
  , DiscoveredResources
  , ResourceRefusal (..)
  , discoverInstalledResources
  , frontendToolsDirs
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
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory)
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
runPipeline req = do
  result <- try (runStages req) :: IO (Either SomeException (Either PipelineFailure PipelineSuccess))
  case result of
    Right outcome -> return outcome
    Left err -> case fromAsync err of
      Just async -> throwIO async
      Nothing ->
        return (Left (PublishFailed (plPublish req) ("pipeline internal failure: " ++ show err)))

-- | The nine stages in order; the first refusal wins.
runStages :: PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runStages req = do
  discovered <- discoverInstalledResources (plHome req)
  case discovered of
    Left refusal -> return (Left (DiscoveryFailed refusal))
    Right disco -> do
      snapshots <- verifyResourceDigests (plDigestProvider req) disco
      case snapshots of
        Left refusal -> return (Left (IntegrityFailed refusal))
        Right snaps -> case ResourceAdmission.admitResources disco snaps of
          Left refusal -> return (Left (AdmissionFailed refusal))
          Right admitted -> case bindTool disco (srTool (plFrontend req)) of
            Left why -> return (Left (ToolUnbound (srTool (plFrontend req)) why))
            Right tool -> do
              fresh <- checkAbsent (plJstgOut req)
              case fresh of
                Left why -> return (Left (JstgNotFresh (plJstgOut req) why))
                Right () -> do
                  captured <- runCaptured (plFrontend req) (plCaps req)
                  case coProc captured of
                    ProcOk -> do
                      -- Migration-blocking read transport: the frozen
                      -- 'BoundedInput' helper owns symlink-safe open,
                      -- regular-file kind, cap+1 bounded read, and
                      -- strict UTF-8 via established boot libs. The
                      -- owned-producer-regular-file precondition is
                      -- the caller's (freshness above + single
                      -- driver); no false TOCTOU claim here.
                      input <- readBoundedInput (plMaxJstgBytes req) (plJstgOut req)
                      case input of
                        Left failure ->
                          return (Left (JstgUnreadable (plJstgOut req) (show failure)))
                        Right bounded ->
                          let content = decodedText bounded
                              nBytes = byteCount bounded
                           in case FullValidation.validatePipeline (plSchema req) content of
                                Pass -> case buildSupervisorArgv (plFrontend req) of
                                  -- Unreachable in practice: the same
                                  -- pure builder already succeeded
                                  -- inside the run above. Kept total
                                  -- (no 'error'): the observed
                                  -- outcome stands, receipt or not.
                                  Left _ -> return (Left (FrontendFailed captured))
                                  Right argv -> do
                                    published <- tryPublish (plPublish req) content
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
                                verdict ->
                                  return (Left (ValidationFailed (refusingStage (plSchema req) content) verdict))
                    _ -> return (Left (FrontendFailed captured))

-- | Bind the requested tool to the discovered qualified frontend
-- installation: absolute path inside one of the qualified tool
-- directories. Anything else (relative, elsewhere, unlisted)
-- refuses before anything runs.
bindTool :: DiscoveredResources -> FilePath -> Either String FilePath
bindTool disco tool
  | not (isAbsolutePath tool) =
      Left "frontend tool path is not absolute; refusing unbound tool"
  | takeDirectory tool `elem` frontendToolsDirs disco = Right tool
  | otherwise =
      Left
        ("frontend tool is outside the discovered qualified tool directories "
          ++ show (frontendToolsDirs disco)
          ++ "; refusing unbound tool"
        )
  where
    isAbsolutePath :: FilePath -> Bool
    isAbsolutePath (c : _) = c == '/'
    isAbsolutePath [] = False

-- | Freshness: the declared producer output must be ABSENT before
-- the run, so a cached file can never pass as this run's product.
-- An unreadable check refuses closed (fail closed, never assume
-- absent).
checkAbsent :: FilePath -> IO (Either String ())
checkAbsent path = do
  exists <- doesFileExist path `catch` handleIO
  if exists
    then return (Left "producer output already exists before the run; refusing cached file")
    else return (Right ())
  where
    handleIO :: IOException -> IO Bool
    handleIO _ = return True

-- Produced-output reading is delegated ENTIRELY to the frozen
-- 'BoundedInput' helper ('readBoundedInput' owns symlink-safe
-- open, regular-file kind, cap+1 bounded read, and strict UTF-8
-- via established boot libs). No local read reimplementation
-- exists in this module by design.
