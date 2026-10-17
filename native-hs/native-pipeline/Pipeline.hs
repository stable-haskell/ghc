-- SPDX-License-Identifier: Apache-2.0
-- | Compiler-owned native source pipeline: installed discovery,
-- integrity + admission, bounded supervised frontend run,
-- full-validation admission of the produced JSTG, atomic publish.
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
-- 4. 'SupervisedCapture.runCaptured' for the frontend tool run
--    (deadline\/cancel\/reap plus bounded two-stream capture). A
--    non-'ProcOk' outcome refuses with the captured outcome as
--    evidence -- the pipeline never validates output of a tool
--    run it did not observe succeeding.
-- 5. Size-bounded read of the frontend-produced JSTG file
--    ('plMaxJstgBytes'; oversize refuses before reading).
-- 6. 'FullValidation.validatePipeline' over the produced bytes
--    (canonical\/schema\/header\/all slices\/composed barriers).
--    Anything but 'Pass' refuses with the refusing stage.
-- 7. 'AtomicOutput.withAtomicOutput' publishes the admitted bytes:
--    observers see old or complete bytes, never partial; a publish
--    failure leaves any previous output intact.
--
-- 'PipelineSuccess' records the admission evidence (layout home,
-- digest count, carried obligations, captured outcome class,
-- published path). It is NOT driver completion: managed
-- execution, RTS\/JVM behavior, and every production obligation
-- the admission carried stay outside this module.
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
import Control.Exception (SomeException, catch, try)
import qualified FullValidation
import InstalledResources
  ( DigestProvider
  , ResourceRefusal (..)
  , discoverInstalledResources
  , installHome
  , verifyResourceDigests
  )
import Jstg.Json (JVal (..))
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import qualified ResourceAdmission
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory (doesFileExist, getFileSize)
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
  | FrontendFailed !CapturedOutcome
  | JstgUnreadable !FilePath !String
  | ValidationFailed !String !Verdict
  | PublishFailed !FilePath !String
  deriving (Eq, Show)

-- | Admission evidence for one successful run.
data PipelineSuccess = PipelineSuccess
  { psHome :: !FilePath
  , psDigestCount :: !Int
  , psCarriedObligations :: ![String]
  , psJstgBytes :: !Int
  , psPublish :: !FilePath
  }
  deriving (Eq, Show)

-- | Run the full pipeline. Synchronous failures become
-- 'PipelineFailure'; genuine async cancels propagate (same
-- discipline as the supervised seam: a killed caller stays
-- killed).
runPipeline :: PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runPipeline req = do
  result <- try (runStages req) :: IO (Either SomeException (Either PipelineFailure PipelineSuccess))
  case result of
    Right outcome -> return outcome
    Left err -> return (Left (PublishFailed (plPublish req) ("pipeline internal failure: " ++ show err)))

-- | The seven stages in order; the first refusal wins.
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
          Right admitted -> do
            captured <- runCaptured (plFrontend req) (plCaps req)
            case coProc captured of
              ProcOk -> do
                raw <- readBounded (plJstgOut req) (plMaxJstgBytes req)
                case raw of
                  Left why -> return (Left (JstgUnreadable (plJstgOut req) why))
                  Right content -> case FullValidation.validatePipeline (plSchema req) content of
                    Pass -> do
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
                                    (length content)
                                    (plPublish req)
                                )
                            )
                    verdict -> return (Left (ValidationFailed (refusingStage (plSchema req) content) verdict))
              _ -> return (Left (FrontendFailed captured))

-- | Size-bounded file read: missing\/oversize refuses before any
-- byte is read.
readBounded :: FilePath -> Integer -> IO (Either String String)
readBounded path bound = do
  exists <- doesFileExist path
  if not exists
    then return (Left "produced JSTG file is missing")
    else do
      size <- getFileSize path `catch` handleSize
      if size < 0
        then return (Left "produced JSTG file size is unreadable")
        else
          if size > bound
            then return (Left ("produced JSTG file exceeds bound (" ++ show size ++ " > " ++ show bound ++ ")"))
            else Right <$> readFile path
  where
    handleSize :: SomeException -> IO Integer
    handleSize _ = return (-1)

-- | The refusing stage name for diagnostics (same barrier order as
-- the pipeline; later stages never evaluated past refusal).
refusingStage :: JVal -> String -> String
refusingStage schema content =
  case filter (not . isPass . snd) (FullValidation.validatePipelineStages schema content) of
    (name, _) : _ -> name
    [] -> "-"
  where
    isPass :: Verdict -> Bool
    isPass Pass = True
    isPass _ = False

-- | Atomic publish: 'withAtomicOutput' throws on failure, so the
-- publish failure becomes a refusal value with any previous
-- output intact.
tryPublish :: FilePath -> String -> IO (Either String ())
tryPublish final content = do
  result <- try (AtomicOutput.withAtomicOutput final (\tmp -> writeFile tmp content)) :: IO (Either SomeException ())
  case result of
    Right () -> return (Right ())
    Left err -> return (Left ("atomic publish failed (previous output intact): " ++ show err))
