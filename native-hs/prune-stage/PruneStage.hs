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
  ) where

import Capture (DrainOutcome (..), validateCap, validateDrainBound)
import Control.Exception
  ( IOException, SomeAsyncException, SomeException, evaluate, fromException
  , throwIO, try )
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Word (Word8)
import InstalledResources (DigestProvider)
import Jstg.Json (JVal (..), parseJson)
import ProcAdapter
  ( ProcOutcome (..), SupervisedRequest (..), buildSupervisorArgv )
import SupervisedCapture
  ( CaptureCaps (..), CapturedOutcome (..), runCaptured )
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory, (</>), isAbsolute, searchPathSeparator)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( deviceID, fileID, getFileStatus, getSymbolicLinkStatus, isDirectory
  , isRegularFile )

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
  , psAttestOutcome :: !CapturedOutcome
  , psPruneOutcome :: !CapturedOutcome
  } deriving (Eq, Show)

-- | Failures retain each attempted Java argv and captured outcome. A Nothing
-- outcome means a synchronous failure before that invocation returned, not a
-- fabricated tool exit. PruneStagedDigest means provider failure/invalid digest,
-- never an independent expected-digest mismatch.
data PruneFailure
  = PruneUsage !String
  | PruneAttestation ![String] !(Maybe CapturedOutcome) !String
  | PruneFilter ![String] !CapturedOutcome ![String] !(Maybe CapturedOutcome) !String
  | PruneStagedDigest ![String] !CapturedOutcome ![String] !CapturedOutcome !String
  deriving (Eq, Show)

-- | Synchronous failures become typed values; genuine async exceptions keep
-- their identity after the existing capture adapter's owned-child cleanup.
runPruneStage :: PruneRequest -> IO (Either PruneFailure PrunedStage)
runPruneStage req = do
  ready <- sync (prepare req)
  case ready of
    Left why -> pure (Left (PruneUsage why))
    Right (Left why) -> pure (Left (PruneUsage why))
    Right (Right (assembled, staged)) -> attest (req {prStageDir = takeDirectory staged}) assembled staged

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

attest :: PruneRequest -> FilePath -> FilePath -> IO (Either PruneFailure PrunedStage)
attest req assembled staged = do
  let args = javaArgs req ++ ["ghcjvm.rts.PrePruneValidate", "--jar", assembled]
      argv = ptJava (prTools req) : args
  observed <- sync (runCaptured (invocation req args) (prCaps req))
  case observed of
    Left why -> pure (Left (PruneAttestation argv Nothing why))
    Right captured -> do
      decided <- sync (forceDecision (complete captured >>= attestation assembled))
      case decided of
        Left why -> pure (Left (PruneAttestation argv (Just captured) why))
        Right (Left why) -> pure (Left (PruneAttestation argv (Just captured) why))
        Right (Right sha) -> filterStage req assembled staged sha argv captured

filterStage :: PruneRequest -> FilePath -> FilePath -> String -> [String]
  -> CapturedOutcome -> IO (Either PruneFailure PrunedStage)
filterStage req assembled staged sha validateArgv validated = do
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
      observed <- sync (runCaptured (invocation req args) (prCaps req))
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
                      | otherwise -> pure (Right (PrunedStage staged sha value validateArgv argv validated captured))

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

sha256 :: String -> Bool
sha256 value = length value == 64 && all (`elem` "0123456789abcdef") value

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
