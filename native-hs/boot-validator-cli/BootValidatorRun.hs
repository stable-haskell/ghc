-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Supervised all-boot-Java validation consumer (CURRENT INTERMEDIATE).
--
-- This is the CURRENT-profile intermediate route for boot documents the
-- native 1MiB envelope cannot read: one supervised ValidatorCli invocation
-- over immutable snapshots, with contract pinning before validation and
-- exact ordered coverage after. Native in-envelope verdicts stay
-- authoritative: this consumer never runs after a native failure to make
-- it pass, and native 'Fail'/'Uncovered' never reach it as inputs.
-- Goal29 native-equivalent validation and Goal30 stay UNSATISFIED; this
-- helper is not final completion and claims no verdict parity.
--
-- Caller prerequisites: the exact R5-built validator/compiler artifacts
-- bound by path (installed resource-relative libexec/ghc-jvm/jvm/*.jar,
-- never historical tmp), the supervisor binary, a same-envelope-or-tighter
-- Java deadline below the supervisor timeout, bounded capture caps, the
-- ordered document list with expected SHA-256 hex, and a digest provider
-- for pre/post immutability checks. Snapshots are content-addressed by
-- digest (pre must equal the index expectation, post must equal pre); no
-- copies are retained and no receipt is minted, migrated or spoofed.
-- The executor inherits nothing sensitive: the tool runs under
-- /usr/bin/env -i with an explicit LC_ALL=C and caller PATH only.
module BootValidatorRun
  ( RunInput (..)
  , RunRefusal (..)
  , runBootValidation
  ) where

import BootValidatorCli (CliContract (..), DocVerdict (..), ExitMeaning (..), aggregateResults, buildLaunchArgv, deadlineFits, dropTrailingEmpty, firstRefusalRow, parseResultLine, parseVersionLine)
import BootValidatorLaunch (LaunchSpec (..), buildVersionArgv)
import Control.Exception (IOException, catch)
import Data.Char (chr)
import Data.Word (Word8)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture (CaptureCaps, CapturedOutcome (..), runCaptured)
import Capture (CaptureFailure (..), DrainOutcome (..))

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
  , riDocs :: ![(FilePath, String)]
  , riDigest :: !(FilePath -> IO (Either String String))
  }

-- | Typed refusals. A Java-side verdict against a document is carried with
-- the exact rule/path/message the CLI reported; anything else is executor,
-- contract, coverage or immutability evidence, never a verdict.
data RunRefusal
  = RunContract !String
  | RunDeadline !String
  | RunVersionPin !String
  | RunDigest !FilePath !String
  | RunCoverage !String
  | RunJavaRefused !FilePath !String !String !String
  | RunJavaTimeout
  | RunExecutor !String
  deriving (Eq, Show)

-- | One supervised version-pin plus one supervised validation run.
-- Documents past the first immutability break are never launched; the CLI
-- runs at most twice total (pin, then validation).
runBootValidation :: RunInput -> IO (Either RunRefusal ())
runBootValidation input
  | not (deadlineFits (cliDeadlineMs (riContract input)) (riTimeoutSecs input)) =
      return (Left (RunDeadline "java deadline must be strictly below the supervisor timeout"))
  | null (riDocs input) = return (Left (RunContract "at least one document is required"))
  | otherwise = do
      pinned <- runVersionPin input
      case pinned of
        Left refusal -> return (Left refusal)
        Right () -> do
          pre <- checkDigests input (riDocs input)
          case pre of
            Left refusal -> return (Left refusal)
            Right hashed -> runValidation input hashed

runVersionPin :: RunInput -> IO (Either RunRefusal ())
runVersionPin input = do
  outcome <- runToolArgs input (buildVersionArgv (riLaunch input))
  case outcome of
    Left refusal -> return (Left refusal)
    Right (code, text) ->
      case (code, dropTrailingEmpty (lines text)) of
        (0, [version]) -> case parseVersionLine (riContract input) version of
          Right () -> return (Right ())
          Left reason -> return (Left (RunVersionPin reason))
        (0, _) -> return (Left (RunVersionPin "version output is not exactly one line"))
        _ -> return (Left (RunVersionPin ("version run exited " ++ show code)))

checkDigests :: RunInput -> [(FilePath, String)] -> IO (Either RunRefusal [(FilePath, String)])
checkDigests input = go
  where
    go [] = return (Right [])
    go ((path, expected) : rest) = do
      actual <- catchDigest (riDigest input path)
      case actual of
        Left reason -> return (Left (RunDigest path ("digest provider failed: " ++ reason)))
        Right sha
          | sha == expected -> do
              tailResult <- go rest
              return ((path, sha) : <$> tailResult)
          | otherwise -> return (Left (RunDigest path "pre-run digest differs from the index expectation"))

catchDigest :: IO (Either String String) -> IO (Either String String)
catchDigest action = action `catch` handler
  where
    handler :: IOException -> IO (Either String String)
    handler err = return (Left ("digest IO failed: " ++ take 256 (show err)))

runValidation :: RunInput -> [(FilePath, String)] -> IO (Either RunRefusal ())
runValidation input hashed = do
  argv <- case buildLaunchArgv (riLaunch input) (riContract input) (map fst hashed) of
    Left reason -> return (Left (RunContract reason))
    Right argv -> return (Right argv)
  case argv of
    Left refusal -> return (Left refusal)
    Right toolArgs -> do
      outcome <- runToolArgs input toolArgs
      case outcome of
        Left refusal -> return (Left refusal)
        Right (code, text) ->
          case parseAll parseResultLine (dropTrailingEmpty (lines text)) of
            Left reason -> return (Left (RunExecutor ("unparsable validator output: " ++ reason)))
            Right verdicts ->
              case aggregateResults code (map fst hashed) verdicts of
                Left reason -> return (Left (RunCoverage reason))
                Right meaning -> settleMeaning input hashed meaning verdicts

parseAll :: (a -> Either String b) -> [a] -> Either String [b]
parseAll _ [] = Right []
parseAll f (x : xs) = case f x of
  Left reason -> Left reason
  Right y -> case parseAll f xs of
    Left reason -> Left reason
    Right ys -> Right (y : ys)

settleMeaning :: RunInput -> [(FilePath, String)] -> ExitMeaning -> [DocVerdict] -> IO (Either RunRefusal ())
settleMeaning input hashed ExitAllValid _ = checkPostDigests input hashed
settleMeaning _ _ (ExitUsage reason) _ = return (Left (RunExecutor reason))
settleMeaning _ _ (ExitNoEvidence reason) _ = return (Left (RunExecutor reason))
settleMeaning _ _ ExitTimeout _ = return (Left RunJavaTimeout)
settleMeaning _ _ ExitRefused verdicts = case firstRefusalRow verdicts of
  Just (DocRefused path rule stage message) -> return (Left (RunJavaRefused path rule stage message))
  _ -> return (Left (RunExecutor "exit refused with no refusal row"))

-- | Post-run immutability: every digest must still match its pre-run value.
checkPostDigests :: RunInput -> [(FilePath, String)] -> IO (Either RunRefusal ())
checkPostDigests input hashed = go hashed
  where
    go [] = return (Right ())
    go ((path, before) : rest) = do
      actual <- catchDigest (riDigest input path)
      case actual of
        Left reason -> return (Left (RunDigest path ("post-run digest failed: " ++ reason)))
        Right sha
          | sha == before -> go rest
          | otherwise -> return (Left (RunDigest path "document changed during validation"))

-- | Run one supervised tool invocation under env -i, returning the exit
-- code and decoded ASCII stdout. Non-ASCII bytes, capture failures and
-- abnormal endings refuse without a verdict.
runToolArgs :: RunInput -> [String] -> IO (Either RunRefusal (Int, String))
runToolArgs input toolArgs = do
  let request = SupervisedRequest
        { srSupervisor = riSupervisor input
        , srTool = riEnvTool input
        , srToolArgs = ["-i", "LC_ALL=C", "PATH=" ++ riPathVar input] ++ toolArgs
        , srTimeoutSecs = riTimeoutSecs input
        , srCpuSecs = riCpuSecs input
        , srAdapterSecs = riAdapterSecs input
        }
  outcome <- runCaptured request (riCaps input)
  case coProc outcome of
    ProcOk -> finishOutcome 0 outcome
    ProcExit code -> finishOutcome code outcome
    ProcTimeout -> return (Left RunJavaTimeout)
    ProcKilled signal -> return (Left (RunExecutor ("tool killed by signal " ++ show signal)))
    ProcRefused reason -> return (Left (RunExecutor ("supervisor refused: " ++ take 256 reason)))

finishOutcome :: Int -> CapturedOutcome -> IO (Either RunRefusal (Int, String))
finishOutcome code outcome = case coStdout outcome of
  Left failure -> return (Left (RunExecutor ("stdout capture failed: " ++ take 256 (show failure))))
  Right drain -> case decodeAscii (doKept drain) of
    Left reason -> return (Left (RunExecutor reason))
    Right text -> return (Right (code, text))

decodeAscii :: [Word8] -> Either String String
decodeAscii bytes
  | all (<= 127) bytes = Right (map (chr . fromIntegral) bytes)
  | otherwise = Left "validator stdout is not pure ASCII"
