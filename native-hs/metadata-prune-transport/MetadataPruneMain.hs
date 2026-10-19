{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded private metadata-plan CLI. Success writes only the requested file.
module MetadataPruneMain (main, outputAbsent, publishStagedNoReplace) where

import BoundedInput
  ( BoundedInput (..), InputFailure, readBoundedInput )
import Control.Exception
  ( IOException, SomeAsyncException, SomeException, bracketOnError, catch
  , displayException, evaluate, finally, fromException, throwIO, try )
import qualified Data.ByteString as BS
import MetadataPruneTransport
  ( decodeTransportOuter, decodeTransportInner, planTransportReachability
  , renderTransportPlan, forceTransportOuter, forceTransportParsed
  , forceTransportPlanned, forceTransportBytes
  , planMetadataTransport, transportFileCap )
import MetadataPruneTiming
  ( TimingLog, newTimingLog, parseTimingFlag, emitTiming, timedPhase )
import System.Directory (removeFile)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, takeFileName, (<.>))
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (createLink, getSymbolicLinkStatus)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--export", exportPath, "--out", outputPath] -> runExport exportPath outputPath
    _ -> do
      hPutStrLn stderr "usage: MetadataPruneMain --export FILE --out FILE"
      exitWith (ExitFailure 2)

runExport :: FilePath -> FilePath -> IO ()
runExport exportPath outputPath = do
  timingEnv <- lookupEnv "GHC_JVM_METADATA_PRUNE_TIMINGS"
  timing <- if parseTimingFlag timingEnv then Just <$> newTimingLog else pure Nothing
  outcome <- try (execute timing exportPath outputPath)
    :: IO (Either SomeException (Either String ()))
  case outcome of
    Left exception -> case fromException exception :: Maybe SomeAsyncException of
      Just asyncException -> throwIO asyncException
      Nothing -> emitTiming timing >> refuse (displayException exception)
    Right (Left why) -> emitTiming timing >> refuse why
    Right (Right ()) -> emitTiming timing

execute :: Maybe TimingLog -> FilePath -> FilePath -> IO (Either String ())
execute timing exportPath outputPath = do
  fresh <- outputAbsent outputPath
  case fresh of
    Left why -> pure (Left why)
    Right () -> do
      input <- timedPhase timing "read" 0 classifyRead
        (readBoundedInput transportFileCap exportPath)
      case input of
        Left failure -> pure (Left (renderInputFailure failure))
        Right (BoundedInput bytes _ _) -> do
          planned <- case timing of
            Nothing -> pure (planMetadataTransport bytes)
            Just logValue -> runTimedPlan logValue bytes
          case planned of
            Left why -> pure (Left why)
            Right planBytes -> do
              let byteCount = toInteger (BS.length planBytes)
              _ <- timedPhase timing "publish" byteCount (const ("published", byteCount))
                (writeFreshNoReplace outputPath planBytes)
              pure (Right ())
  where
    classifyRead result = case result of
      Left _ -> ("refused", 0)
      Right (BoundedInput bytes _ _) -> ("ok", toInteger (BS.length bytes))
runTimedPlan :: TimingLog -> BS.ByteString -> IO (Either String BS.ByteString)
runTimedPlan timing bytes = do
  let inputSize = toInteger (BS.length bytes)
  outer <- timedPhase (Just timing) "outer_parse" inputSize classifyOuter
    (forceStage forceTransportOuter (pure (decodeTransportOuter bytes)))
  case outer of
    Left why -> pure (Left why)
    Right outerValue -> do
      parsed <- timedPhase (Just timing) "inner_parse" inputSize classifyParsed
        (forceStage forceTransportParsed (pure (decodeTransportInner outerValue)))
      case parsed of
        Left why -> pure (Left why)
        Right parsedValue -> do
          planned <- timedPhase (Just timing) "reachability_filter" inputSize classifyPlanned
            (forceStage forceTransportPlanned
              (pure (planTransportReachability parsedValue)))
          case planned of
            Left why -> pure (Left why)
            Right plannedValue -> timedPhase (Just timing) "render_output" inputSize
              classifyBytes (forceStage forceTransportBytes
                (pure (renderTransportPlan plannedValue)))
  where
    classifyOuter result = stageOutcome "parsed" result
    classifyParsed result = stageOutcome "validated" result
    classifyPlanned result = stageOutcome "planned" result
    classifyBytes result = case result of
      Left _ -> ("refused", 0)
      Right output -> ("rendered", toInteger (BS.length output))

stageOutcome :: String -> Either String a -> (String, Integer)
stageOutcome success result = case result of
  Left _ -> ("refused", 0)
  Right _ -> (success, 0)

-- Force only in the opt-in timed path. The pure public API and default CLI
-- continue to use the same unfurled stage composition.
forceStage :: (Either String a -> Integer) -> IO (Either String a) -> IO (Either String a)
forceStage measure action = do
  result <- action
  _ <- evaluate (measure result)
  pure result

outputAbsent :: FilePath -> IO (Either String ())
outputAbsent path = do
  found <- try (getSymbolicLinkStatus path >> pure ()) :: IO (Either IOException ())
  pure $ case found of
    Left errorValue
      | isDoesNotExistError errorValue -> Right ()
      | otherwise -> Left ("cannot establish fresh output path: " ++ show errorValue)
    Right () -> Left "output path already exists; refusing to overwrite caller data"

-- | Atomically publish a staged file as a hard link. Unlike rename, link
-- creation fails if another process creates the destination after the
-- initial absence check, so the winner is never replaced. The staging file
-- must share the destination directory/filesystem; cleanup attempts to unlink
-- it and ignores unlink I/O failures.
publishStagedNoReplace :: FilePath -> FilePath -> IO ()
publishStagedNoReplace staging destination =
  createLink staging destination `finally` removeStage
  where
    removeStage = removeFile staging `catch` (\(_ :: IOException) -> pure ())

writeFreshNoReplace :: FilePath -> BS.ByteString -> IO ()
writeFreshNoReplace destination bytes =
  bracketOnError acquire release $ \(staging, handle) -> do
    BS.hPut handle bytes
    hClose handle
    publishStagedNoReplace staging destination
  where
    directory = let parent = takeDirectory destination
      in if null parent then "." else parent
    acquire = openBinaryTempFile directory (takeFileName destination <.> "staging")
    release (staging, handle) = do
      hClose handle `catch` (\(_ :: IOException) -> pure ())
      removeFile staging `catch` (\(_ :: IOException) -> pure ())

renderInputFailure :: InputFailure -> String
renderInputFailure = ("cannot read export: " ++) . show

refuse :: String -> IO a
refuse why = do
  hPutStrLn stderr ("metadata-prune-transport: refused: " ++ why)
  exitWith (ExitFailure 1)
