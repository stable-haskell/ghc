{-# LANGUAGE BangPatterns #-}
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
import MetadataPruneCompact
  ( CompactValue, analyzeCompactLinks, compactReachableKeys
  , compactCanonicalSize, parseCompactDocument )
import MetadataPruneEnvelope (EnvelopeValue)
import MetadataPruneMemDiag
  ( BoundaryObservation (..), DocAccount, accountLinkDoc
  , docTransientBytes, memDiagEnvVar
  , parseMemDiagFlag, renderBoundaryLine, renderCumulativeGcLine, renderMemDiagLine
  , sampleCumulative, sumDocAccounts, writeMemDiagLine )
import qualified Data.Set as Set
import qualified Data.Text as Text
import MetadataPruneTransport
  ( TransportOuter
  , decodeTransportOuter, transportLinkValues, transportEntrySized
  , transportLinkSized, forceTransportOuter
  , forceTransportBytes
  , forceStringDeep, forceCompactDeep
  , checkCompactRoundTrip, validateCompactEntry, slimCompactForIndex
  , renderCompactPhase, programShaOf, ensureUniquePaths
  , validateDecodedDocumentSizes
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
      -- Default-off memory diagnostics: same primitives, extra stderr
      -- lines only. The timed path characterizes the shared pipeline for
      -- both CLI modes; the pure normal route stays line-silent.
      memdiagOn <- parseMemDiagFlag <$> lookupEnv memDiagEnvVar
      indexed <- runTimedInner timing inputSize outerValue memdiagOn
      case indexed of
        Left why -> pure (Left why)
        Right (entry, paths, skeletons, copies, sizes, entrySize) -> do
          -- Same staged order as the normal route: per-document size and
          -- duplicate-path validation precede reachability, and the render
          -- pass re-parses each retained owned copy (second decode, parse,
          -- round-trip, filter and render) instead of co-retaining every
          -- link value. Reachability here resolves the graph and key set
          -- only; filtering happens inside the render pass.
          case validateDecodedDocumentSizes (entrySize : sizes) >> ensureUniquePaths paths of
            Left why -> pure (Left why)
            Right () -> do
              -- Detach the small digest before reachability allocates: the
              -- selector thunk retains the whole outer envelope until forced.
              let programSha = programShaOf outerValue
              _ <- evaluate (forceStringDeep programSha)
              keyed <- timedPhase (Just timing) "reachability_filter" inputSize classifyPlanned
                (forceStage forceKeySet
                  (pure (fmap compactReachableKeys (analyzeCompactLinks entry skeletons))))
              case keyed of
                Left why -> pure (Left ("metadata plan refused: " ++ why))
                Right keys -> timedPhase (Just timing) "render_output" inputSize
                  classifyBytes (forceStage forceTransportBytes
                    (pure (renderCompactPhase programSha keys copies)))
  where
    classifyOuter result = stageOutcome "parsed" result
    classifyPlanned result = stageOutcome "planned" result
    classifyBytes result = case result of
      Left _ -> ("refused", 0)
      Right output -> ("rendered", toInteger (BS.length output))

-- | Time each embedded document without changing the pure transport path.
-- Documents are decoded, parsed and round-trip checked one at a time in
-- archive order through the same compact primitives as the normal route.
-- Only the reachability skeleton plus an owned text copy of each validated
-- link is retained: parsed originals are freed as indexing proceeds, and
-- the render pass re-parses the owned copies, exactly as in the normal
-- route.
runTimedInner
  :: TimingLog -> Integer -> TransportOuter -> Bool
  -> IO (Either String (CompactValue, [String], [CompactValue], [(String, Text.Text)], [Integer], Integer))
runTimedInner timing archiveBytes outer memdiagOn = do
  entrySized <- timedDocumentStage timing archiveBytes "entry" "decode_size"
    0 0 snd (pure (transportEntrySized outer))
  case entrySized of
    Left why -> pure (Left why)
    Right (entryText, entrySize) -> do
      -- Own the small entry text before parsing: later stages reference
      -- only this copy, never the outer buffer (as in the normal route).
      let !entryOwned = Text.copy entryText
      entryValue <- timedDocumentStage timing entrySize "entry" "unpack_parse"
        0 0 forceCompactParsed (pure (parseCompactDocument "entry.json" entryOwned))
      case entryValue of
        Left why -> pure (Left why)
        Right parsedEntry -> do
          checkedEntry <- timedDocumentStage timing entrySize "entry" "roundtrip"
            0 0 forceCompactParsed
            (pure (checkCompactRoundTrip "entry.json" entryOwned parsedEntry))
          case checkedEntry of
            Left why -> pure (Left why)
            Right canonicalEntry -> do
              validatedEntry <- timedDocumentStage timing entrySize "entry" "validate_entry"
                0 1 (const 0) $ pure $ do
                  validateCompactEntry canonicalEntry
                  pure canonicalEntry
              case validatedEntry of
                Left why -> pure (Left why)
                Right validEntry -> case transportLinkValues outer of
                  Left why -> pure (Left why)
                  Right rawLinks -> processLinks entrySize validEntry rawLinks 0 1 [] [] [] [] []
  where
    processLinks
      :: Integer -> CompactValue -> [EnvelopeValue] -> Integer -> Integer
      -> [String] -> [CompactValue] -> [(String, Text.Text)] -> [Integer] -> [DocAccount]
      -> IO (Either String (CompactValue, [String], [CompactValue], [(String, Text.Text)], [Integer], Integer))
    processLinks entrySize entry rawLinks ordinal completed paths skeletons copies sizes accounts = case rawLinks of
      [] -> do
        -- Default-off rollup: honest logical size counters plus one
        -- cumulative RTS sample. No residency claim; any failure cause
        -- remains unproven.
        if memdiagOn
          then do
            let (copiesBytes, skelBytes) = sumDocAccounts accounts
            writeMemDiagLine (renderMemDiagLine "index_retained" copiesBytes skelBytes)
            writeMemDiagLine
              (renderBoundaryLine
                (BoundaryObservation "index_retained" archiveBytes copiesBytes copiesBytes skelBytes))
            emitCumulative "index_retained"
          else pure ()
        pure (Right (entry, reverse paths, reverse skeletons, reverse copies, reverse sizes, entrySize))
      rawLink : rest -> do
        let label = "link" ++ show ordinal
            linkCompleted = completed
        _ <- if memdiagOn
          then do
            writeMemDiagLine
              (renderBoundaryLine (BoundaryObservation ("pre_decode:" ++ label) archiveBytes 0 0 0))
            -- Cumulative sample BEFORE the failing decode: if decode_size
            -- dies here, this is the last RTS observation on stderr.
            emitCumulative ("pre_decode:" ++ label)
          else pure ()
        sized <- timedDocumentStage timing archiveBytes label "decode_size"
          linkCompleted linkCompleted (\(_, _, size) -> size)
          (pure (transportLinkSized rawLink))
        case sized of
          Left why -> pure (Left why)
          Right (path, linkText, linkSize) -> do
            -- Own the per-link text before parsing so the retained copy
            -- and skeleton never pin the outer buffer (as indexPass does).
            let !owned = Text.copy linkText
            parsed <- timedDocumentStage timing linkSize label "unpack_parse"
              linkCompleted linkCompleted forceCompactParsed
              (pure (parseCompactDocument ("link " ++ path) owned))
            case parsed of
              Left why -> pure (Left why)
              Right linkParsed -> do
                checked <- timedDocumentStage timing linkSize label "roundtrip"
                  linkCompleted (linkCompleted + 1) forceCompactParsed
                  (pure (checkCompactRoundTrip ("link " ++ path) owned linkParsed))
                case checked of
                  Left why -> pure (Left why)
                  Right link -> do
                    let skeleton = slimCompactForIndex link
                    _ <- evaluate (forceCompactDeep skeleton `seq` forceStringDeep path)
                    accounts' <- accountDiag label path linkSize skeleton accounts
                    processLinks entrySize entry rest (ordinal + 1)
                      (linkCompleted + 1) (path : paths) (skeleton : skeletons)
                      ((path, owned) : copies) (linkSize : sizes) accounts'
    -- Default-off per-link account: skeleton bytes are measured exactly
    -- from the retained skeleton, so the rollup needs no estimates.
    accountDiag _ _ _ _ prior
      | not memdiagOn = pure prior
    accountDiag label _ linkSize skeleton prior = do
      let skelSize = either (const 0) id (compactCanonicalSize skeleton)
          account = accountLinkDoc linkSize linkSize skelSize linkSize
      writeMemDiagLine (renderMemDiagLine ("link:" ++ label) linkSize (docTransientBytes account))
      writeMemDiagLine
        (renderBoundaryLine
          (BoundaryObservation ("link:" ++ label) linkSize linkSize linkSize skelSize))
      emitCumulative ("link:" ++ label)
      pure (account : prior)
    -- One opt-in RTS sample next to the boundary lines: cumulative
    -- allocation and GC counts plus the most-recent-GC snapshot, or an
    -- explicit unavailable marker when RTS stats are disabled (no
    -- @+RTS -T@). Never zero-filled, never a residency claim.
    emitCumulative phase = do
      sample <- sampleCumulative
      case sample of
        Just counters -> writeMemDiagLine (renderCumulativeGcLine counters)
        Nothing -> writeMemDiagLine
          ("metadata-prune-memdiag: cumulative unavailable phase=" ++ phase)

timedDocumentStage
  :: TimingLog -> Integer -> String -> String -> Integer -> Integer -> (a -> Integer)
  -> IO (Either String a) -> IO (Either String a)
timedDocumentStage timing inputBytes document stage completedBefore completedAfter outputSize action =
  timedPhase (Just timing) ("inner_doc_" ++ document ++ "_" ++ stage) inputBytes classify
    (forceStage measureDocument action)
  where
    classify result = case result of
      Left _ -> ("refused_completed_docs=" ++ show completedBefore, 0)
      Right value -> ("ok_completed_docs=" ++ show completedAfter, outputSize value)
    measureDocument result = case result of
      Left why -> toInteger (length why)
      Right value -> outputSize value

-- | Measure a compact parse for a timed stage: the validated value is
-- deeply forced (so the stage owns its work and releases its input
-- text) and reports no extra bytes here. Refusals never reach this
-- measure: 'timedDocumentStage' reports their diagnostic length.
forceCompactParsed :: CompactValue -> Integer
forceCompactParsed value = forceCompactDeep value `seq` 0

-- | Demand a resolved reachable-key set in the timed reachability stage so
-- the index maps are released before the render pass allocates its output.
-- Keys are already fully evaluated character strings; 'Set.size' owns the
-- set spine exactly as the timed phase owns the stage.
forceKeySet :: Either String (Set.Set String) -> Integer
forceKeySet (Left why) = toInteger (length why)
forceKeySet (Right keys) = toInteger (Set.size keys)

stageOutcome :: String -> Either String a -> (String, Integer)
stageOutcome success result = case result of
  Left _ -> ("refused", 0)
  Right _ -> (success, 0)

-- Force only in the opt-in timed path. The pure public API and default CLI
-- continue to use the same unfurled stage composition.
forceStage :: (Either String a -> b) -> IO (Either String a) -> IO (Either String a)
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
