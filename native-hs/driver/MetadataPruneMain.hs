{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded private metadata-plan CLI. Success writes only the requested file.
module MetadataPruneMain (main, outputAbsent, publishStagedNoReplace) where

import BoundedInput
  ( BoundedInput (..), InputFailure, readBoundedInput )
import Control.Exception
  ( IOException, bracketOnError, catch
  , displayException, evaluate, finally, try )
import qualified Data.ByteString as BS
import MetadataPruneCompact
  ( CompactValue, ProjectedLink, analyzeProjectedDeferred
  , compactReachableKeys, extractProjectedLink, forceProjectedLink
  , parseCompactDocument, projectedLinkBytes, validateCDocument )
import MetadataPruneEnvelope (EnvelopeValue)
import MetadataPruneMemDiag
  ( BoundaryObservation (..), DocAccount, accountLinkDoc
  , docTransientBytes, memDiagEnvVar
  , parseMemDiagFlag, renderBoundaryLine, renderCumulativeGcLine, renderMemDiagLine
  , sampleCumulative, sumDocAccounts, writeMemDiagLine )
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import MetadataPruneMemDiagPhaseAlloc
  ( PhaseAllocTracker
  , newPhaseAllocTracker
  , seedPhaseAllocTracker
  , stepPhaseAlloc
  )
import qualified Data.Set as Set
import qualified Data.Text as Text
import MetadataPruneTransport
  ( TransportOuter
  , decodeTransportOuter, transportLinkValues, transportEntrySized
  , transportLinkSized, forceTransportOuter
  , forceTransportBytes
  , forceStringDeep, forceCompactDeep
  , checkCompactRoundTrip, validateCompactEntry
  , renderSplicePhase, programShaOf, ensureUniquePaths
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
    :: IO (Either IOException (Either String ()))
  case outcome of
    -- Narrowed to 'IOException': async exceptions are never caught by
    -- 'try @IOException', so they propagate without a rethrow branch.
    Left exception -> emitTiming timing >> refuse (displayException exception)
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
  -- Default-off memory diagnostics: same primitives, extra stderr lines
  -- only. The gate, the allocation-delta tracker and its single baseline
  -- RTS sample are all captured BEFORE the forced outer_parse, so the
  -- first stepped boundary reports the interval spanning that parse.
  -- Disabled runs stay silent and never sample the RTS. The timed path
  -- characterizes the shared pipeline for both CLI modes; the pure
  -- normal route stays line-silent.
  memdiagOn <- parseMemDiagFlag <$> lookupEnv memDiagEnvVar
  let phaseAllocBaseline = newPhaseAllocTracker memdiagOn
  phaseAllocRef <- newIORef phaseAllocBaseline
  if memdiagOn
    then do
      baseline <- sampleCumulative
      writeIORef phaseAllocRef (seedPhaseAllocTracker phaseAllocBaseline baseline)
    else pure ()
  outer <- timedPhase (Just timing) "outer_parse" inputSize classifyOuter
    (forceStage forceTransportOuter (pure (decodeTransportOuter bytes)))
  case outer of
    Left why -> pure (Left why)
    Right outerValue -> do
      -- Detach the small digest before indexing allocates: the selector
      -- thunk retains the whole outer envelope until forced. Forcing it
      -- here (before the timed inner pass) lets the outer wrapper go dead
      -- across indexing; the inner pass retains only decoded copies (owned
      -- detached copies, never outer slices) plus compact per-link
      -- projections. Measured evidence (fixed 209-link 56,266,110-byte
      -- export): decoded link documents total 47,019,930 bytes; the full
      -- input exhausts 384 MiB while unpacking link 194 (Types,
      -- 17,387,977 bytes) after links 0..193 round-trip complete, while
      -- the isolated exact Types document parses and indexes and then
      -- stops at the expected recorded-entry-root refusal. The observed
      -- 382,867,896-byte last-GC gen0 snapshot is a live-at-last-GC figure
      -- only: not a retained-AST size, not a retention proof, not a peak
      -- measurement, and attributing no bytes to any category. The
      -- bounded-flush envelope decoder, the DOM-free streaming validation
      -- and extraction walks (recursing to the nesting depth, plus one
      -- entry per row and one builder per kept row during each per-link
      -- array walk) and the out-of-payload projection forcing form the
      -- tested hypothesis pending same-input remeasurement (NOT an
      -- established peak reduction). No semantics, caps or limits change;
      -- instrumentation stays default-off.
      let programShaEarly = programShaOf outerValue
      _ <- evaluate (forceStringDeep programShaEarly)
      indexed <- runTimedInner timing inputSize outerValue memdiagOn phaseAllocRef
      case indexed of
        Left why -> pure (Left why)
        Right (entry, paths, deferred, copies, sizes, entrySize) -> do
          -- Same staged order as the normal route: per-document size and
          -- duplicate-path validation precede reachability, and the render
          -- pass splices each retained owned copy (re-validating while it
          -- walks, then filtering and rendering) instead of co-retaining
          -- every link value. Deferred schema/index outcomes are sequenced
          -- here interleaved with the archive-order index (never all
          -- sequenced up front), after the global stages, exactly as the
          -- legacy pipeline orders them, and every refusal keeps the
          -- legacy "metadata plan refused: " prefix; only
          -- canonical-validation refusals fail fast during the per-link
          -- pass. Reachability here resolves the graph and key set only;
          -- filtering happens inside the render pass.
          case validateDecodedDocumentSizes (entrySize : sizes) >> ensureUniquePaths paths of
            Left why -> pure (Left why)
            Right () -> do
              let programSha = programShaEarly
              _ <- evaluate (forceStringDeep programSha)
              keyed <- timedPhase (Just timing) "reachability_filter" inputSize classifyPlanned
                (forceStage forceKeySet
                  (pure (fmap compactReachableKeys
                    (analyzeProjectedDeferred entry (zip (map snd copies) deferred)))))
              case keyed of
                Left why -> pure (Left ("metadata plan refused: " ++ why))
                Right keys -> timedPhase (Just timing) "render_output" inputSize
                  classifyBytes (forceStage forceTransportBytes
                    (pure (renderSplicePhase programSha keys copies)))
  where
    classifyOuter result = stageOutcome "parsed" result
    classifyPlanned result = stageOutcome "planned" result
    classifyBytes result = case result of
      Left _ -> ("refused", 0)
      Right output -> ("rendered", toInteger (BS.length output))

-- | Time each embedded document without changing the pure transport path.
-- Documents are decoded, validated and projected one at a time in archive
-- order through the same streaming primitives as the normal route. Only
-- the compact reachability projection plus an owned text copy of each
-- validated link is retained: no per-link DOM is ever built, and the
-- render pass splices the owned copies, exactly as in the normal route.
runTimedInner
  :: TimingLog -> Integer -> TransportOuter -> Bool -> IORef PhaseAllocTracker
  -> IO (Either String (CompactValue, [String], [Either String ProjectedLink], [(String, Text.Text)], [Integer], Integer))
runTimedInner timing archiveBytes outer memdiagOn phaseAllocRef = do
  -- First stepped boundary: outer_parse completed in the caller, so this
  -- one sample closes the interval spanning that parse against the
  -- pre-parse baseline. The reported gap is the interval between the two
  -- samples, never an attribution of that allocation to outer_parse alone.
  emitCumulativeAlloc "outer_parse" "outer_parse" (-1)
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
    -- Two-phase indexing with the bounded-flush decoder: extract all
    -- decoded link texts first with per-link decode_size timing (no
    -- validation), drop the outer envelope, then validate and extract
    -- each owned copy with per-link parse/roundtrip timing in archive
    -- order. Stored size-step results preserve exact refusal precedence
    -- (including multiply-invalid inputs) exactly as the legacy
    -- interleaved pass; the emitted timing/memdiag event SET is unchanged
    -- (decode_size during extraction, parse/roundtrip plus link accounts
    -- during the build, all COMPLETE on success), only grouped instead of
    -- interleaved. The unpack_parse stage canonically validates each copy
    -- (no DOM is ever built); the roundtrip stage extracts the deferred
    -- schema/index outcome and owns the projection forcing, without
    -- failing fast: the caller sequences deferred outcomes only after the
    -- global size/path stages, matching the legacy refusal order.
    -- Traversal completeness assertions are unaffected; timing completion
    -- still never proves the lowering backend. Whether the full input fits
    -- 384 MiB is the tested hypothesis pending the same-input
    -- remeasurement, not an established result.
    processLinks
      :: Integer -> CompactValue -> [EnvelopeValue] -> Integer -> Integer
      -> [String] -> [Either String ProjectedLink] -> [(String, Text.Text)] -> [Integer] -> [DocAccount]
      -> IO (Either String (CompactValue, [String], [Either String ProjectedLink], [(String, Text.Text)], [Integer], Integer))
    processLinks entrySize entry rawLinks ordinal completed _paths _projs _copies _sizes _accounts = do
      storedReversed <- extractLinks rawLinks ordinal completed []
      let stored = reverse storedReversed
      buildLinks stored 0 1 [] [] [] [] []
      where
        -- Decode-only extraction: per-link pre_decode memdiag plus
        -- decode_size timing in archive order; never fails fast so the
        -- build phase reports stored size-step errors in archive order.
        -- Per-link labels render through one 'ShowS' composition each
        -- (see Note [B3 Prune Diag Perf] in MetadataPruneMemDiagPhaseAlloc):
        -- the old nested @(++)@ chains copied the growing label per
        -- field on every link.
        extractLinks links linkOrdinal linkCompleted acc = case links of
          [] -> pure acc
          rawLink : rest -> do
            let label = showString "link" . shows linkOrdinal $ ""
                preDecode = showString "pre_decode:" . showString label $ ""
                decodeStage = showString "inner_doc_" . showString label . showString "_decode_size" $ ""
            _ <- if memdiagOn
              then do
                writeMemDiagLine
                  (renderBoundaryLine (BoundaryObservation preDecode archiveBytes 0 0 0))
                emitCumulativeAlloc preDecode decodeStage linkOrdinal
              else pure ()
            sized <- timedDocumentStage timing archiveBytes label "decode_size"
              linkCompleted linkCompleted storedSize
              (pure (transportLinkSized rawLink))
            sizedOwned <- evaluate (forceStoredLink sized)
            extractLinks rest (linkOrdinal + 1) (linkCompleted + 1) (sizedOwned : acc)
        storedSize (_, _, size) = size
        forceStoredLink
          :: Either String (String, Text.Text, Integer)
          -> Either String (String, Text.Text, Integer)
        forceStoredLink (Left why) = forceStringDeep why `seq` Left why
        -- 'linkText' is already a fresh detached array from the
        -- bounded-flush decoder; evaluate it fully without another copy.
        forceStoredLink (Right (path, linkText, size)) =
          forceStringDeep path `seq` size `seq`
          forceTimedText linkText `seq` Right (path, linkText, size)
        forceTimedText :: Text.Text -> ()
        forceTimedText input = go input
          where
            -- Total: explicit strict tail recursion over characters (no bare 'foldl'').
            go rest = case Text.uncons rest of
              Nothing -> ()
              Just (c, after) -> c `seq` go after
        -- Build phase: per-link validate/extract timing plus link accounts
        -- in archive order, failing fast at the first stored size-step or
        -- canonical-validation error exactly as the legacy pass did.
        -- Schema/index outcomes are stored deferred and sequenced by the
        -- caller after the global size/path stages, matching the legacy
        -- refusal order.
        buildLinks stored linkOrdinal linkCompleted bPaths bProjects bCopies bSizes bAccounts = case stored of
          [] -> do
            if memdiagOn
              then do
                let (copiesBytes, projBytes) = sumDocAccounts bAccounts
                writeMemDiagLine (renderMemDiagLine "index_retained" copiesBytes projBytes)
                writeMemDiagLine
                  (renderBoundaryLine
                    (BoundaryObservation "index_retained" archiveBytes copiesBytes copiesBytes projBytes))
                emitCumulativeAlloc "index_retained" "index_retained" (-1)
              else pure ()
            pure (Right (entry, reverse bPaths, reverse bProjects, reverse bCopies, reverse bSizes, entrySize))
          item : rest -> do
            let label = showString "link" . shows linkOrdinal $ ""
            case item of
              Left why -> pure (Left why)
              -- 'linkText' is already detached and fully evaluated by the
              -- extraction loop; validate and extract it directly without
              -- another copy.
              Right (path, linkText, linkSize) -> do
                validated <- timedDocumentStage timing linkSize label "unpack_parse"
                  linkCompleted linkCompleted forceValidatedUnit
                  (pure (validateCDocument (showString "link " . showString path $ "") linkText))
                case validated of
                  Left why -> pure (Left why)
                  Right () -> do
                    extracted <- timedDocumentStage timing linkSize label "roundtrip"
                      linkCompleted (linkCompleted + 1) forceProjectedParsed
                      (pure (extractProjectedLink linkText))
                    -- Never fail fast on the deferred outcome here: a
                    -- schema-invalid link must still yield to a later
                    -- malformed link, an oversized total, or a duplicate
                    -- path at the caller's sequencing stage.
                    _ <- evaluate (forceDeferredExtracted extracted)
                    let !held = extracted
                        !projectedBytes = either (const 0) projectedLinkBytes held
                    _ <- evaluate (forceStringDeep path `seq` linkSize `seq` ())
                    accounts' <- accountDiag label linkOrdinal linkSize projectedBytes bAccounts
                    buildLinks rest (linkOrdinal + 1)
                      (linkCompleted + 1) (path : bPaths) (held : bProjects)
                      ((path, linkText) : bCopies) (linkSize : bSizes) accounts'
    -- Default-off per-link account: projected bytes are measured exactly
    -- from the retained projection (zero on the deferred-refusal arm,
    -- which retains no projection), so the rollup needs no estimates.
    accountDiag _ _ _ _ prior
      | not memdiagOn = pure prior
    accountDiag label linkIndex linkSize projectedBytes prior = do
      let account = accountLinkDoc linkSize linkSize projectedBytes linkSize
          linkRow = showString "link:" . showString label $ ""
          roundtripStage = showString "inner_doc_" . showString label . showString "_roundtrip" $ ""
      writeMemDiagLine (renderMemDiagLine linkRow linkSize (docTransientBytes account))
      writeMemDiagLine
        (renderBoundaryLine
          (BoundaryObservation linkRow linkSize linkSize linkSize projectedBytes))
      -- The roundtrip timed phase for this link just completed; this one
      -- sample feeds both lines. The gap is the interval since the
      -- previous sample, never attribution to the named phase.
      emitCumulativeAlloc linkRow roundtripStage linkIndex
      pure (account : prior)
    -- One opt-in RTS sample next to the boundary lines: cumulative
    -- allocation and GC counts plus the most-recent-GC snapshot, or an
    -- explicit unavailable marker when RTS stats are disabled (no
    -- @+RTS -T@). Never zero-filled, never a residency claim. The same
    -- sample steps the allocation-delta tracker, so each boundary costs
    -- exactly one RTS sample and adds no extra RTS calls. Every
    -- diagnostic write stays 'IOException'-isolated through
    -- 'writeMemDiagLine', so a closed diagnostic stream can never fail
    -- planning or change the exit status.
    emitCumulativeAlloc :: String -> String -> Integer -> IO ()
    emitCumulativeAlloc cumulativePhase allocPhase linkIndex =
      if memdiagOn
        then do
          tracker <- readIORef phaseAllocRef
          sample <- sampleCumulative
          case sample of
            Just counters -> writeMemDiagLine (renderCumulativeGcLine counters)
            Nothing -> writeMemDiagLine
              (showString "metadata-prune-memdiag: cumulative unavailable phase=" . showString cumulativePhase $ "")
          let (tracker', mLine) = stepPhaseAlloc tracker allocPhase linkIndex sample
          writeIORef phaseAllocRef tracker'
          case mLine of
            Just line -> writeMemDiagLine line
            Nothing -> pure ()
        else pure ()

timedDocumentStage
  :: TimingLog -> Integer -> String -> String -> Integer -> Integer -> (a -> Integer)
  -> IO (Either String a) -> IO (Either String a)
timedDocumentStage timing inputBytes document stage completedBefore completedAfter outputSize action =
  timedPhase (Just timing) timerName inputBytes classify
    (forceStage measureDocument action)
  where
    -- One 'ShowS' composition per stage name and per classify label:
    -- the old @(++)@ chains re-copied the document/stage prefix per
    -- link (see Note [B3 Prune Diag Perf] in
    -- MetadataPruneMemDiagPhaseAlloc).
    timerName = showString "inner_doc_" . showString document . showString "_" . showString stage $ ""
    classify result = case result of
      Left _ -> (showString "refused_completed_docs=" . shows completedBefore $ "", 0)
      Right value -> (showString "ok_completed_docs=" . shows completedAfter $ "", outputSize value)
    measureDocument result = case result of
      Left why -> toInteger (length why)
      Right value -> outputSize value

-- | Measure a compact parse for a timed stage: the validated value is
-- deeply forced (so the stage owns its work and releases its input
-- text) and reports no extra bytes here. Refusals never reach this
-- measure: 'timedDocumentStage' reports their diagnostic length.
forceCompactParsed :: CompactValue -> Integer
forceCompactParsed value = forceCompactDeep value `seq` 0

-- | Measure a projection for a timed stage: the projection is deeply forced
-- (so the stage owns its work and releases the validation walk state) and
-- reports no extra bytes here. Refusals never reach this measure:
-- 'timedDocumentStage' reports their diagnostic length.
forceProjectedParsed :: ProjectedLink -> Integer
forceProjectedParsed projected = forceProjectedLink projected `seq` 0

-- | Measure a canonical validation for a timed stage: validation retains
-- nothing, so the stage owns no extra bytes here. Refusals never reach
-- this measure: 'timedDocumentStage' reports their diagnostic length.
forceValidatedUnit :: () -> Integer
forceValidatedUnit () = 0

-- | Deeply evaluate a deferred schema/index outcome before it is retained:
-- a projection holds only strict shape data plus slices of the retained
-- copy, and a refused diagnostic is a plain string. Forcing here releases
-- the extraction walk state before the next link is processed; reporting
-- stays deferred until the caller sequences outcomes after the global
-- size/path stages.
forceDeferredExtracted :: Either String ProjectedLink -> ()
forceDeferredExtracted (Left why) = length why `seq` ()
forceDeferredExtracted (Right linkProjected) = forceProjectedLink linkProjected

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
  hPutStrLn stderr (showString "metadata-prune-transport: refused: " . showString why $ "")
  exitWith (ExitFailure 1)
