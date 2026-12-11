-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native semantic validation of installed boot index documents.
--
-- Caller prerequisites: the ordered document list comes from the validated
-- installed index, the schema JVal is the bound JSTG schema program, and the
-- per-document byte cap is the caller's resource policy. Hash binding of the
-- index, schema and cap bytes stays with the caller; this module hashes
-- nothing. Symlink/ownership policy of the document paths stays with the
-- caller: 'readBoundedInput' opens exactly the given paths.
--
-- Every actual index document is validated through the existing native
-- 'FullValidation' pipeline with deterministic first failure: the first
-- document (in index order) whose stages are not all 'Pass' ends the run,
-- and later documents are never read. Full success is reported only after
-- every document passes. A metadata hash or a carried historical receipt is
-- never acceptance here; missing, oversize, non-UTF8, malformed,
-- noncanonical and semantically invalid documents refuse with the path and
-- the failing stage. The 'Uncovered' verdict (including schema-preparation
-- and document-bounds refusals) fails closed like 'Fail'.
--
-- This module introduces no new validator, receipt format or cache. Staged
-- diagnostics ('validateBootPipelineStages') reuse the existing barrier order;
-- the first non-'Pass' stage is reported and the unevaluated tail is never
-- consulted.
module BootValidation
  ( BootFailure (..)
  , maxBootDocBytes
  , maxBootBatchCount
  , validateBootDocuments
  , validateBootTexts
  ) where

import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import Data.Char (isControl)
import FullValidation (validateBootPipelineStages)
import Jstg.Json (JVal)
import Validate (Verdict (..))

-- | Typed refusals carry the failing document path. 'BootSemantic' also
-- carries the pipeline stage and its reason, so a carried historical pass
-- can never be confused with a fresh semantic pass.
data BootFailure
  = BootInput !InputFailure
  | BootSemantic !FilePath !String !String
  deriving (Show)

-- B3: single named bound for the caller byte cap, shared by the
-- document reader gate below. The traversal itself is already a
-- single tail-recursive pass with no list scans, no partial
-- functions, and no intermediate allocation on the success path, so
-- no shape change is owed here beyond hoisting the magic bound.
maxBootDocBytes :: Integer
maxBootDocBytes = 16777216

-- | Bound on documents in one pure validation batch. The retained boot
-- corpus is 207 documents; 4096 leaves generous headroom while keeping a
-- composable pipe stage from being handed an unbounded batch to hold.
maxBootBatchCount :: Int
maxBootBatchCount = 4096

-- | Bounded read of every document in order, failing at the first refusal.
-- Documents past the first failure are never opened. The caller cap must
-- lie in 0..16777216; any other cap refuses before any path is opened as
-- 'BootInput (InvalidCap cap)' -- there is no implicit unbounded read.
-- Strict UTF-8 and the byte cap stay enforced by 'readBoundedInput'.
validateBootDocuments :: JVal -> Integer -> [FilePath] -> IO (Either BootFailure ())
validateBootDocuments schema cap paths
  | cap < 0 || cap > maxBootDocBytes = return (Left (BootInput (InvalidCap cap)))
  | otherwise = go paths
  where
    go [] = return (Right ())
    go (path : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure -> return (Left (BootInput failure))
        Right available ->
          case validateBootTexts schema [(path, decodedText available)] of
            Left failure -> return (Left failure)
            Right () -> go rest

-- | Pure core over already-read document text. The first (path, text) pair
-- whose boot pipeline stages are not all 'Pass' determines the failure.
-- A document path occurring twice in one batch refuses outright with a
-- 'BootSemantic' @"duplicate"@ refusal naming the path: a doubled binding
-- proves a malformed index view, and double-validating it would bind the
-- same bytes twice. The receipt layer already refuses duplicate
-- bindings; this closes the same hole at the validation core, before any
-- pipeline stage runs. The pure text caller owns the strict-UTF8 and
-- 16 MiB byte-cap prerequisites; this establishes no full207 semantic
-- qualification.
validateBootTexts :: JVal -> [(FilePath, String)] -> Either BootFailure ()
validateBootTexts schema pairs = case firstBoundsRefusal pairs of
  Just (path, reason) -> Left (BootSemantic path "bounds" reason)
  Nothing -> case firstDuplicatePath pairs of
    Just path ->
      Left (BootSemantic path "duplicate" "boot document path duplicated in one validation batch; refusing")
    Nothing -> go pairs
  where
    go [] = Right ()
    go ((path, raw) : rest) =
      case firstRefusal (validateBootPipelineStages schema raw) of
        Nothing -> go rest
        Just (stage, verdict) -> Left (BootSemantic path stage (verdictReason verdict))

-- | First composable-pipe bounds violation in one batch, before any
-- pipeline stage runs: batch larger than 'maxBootBatchCount', an empty or
-- control/NUL-bearing document path, or text longer (in characters, hence
-- never more than the byte cap for ASCII and a conservative screen
-- otherwise) than 'maxBootDocBytes'. Deterministic in batch order.
firstBoundsRefusal :: [(FilePath, String)] -> Maybe (FilePath, String)
firstBoundsRefusal pairs
  | length pairs > maxBootBatchCount = Just (batchPath pairs, "boot validation batch exceeds the document-count bound; refusing")
  | otherwise = go pairs
  where
    batchPath [] = ""
    batchPath ((path, _) : _) = path
    go [] = Nothing
    go ((path, raw) : rest)
      | null path || any (\c -> isControl c || c == '\0') path =
          Just (path, "boot document path is empty or contains control/NUL characters; refusing")
      | toInteger (length raw) > maxBootDocBytes =
          Just (path, "boot document text exceeds the 16 MiB bound; refusing")
      | otherwise = go rest

firstRefusal :: [(String, Verdict)] -> Maybe (String, Verdict)
firstRefusal [] = Nothing
firstRefusal ((_, Pass) : rest) = firstRefusal rest
firstRefusal ((stage, verdict) : _) = Just (stage, verdict)

-- | First document path occurring twice in one batch, if any. Single
-- seen-list pass over the paths: order-preserving, total, base-only.
firstDuplicatePath :: [(FilePath, String)] -> Maybe FilePath
firstDuplicatePath = go []
  where
    go _seen [] = Nothing
    go seen ((path, _) : rest)
      | path `elem` seen = Just path
      | otherwise = go (path : seen) rest

verdictReason :: Verdict -> String
verdictReason Pass = "pass"
verdictReason (Fail reason) = reason
verdictReason (Uncovered reason) = "uncovered: " ++ reason
