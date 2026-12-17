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
import Control.Exception (IOException, try)
import Data.Char (isControl)
import Data.List (intercalate)
import FullValidation (validateBootPipelineStages)
import Jstg.Json (JVal)
import System.Directory (canonicalizePath, makeAbsolute)
import System.FilePath ((</>), takeDirectory, takeFileName)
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
-- A document whose canonical identity ('canonicalKey') repeats an
-- earlier document in the batch refuses as @"duplicate"@ in a
-- canonical pre-scan before any document is opened, so the same
-- bytes cannot be admitted twice under symlinked or relative
-- alias spellings. Documents past the first failure are never opened. The caller cap must
-- lie in 0..16777216; any other cap refuses before any path is opened as
-- 'BootInput (InvalidCap cap)' -- there is no implicit unbounded read.
-- Strict UTF-8 and the byte cap stay enforced by 'readBoundedInput'.
validateBootDocuments :: JVal -> Integer -> [FilePath] -> IO (Either BootFailure ())
validateBootDocuments schema cap paths
  | cap < 0 || cap > maxBootDocBytes = return (Left (BootInput (InvalidCap cap)))
  | otherwise = do
      scanned <- scanKeys [] paths
      case scanned of
        Left failure -> return (Left failure)
        Right () -> go paths
  where
    -- Canonical duplicate pre-scan, mirroring the pure core's
    -- bounds-then-duplicate precedence: identities are resolved
    -- (never opened) for the whole batch first, so a doubled
    -- document refuses @duplicate@ even when an earlier document
    -- would fail a pipeline stage, exactly as in
    -- 'validateBootTexts'. Content reads still happen in order
    -- afterwards, past no failure.
    scanKeys _seen [] = return (Right ())
    scanKeys seen (path : rest) = do
      key <- canonicalKey path
      if key `elem` seen
        then return (Left (BootSemantic path "duplicate" duplicateReason))
        else scanKeys (key : seen) rest
    go [] = return (Right ())
    go (path : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure -> return (Left (BootInput failure))
        Right available ->
          case validateBootTexts schema [(path, decodedText available)] of
            Left failure -> return (Left failure)
            Right () -> go rest

duplicateReason :: String
duplicateReason =
  "boot document path duplicated in one validation batch; refusing"

-- | Canonical identity of one document path for duplicate detection:
-- the fully canonicalised path when it exists, otherwise the
-- canonicalised parent directory with the file name reattached
-- (falling back to the lexically normalised absolute path). This
-- makes equivalent spellings -- a symlinked staging directory
-- (@/tmp@ vs @/private/tmp@), a @./@ or @x/../@ detour, a relative
-- spelling of a file already named absolutely -- one identity, on
-- Darwin and Linux alike, instead of admitting the same document
-- twice under two names. Canonicalisation never opens the file;
-- the bounded read below still owns content admission in order.
canonicalKey :: FilePath -> IO FilePath
canonicalKey path = do
  whole <- try (canonicalizePath path) :: IO (Either IOException FilePath)
  case whole of
    Right resolved -> return resolved
    Left _ -> do
      absolute <- makeAbsolute path
      parent <- try (canonicalizePath (takeDirectory absolute))
        :: IO (Either IOException FilePath)
      return (case parent of
                Right dir -> lexicalKey (dir </> takeFileName absolute)
                Left _ -> lexicalKey absolute)

-- | Pure core over already-read document text. The first (path, text) pair
-- whose boot pipeline stages are not all 'Pass' determines the failure.
-- A document path occurring twice in one batch refuses outright with a
-- 'BootSemantic' @"duplicate"@ refusal naming the path: a doubled binding
-- proves a malformed index view, and double-validating it would bind the
-- same bytes twice. Equivalence here is lexical ('lexicalKey'): @./@,
-- @x/../@ and doubled-separator spellings of one path are one
-- identity, while symlink resolution is the IO caller's
-- ('canonicalKey' in 'validateBootDocuments'). The receipt layer
-- already refuses duplicate bindings; this closes the same hole at
-- the validation core, before any pipeline stage runs. The pure text
-- caller owns the strict-UTF8 prerequisite; the 16 MiB bound is
-- screened here in UTF-8 bytes ('utf8ByteLength'), never characters,
-- so multi-byte text cannot undercount its byte length past the cap.
-- This establishes no full207 semantic qualification.
validateBootTexts :: JVal -> [(FilePath, String)] -> Either BootFailure ()
validateBootTexts schema pairs = case firstBoundsRefusal pairs of
  Just (path, reason) -> Left (BootSemantic path "bounds" reason)
  Nothing -> case firstDuplicatePath pairs of
    Just path ->
      Left (BootSemantic path "duplicate" duplicateReason)
    Nothing -> go pairs
  where
    go [] = Right ()
    go ((path, raw) : rest) =
      case firstRefusal (validateBootPipelineStages schema raw) of
        Nothing -> go rest
        Just (stage, verdict) -> Left (BootSemantic path stage (verdictReason verdict))

-- | First composable-pipe bounds violation in one batch, before any
-- pipeline stage runs: batch larger than 'maxBootBatchCount', an empty or
-- control/NUL-bearing document path, or text whose UTF-8 byte length
-- ('utf8ByteLength') exceeds 'maxBootDocBytes'. Deterministic in
-- batch order; the batch-count probe takes at most one past the
-- bound instead of measuring an arbitrarily long list.
firstBoundsRefusal :: [(FilePath, String)] -> Maybe (FilePath, String)
firstBoundsRefusal pairs
  | length (take (maxBootBatchCount + 1) pairs) > maxBootBatchCount = Just (batchPath pairs, "boot validation batch exceeds the document-count bound; refusing")
  | otherwise = go pairs
  where
    batchPath [] = ""
    batchPath ((path, _) : _) = path
    go [] = Nothing
    go ((path, raw) : rest)
      | null path || any (\c -> isControl c || c == '\0') path =
          Just (path, "boot document path is empty or contains control/NUL characters; refusing")
      | utf8ByteLength raw > maxBootDocBytes =
          Just (path, "boot document text exceeds the 16 MiB bound; refusing")
      | otherwise = go rest

-- | Exact UTF-8 byte length of a 'String': 1, 2, 3 or 4 bytes per
-- character by code-point range. Single strict pass; a character
-- count is never substituted, since multi-byte text is shorter in
-- characters than in bytes and would undercount past the cap.
utf8ByteLength :: String -> Integer
utf8ByteLength = foldl' (\acc c -> acc + utf8Len c) 0
  where
    utf8Len c
      | c < '\x80' = 1
      | c < '\x800' = 2
      | c < '\x10000' = 3
      | otherwise = 4

firstRefusal :: [(String, Verdict)] -> Maybe (String, Verdict)
firstRefusal [] = Nothing
firstRefusal ((_, Pass) : rest) = firstRefusal rest
firstRefusal ((stage, verdict) : _) = Just (stage, verdict)

-- | First document path occurring twice in one batch, if any, under
-- lexical equivalence ('lexicalKey'): @d.json@, @./d.json@ and
-- @x/../d.json@ are the same identity, so a doubled binding cannot
-- hide behind a detour spelling. Reports the second occurrence's
-- own path. Single seen-list pass: order-preserving and total.
firstDuplicatePath :: [(FilePath, String)] -> Maybe FilePath
firstDuplicatePath = go []
  where
    go _seen [] = Nothing
    go seen ((path, _) : rest)
      | lexicalKey path `elem` seen = Just path
      | otherwise = go (lexicalKey path : seen) rest

-- | Lexical identity of a POSIX path: @.@ and empty segments are
-- dropped, @name/..@ pairs cancel, a leading @..@ of a relative
-- path is kept (it names an ancestor the caller may still resolve),
-- and @..@ at the root of an absolute path is dropped. Filepath's
-- @normalise@ alone does not cancel @x/../@, so it is not used as
-- the identity here. Total on every string.
lexicalKey :: FilePath -> FilePath
lexicalKey path =
  (if absolute then "/" else "") ++ intercalate "/" (reverse (walk segments []))
  where
    absolute = case path of
                 ('/' : _) -> True
                 _ -> False
    segments = splitSegments path
    splitSegments s = case break (== '/') s of
                        (seg, '/' : rest) -> seg : splitSegments rest
                        (seg, _) -> [seg]
    walk [] acc = acc
    walk ("." : rest) acc = walk rest acc
    walk (".." : rest) acc = case acc of
                               (seg : acc') | seg /= ".." -> walk rest acc'
                               _ | absolute -> walk rest acc
                                 | otherwise -> walk rest (".." : acc)
    walk (seg : rest) acc
      | null seg = walk rest acc
      | otherwise = walk rest (seg : acc)

verdictReason :: Verdict -> String
verdictReason Pass = "pass"
verdictReason (Fail reason) = reason
verdictReason (Uncovered reason) = "uncovered: " ++ reason
