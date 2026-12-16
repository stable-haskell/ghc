-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Automatic native boot semantic validation/reuse gate (Goal29 lane C).
--
-- Caller prerequisites: every document path, digest and index position is
-- bound by the driver from the validated installed index before this gate
-- runs; this module invents no discovery, search or ordering. Each document
-- enters ONLY as one bounded strict-UTF8 snapshot ('BoundedInput')
-- captured by the single bounded read per document in index order. The
-- caller also supplies the byte hasher: the digest is computed over the
-- captured snapshot bytes ('rawBytes') through that caller function and
-- compared against the index digest BEFORE the snapshot text validates.
-- Hashing and validation therefore bind to the SAME captured strict
-- bytes: a replacement document can never validate under an old hash,
-- because the checked digest is always computed over the validated bytes.
-- The gate itself hashes nothing and authenticates nothing; it only
-- enforces that the compared digest is the snapshot's own. There is no
-- second read and no re-parse input.
--
-- Validation runs exclusively through the existing 'validateBootTexts'
-- pipeline: no new validator, no new stage, no decoder/depth/width limit
-- change, and the 16 MiB owner cap is shared, never raised. Deterministic
-- first failure holds in index order with per-document refusal semantics,
-- exactly as in 'BootValidation': each document is captured, digest-bound
-- and validated before the next document is even opened, so an
-- earlier-invalid document always reports before a later
-- missing-or-oversized input. The first refusal of any kind (input,
-- digest or semantic) ends the run and later documents are never
-- consulted. A historical pass or carried receipt is never acceptance;
-- only a fresh pipeline pass validates. 'Uncovered' fails closed like
-- 'Fail': no barrier is weakened here.
--
-- Reuse ('checkBootReuse') requires the EXACT recorded context: schema,
-- cap, validator, tool, source profile and dependencies, plus the exact
-- (path, digest) bindings in index order. ANY drift revalidates; a refused
-- receipt never reuses. The driver consults the predicate at each
-- boot-document use against freshly re-discovered hashes -- proceed or
-- refuse, never skip validation on a carried receipt. A
-- hand-reconstructed receipt carries a context the current run did not
-- establish, so reconstruction is never trusted proof: only a receipt the
-- driver itself minted through a fresh pass ('BootNativeReceipt',
-- installer-owned, versioned, SHA-bound) is accepted, and only on exact
-- equality with freshly derived inputs.
module BootNativeGate
  ( BootNativeDocument (..)
  , BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , gateAutomaticBoot
  , gateAutomaticBootFiles
  , checkBootReuse
  , renderBootNativeReceipt
  ) where

import BootValidation (BootFailure (..), validateBootTexts)
import BoundedInput (BoundedInput (..), readBoundedInput)
import qualified Data.ByteString as BS
import Jstg.Json (JVal)

-- | One driver-bound boot document: the index-bound SHA-256 digest over
-- the snapshot bytes plus the single bounded strict-UTF8 snapshot the
-- caller read. The digest is an opaque index label here (bound and
-- rechecked by the driver against these same bytes); the text validated
-- is ALWAYS the snapshot's 'decodedText', never a second read. The
-- connected entry ('gateAutomaticBootFiles') additionally proves the
-- digest over the snapshot's own bytes through the caller hasher before
-- the text validates.
data BootNativeDocument = BootNativeDocument
  { nativeDocPath :: !FilePath
  , nativeDocDigest :: !String
  , nativeDocSnapshot :: !BoundedInput
  } deriving (Eq, Show)

-- | Exact reuse context bound by the driver: the bound schema program, the
-- byte cap the snapshot was read under, the native validator identity, the
-- install-bound tool identity, the source profile identity and the verified
-- dependency fingerprints in bound order. Reuse requires exact equality of
-- every field; the driver owns the tool/profile/dependency bindings.
data BootNativeContext = BootNativeContext
  { nativeContextSchema :: !JVal
  , nativeContextCap :: !Integer
  , nativeContextValidator :: !String
  , nativeContextTool :: !String
  , nativeContextProfile :: !String
  , nativeContextDependencies :: ![String]
  } deriving (Eq, Show)

-- | Reuse receipt for one automatic-boot gate run. 'BootNativeValidated'
-- carries the exact context and bindings in index order covered by the
-- fresh pass whose digests were computed over the validated bytes;
-- 'BootNativeRefused' carries the first-refusal reason (a carried
-- historical pass can never land here).
data BootNativeReceipt
  = BootNativeValidated { validatedContext :: !BootNativeContext, validatedBindings :: ![(FilePath, String)] }
  | BootNativeRefused { refusalReasons :: ![String] }
  deriving (Eq, Show)

-- | Owner byte cap shared with 'validateBootDocuments'. Out-of-range caps
-- refuse before any document is consulted; this bound is never raised.
bootNativeCapMax :: Integer
bootNativeCapMax = 16777216

-- | Native validator identity recorded in every receipt: the existing
-- 'validateBootTexts' pipeline (FullValidation barrier order, Uncovered
-- fail-closed). A context naming any other validator refuses before any
-- document is consulted, so no substituted validator can validate here.
bootNativeValidatorId :: String
bootNativeValidatorId = "validateBootTexts:FullValidation:barrier-order:Uncovered-fail-closed"

-- | Pure automatic-boot gate over caller-bound snapshots. An empty
-- document list validates vacuously with no bindings (parity with
-- 'validateBootTexts' on the empty index). Documents validate strictly in
-- index order with per-document refusal semantics: each snapshot is
-- cap-checked and single-text validated before the next snapshot is
-- consulted, exactly as in 'validateBootDocuments'. Snapshot digests stay
-- opaque index labels here; the connected entry proves them over the
-- snapshot bytes before the text validates.
gateAutomaticBoot :: BootNativeContext -> [BootNativeDocument] -> BootNativeReceipt
gateAutomaticBoot ctx docs
  | nativeContextValidator ctx /= bootNativeValidatorId =
      BootNativeRefused
        [ "boot native gate validator " ++ show (nativeContextValidator ctx)
            ++ " is not the bound native pipeline; refusing before any document"
        ]
  | cap < 0 || cap > bootNativeCapMax =
      BootNativeRefused
        [ "boot native gate cap " ++ show cap
            ++ " outside 0..16777216; refusing before any document"
        ]
  | otherwise = case go [] docs of
      Right () ->
        BootNativeValidated ctx [(nativeDocPath doc, nativeDocDigest doc) | doc <- docs]
      Left reason -> BootNativeRefused [reason]
  where
    cap = nativeContextCap ctx
    schema = nativeContextSchema ctx
    go _seen [] = Right ()
    go seen (doc : rest)
      | toInteger (byteCount (nativeDocSnapshot doc)) > cap =
          Left ("boot native snapshot for " ++ nativeDocPath doc
            ++ " exceeds bound cap " ++ show cap ++ "; refusing")
      | nativeDocPath doc `elem` seen =
          Left (renderBootFailure (BootSemantic (nativeDocPath doc) "duplicate"
            "boot document path duplicated in one validation batch; refusing"))
      | otherwise = case validateBootTexts schema [(nativeDocPath doc, decodedText (nativeDocSnapshot doc))] of
          Left failure -> Left (renderBootFailure failure)
          Right () -> go (nativeDocPath doc : seen) rest

-- | Connected caller entry: one bounded strict-UTF8 read per document in
-- index order, each digest computed over the captured snapshot bytes
-- through the caller hasher and compared against the index digest, then
-- the snapshot text validated -- all before the next document opens. The
-- first input, digest or semantic refusal ends the run: later paths are
-- never opened past the first input refusal, later snapshots are never
-- hashed past the first digest refusal, and later texts are never
-- validated past the first semantic refusal. The receipt is built
-- directly over the validated (path, digest) bindings in index order:
-- only the current snapshot is live at any point (earlier snapshots are
-- never retained), and construction agrees with the per-document
-- verdicts by determinism -- the same deterministic validation over the
-- same bytes just passed, so a second pass could neither refuse nor
-- change a binding. Verdicts, refusal messages, provider-call order and
-- receipt values are identical to the two-pass spelling; only CPU time
-- and peak heap change.
gateAutomaticBootFiles :: (BS.ByteString -> IO (Either String String)) -> BootNativeContext -> [(FilePath, String)] -> IO BootNativeReceipt
gateAutomaticBootFiles hashBytes ctx entries
  | nativeContextValidator ctx /= bootNativeValidatorId = return (gateAutomaticBoot ctx [])
  | cap < 0 || cap > bootNativeCapMax = return (gateAutomaticBoot ctx [])
  | otherwise = go [] entries
  where
    cap = nativeContextCap ctx
    schema = nativeContextSchema ctx
    go acc [] = return (BootNativeValidated ctx (reverse acc))
    go acc ((path, digest) : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure -> return (BootNativeRefused [renderBootFailure (BootInput failure)])
        Right snapshot -> do
          hashed <- hashBytes (rawBytes snapshot)
          case hashed of
            Left why -> return (BootNativeRefused ["boot native input refusal for " ++ path ++ ": snapshot digest refused: " ++ why])
            Right actual
              | actual /= digest -> return (BootNativeRefused ["boot native input refusal for " ++ path ++ ": snapshot digest mismatch; refusing substitution"])
              | path `elem` map fst acc -> return (BootNativeRefused [renderBootFailure (BootSemantic path "duplicate" "boot document path duplicated in one validation batch; refusing")])
              | otherwise -> case validateBootTexts schema [(path, decodedText snapshot)] of
                  Left failure -> return (BootNativeRefused [renderBootFailure failure])
                  Right () -> go ((path, digest) : acc) rest

-- | Reuse check: a validated receipt covers exactly its recorded context
-- and bindings in index order. A refused receipt never reuses, and any
-- context or binding drift revalidates. A partial stamp never reuses
-- either: an empty dependency snapshot list or an empty binding list on
-- either side refuses even when both sides agree, because a stamp that
-- binds zero snapshots or zero documents proves nothing about the
-- current install tree. Duplicated dependency snapshots or binding
-- paths likewise refuse even on exact agreement. The parser and the
-- minter already refuse such stamps at rest; this closes the same hole
-- for in-memory receipts.
checkBootReuse :: BootNativeReceipt -> BootNativeContext -> [(FilePath, String)] -> Bool
checkBootReuse (BootNativeValidated context bindings) current currentBindings =
  not (null (nativeContextDependencies context))
    && not (null (nativeContextDependencies current))
    && not (null bindings)
    && not (null currentBindings)
    && not (hasDuplicates (nativeContextDependencies context))
    && not (hasDuplicates (map fst bindings))
    && context == current
    && bindings == currentBindings
checkBootReuse (BootNativeRefused _) _ _ = False

-- | Duplicate probe over an ordered stamp list (dependency snapshots or
-- binding paths): a duplicated entry proves a partial or hand-built
-- stamp, so reuse refuses even when both sides carry the same duplicate.
hasDuplicates :: Eq a => [a] -> Bool
hasDuplicates = go []
  where
    go _ [] = False
    go seen (item : rest)
      | item `elem` seen = True
      | otherwise = go (item : seen) rest

-- | Threading shape for the driver gate: validated bindings out, or the
-- refusal reason the caller reports (the 'JarBootJava' line).
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Reason joining is one 'ShowS' difference-list pass ('joinReasons'):
-- the old @intercalate "; "@ spelling allocated one intermediate
-- string per reason. The rendered bytes are identical.
renderBootNativeReceipt :: BootNativeReceipt -> Either String [(FilePath, String)]
renderBootNativeReceipt (BootNativeValidated _ bindings) = Right bindings
renderBootNativeReceipt (BootNativeRefused reasons) = Left (joinReasons reasons)

-- | Single-pass @"; "@-join, byte-identical to the old 'intercalate'
-- spelling.
joinReasons :: [String] -> String
joinReasons reasons = go reasons ""
  where
    go [] = id
    go [reason] = showString reason
    go (reason : rest) = showString reason . showString "; " . go rest

renderBootFailure :: BootFailure -> String
renderBootFailure (BootInput failure) = "boot native input refusal: " ++ show failure
renderBootFailure (BootSemantic path stage reason) =
  "boot native refusal for " ++ path ++ " at " ++ stage ++ ": " ++ reason
