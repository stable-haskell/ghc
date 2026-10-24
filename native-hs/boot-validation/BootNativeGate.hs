-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Automatic native boot semantic validation/reuse gate (Goal29 lane C).
--
-- Caller prerequisites: every document path, digest and index position is
-- bound by the driver from the validated installed index before this gate
-- runs; this module invents no discovery, search or ordering. Each document
-- enters ONLY as one bounded strict-UTF8 snapshot ('BoundedInput'): the
-- snapshot the caller digest-verified against the installed index over
-- these same bytes, whose 'decodedText' is the single text every validator
-- stage sees. There is no second read and no re-parse input. This module
-- hashes nothing and opens no paths; the connected IO entry
-- ('gateAutomaticBootFiles') performs the single bounded read per document
-- in index order.
--
-- Validation runs exclusively through the existing 'validateBootTexts'
-- pipeline: no new validator, no new stage, no decoder/depth/width limit
-- change, and the 16 MiB owner cap is shared, never raised. Deterministic
-- first failure holds in index order: the first refusing document ends
-- the run and later documents are never consulted, exactly as in
-- 'BootValidation'. A historical pass or carried receipt is never
-- acceptance; only a fresh pipeline pass validates. 'Uncovered' fails
-- closed like 'Fail': no barrier is weakened here.
--
-- Reuse ('checkBootReuse') requires the EXACT recorded context: schema,
-- cap, validator, tool, source profile and dependencies, plus the exact
-- (path, digest) bindings in index order. ANY drift revalidates; a refused
-- receipt never reuses. A hand-reconstructed receipt carries a context the
-- current run did not establish, so reconstruction is never trusted proof:
-- receipts are in-memory only and are never persisted.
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
import Data.List (intercalate)
import Jstg.Json (JVal)

-- | One driver-bound boot document: the index-bound SHA-256 digest over the
-- snapshot bytes plus the single bounded strict-UTF8 snapshot the caller
-- read. The digest is an opaque index label here (bound and rechecked by
-- the driver against these same bytes); the text validated is ALWAYS the
-- snapshot's 'decodedText', never a second read.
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
-- carries the exact context and bindings the fresh pass covered, in index
-- order; 'BootNativeRefused' carries the first-refusal reason (a carried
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
-- 'validateBootTexts' on the empty index).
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
  | otherwise = case overCap docs of
      Just path ->
        BootNativeRefused
          [ "boot native snapshot for " ++ path
              ++ " exceeds bound cap " ++ show cap ++ "; refusing"
          ]
      Nothing ->
        case validateBootTexts schema [(nativeDocPath doc, decodedText (nativeDocSnapshot doc)) | doc <- docs] of
          Right () ->
            BootNativeValidated ctx [(nativeDocPath doc, nativeDocDigest doc) | doc <- docs]
          Left failure -> BootNativeRefused [renderBootFailure failure]
  where
    cap = nativeContextCap ctx
    schema = nativeContextSchema ctx
    overCap [] = Nothing
    overCap (doc : rest)
      | toInteger (byteCount (nativeDocSnapshot doc)) > cap = Just (nativeDocPath doc)
      | otherwise = overCap rest

-- | Connected caller entry: one bounded strict-UTF8 read per document in
-- index order under the context cap, then the pure gate over those same
-- snapshots. The first input or semantic refusal ends the run: later paths
-- are never opened past the first input refusal, and later snapshots are
-- never consulted past the first semantic refusal.
gateAutomaticBootFiles :: BootNativeContext -> [(FilePath, String)] -> IO BootNativeReceipt
gateAutomaticBootFiles ctx entries
  | nativeContextValidator ctx /= bootNativeValidatorId = return (gateAutomaticBoot ctx [])
  | cap < 0 || cap > bootNativeCapMax = return (gateAutomaticBoot ctx [])
  | otherwise = go [] entries
  where
    cap = nativeContextCap ctx
    go acc [] = return (gateAutomaticBoot ctx (reverse acc))
    go acc ((path, digest) : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure -> return (BootNativeRefused [renderBootFailure (BootInput failure)])
        Right snapshot -> go (BootNativeDocument path digest snapshot : acc) rest

-- | Reuse check: a validated receipt covers exactly its recorded context
-- and bindings in index order. A refused receipt never reuses, and any
-- context or binding drift revalidates.
checkBootReuse :: BootNativeReceipt -> BootNativeContext -> [(FilePath, String)] -> Bool
checkBootReuse (BootNativeValidated context bindings) current currentBindings =
  context == current && bindings == currentBindings
checkBootReuse (BootNativeRefused _) _ _ = False

-- | Threading shape for the driver gate: validated bindings out, or the
-- refusal reason the caller reports (the 'JarBootJava' line).
renderBootNativeReceipt :: BootNativeReceipt -> Either String [(FilePath, String)]
renderBootNativeReceipt (BootNativeValidated _ bindings) = Right bindings
renderBootNativeReceipt (BootNativeRefused reasons) = Left (intercalate "; " reasons)

renderBootFailure :: BootFailure -> String
renderBootFailure (BootInput failure) = "boot native input refusal: " ++ show failure
renderBootFailure (BootSemantic path stage reason) =
  "boot native refusal for " ++ path ++ " at " ++ stage ++ ": " ++ reason
