-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Automatic native boot semantic validation/reuse gate (Goal29 lane C).
--
-- Caller prerequisites: every document path, digest and index position is
-- bound by the driver from the validated installed index before this gate
-- runs; this module invents no discovery, search or ordering. Document
-- text is caller-read under the caller byte cap with strict UTF-8
-- enforced before entry; this module hashes nothing and opens no paths.
--
-- Validation runs exclusively through the existing 'validateBootTexts'
-- pipeline: no new validator, no new stage, no decoder/depth/width limit
-- change, and the 16 MiB owner cap is shared, never raised. Deterministic
-- first failure holds in index order: the first refusing document ends
-- the run and later documents are never consulted, exactly as in
-- 'BootValidation'. A historical pass or carried receipt is never
-- acceptance; only a fresh pipeline pass validates.
--
-- The returned receipt is validated-or-refused with reasons. A validated
-- receipt records the exact (path, digest) bindings it covers so the
-- driver can reuse it without revalidating while those bindings hold
-- ('checkBootReuse'); any path, digest or order drift revalidates.
-- A refused receipt never reuses.
module BootNativeGate
  ( BootNativeDocument (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , gateAutomaticBoot
  , checkBootReuse
  , renderBootNativeReceipt
  ) where

import BootValidation (BootFailure (..), validateBootTexts)
import Data.List (intercalate)
import Jstg.Json (JVal)

-- | One driver-resolved boot document. The digest is the caller-bound
-- installed-index SHA-256 hex carried for the receipt, never re-hashed
-- here.
data BootNativeDocument = BootNativeDocument
  { nativeDocPath :: !FilePath
  , nativeDocDigest :: !String
  , nativeDocText :: !String
  } deriving (Eq, Show)

-- | Reuse receipt for one automatic-boot gate run. 'BootNativeValidated'
-- carries the exact bindings the fresh pass covered, in index order;
-- 'BootNativeRefused' carries the first-refusal reason (a carried
-- historical pass can never land here).
data BootNativeReceipt
  = BootNativeValidated { validatedBindings :: ![(FilePath, String)] }
  | BootNativeRefused { refusalReasons :: ![String] }
  deriving (Eq, Show)

-- | Owner byte cap shared with 'validateBootDocuments'. Out-of-range caps
-- refuse before any document is consulted; this bound is never raised.
bootNativeCapMax :: Integer
bootNativeCapMax = 16777216

-- | Pure automatic-boot gate over caller-resolved inputs. An empty
-- document list validates vacuously with no bindings (parity with
-- 'validateBootTexts' on the empty index).
gateAutomaticBoot :: JVal -> Integer -> [BootNativeDocument] -> BootNativeReceipt
gateAutomaticBoot _ cap _docs
  | cap < 0 || cap > bootNativeCapMax =
      BootNativeRefused
        [ "boot native gate cap " ++ show cap
            ++ " outside 0..16777216; refusing before any document"
        ]
gateAutomaticBoot schema _ docs =
  case validateBootTexts schema [(nativeDocPath doc, nativeDocText doc) | doc <- docs] of
    Right () ->
      BootNativeValidated [(nativeDocPath doc, nativeDocDigest doc) | doc <- docs]
    Left failure -> BootNativeRefused [renderBootFailure failure]

-- | Reuse check: a validated receipt covers exactly its recorded bindings
-- in index order. A refused receipt never reuses.
checkBootReuse :: BootNativeReceipt -> [(FilePath, String)] -> Bool
checkBootReuse (BootNativeValidated bindings) current = bindings == current
checkBootReuse (BootNativeRefused _) _ = False

-- | Threading shape for the driver gate: validated bindings out, or the
-- refusal reason the caller reports (the 'JarBootJava' line).
renderBootNativeReceipt :: BootNativeReceipt -> Either String [(FilePath, String)]
renderBootNativeReceipt (BootNativeValidated bindings) = Right bindings
renderBootNativeReceipt (BootNativeRefused reasons) = Left (intercalate "; " reasons)

renderBootFailure :: BootFailure -> String
renderBootFailure (BootInput failure) = "boot native input refusal: " ++ show failure
renderBootFailure (BootSemantic path stage reason) =
  "boot native refusal for " ++ path ++ " at " ++ stage ++ ": " ++ reason
