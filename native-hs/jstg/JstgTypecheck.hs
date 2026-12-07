-- SPDX-License-Identifier: Apache-2.0
-- | Bounded admission gate for the unified JSTG/MSTG binary contract
-- (the @jstg-typecheck@ slice): canonical JSTG text on one side,
-- canonical @BMSTG@ 3.0 bytes on the other, decided through one
-- front door.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, @base@ plus
-- @bytestring@ and the committed sibling modules (imported
-- read-only; this slice owns no parser or codec fork).
--
-- Note [W180 unified JSTG/MSTG binary contract gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module is the single front door for the unified contract.
-- Text admission is owned by 'CanonicalValidate' (V1.1: source-text
-- cap, container preflight, canonical render; the caller supplies a
-- strict-UTF8-decoded 'String', mirroring 'FullValidation'): this
-- module adds no second text parser and no new text rule.
--
-- Binary admission is 'checkBinaryFrame': the frame must thaw under
-- the bounded decoder (magic and version check, canonical ULEB128,
-- nesting budget, truncation and trailing-byte refusal -- See Note
-- [W180 bounded BMSTG decode] in 'MstgCodec') AND re-freeze to the
-- exact input bytes. The byte-identity check refuses
-- non-canonical-but-decodable encodings (overlong lengths, padding)
-- that a bare thaw would admit, so admission means canonical form,
-- not merely decodable form.
--
-- 'BMSTG' carries no back-references, so a reference cycle cannot be
-- expressed; the nesting budget is the cycle/blow-up guard,
-- mirroring the depth bound on the JSON front door (see Note [W179
-- JSON decoder bounds] in 'Jstg.Json').
--
-- What admission does NOT cover: scope, arity, representation and
-- table semantics stay with the slice validators (the @V*@ rules);
-- resource admission (input byte budgets, scheduler limits) stays a
-- caller obligation -- the byte length is reported, never capped,
-- here.
module JstgTypecheck
  ( FrameReport (..)
  , checkBinaryFrame
  , checkCanonicalText
  ) where

import qualified Data.ByteString as BS
import CanonicalValidate (validateCanonical)
import MstgAst (MstgModule (..))
import MstgCodec (freezeBinary, thawBinary)
import Validate (Verdict (..))

-- | Summary of an admitted binary frame: the module identity, the
-- exact admitted byte length, and the top-level item count (a
-- shape hint for callers; semantic standing stays with the slice
-- validators).
data FrameReport = FrameReport
  { reportUnit :: String
  , reportName :: String
  , reportBytes :: Int
  , reportItems :: Int
  } deriving (Eq, Show)

-- | Text side of the contract: canonical admission exactly as
-- 'CanonicalValidate' decides it (see Note [W180 unified
-- JSTG/MSTG binary contract gate]).
checkCanonicalText :: String -> Verdict
checkCanonicalText = validateCanonical

-- | Binary side of the contract: the frame must thaw under the
-- bounded decoder and re-freeze to the identical bytes (see Note
-- [W180 unified JSTG/MSTG binary contract gate]). Corrupt,
-- truncated, over-deep and non-canonical frames are 'Left'.
checkBinaryFrame :: BS.ByteString -> Either String FrameReport
checkBinaryFrame bytes = do
  mm <- thawBinary bytes
  if freezeBinary mm == bytes
    then Right (FrameReport (mstgUnit mm) (mstgName mm) (BS.length bytes) (length (mstgItems mm)))
    else Left "non-canonical .bmstg encoding"
