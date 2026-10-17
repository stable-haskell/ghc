-- SPDX-License-Identifier: Apache-2.0
-- | Full native JSTG admission pipeline: canonical text, bound
-- schema, header, then composed semantics -- in that order, from
-- public slice APIs only.
--
-- Pipeline (each stage's contract is its own module's; this module
-- only orders and conjoins):
--
-- 1. 'CanonicalValidate.validateCanonical' over the raw document
--    text (caller supplies strict-UTF8-decoded 'String'; byte
--    encoding remains a caller prerequisite).
-- 2. JSON parse ('Jstg.Json.parseJson'); a syntax error is a
--    'Fail', never silent.
-- 3. 'SchemaValidate.validateSchema' with the caller-bound exact
--    pinned schema document (schema hash binding, e.g.
--    @28acda00@, is the CALLER's job; this module never fetches a
--    schema and never defaults one).
-- 4. 'HeaderValidate.validateHeader' over the document.
-- 5. 'Composer.validateComposed' (envelope + deep legs +
--    V3\/V4.1\/V4.2 slices) over the document.
--
-- Conjunction keeps refusal priority: the first 'Fail' wins, else
-- the first 'Uncovered' wins, else 'Pass'. In particular an
-- envelope 'Pass' here genuinely discharges the slices'
-- schema\/header precondition -- unlike a bare 'Composer' call,
-- whose envelope alone does NOT establish full schema or header
-- standing. Do not promote a bare composed pass to this
-- pipeline's verdict.
--
-- What 'Pass' does NOT cover (each stays a separate consumer):
-- V4.3 external-table exactness, V9 constructor\/tycon tables,
-- feature flags, literal ranges, declaration\/op metadata, and
-- resource admission ('ResourceAdmission': layout integrity and
-- carried production obligations). This pipeline is admission of
-- the document's shape and composed semantics only -- not driver
-- completion, not a compiler proof, not full production
-- validation.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base only plus
-- the committed sibling modules (imported read-only, never
-- edited).
module FullValidation
  ( validatePipeline
  , validatePipelineJson
  ) where

import qualified CanonicalValidate
import qualified Composer
import qualified HeaderValidate
import Jstg.Json (JVal (..), parseJson)
import qualified SchemaValidate
import Validate (Verdict (..))

-- | Parse then run the pipeline; a JSON syntax error is a 'Fail'.
validatePipelineJson :: JVal -> String -> Verdict
validatePipelineJson schema raw =
  case parseJson raw of
    Left err -> Fail ("json syntax: " ++ err)
    Right doc -> validatePipeline schema raw doc

-- | Full pipeline over raw text plus its parsed document. The raw
-- text feeds the canonical leg; the parsed document feeds schema,
-- header, and composed legs. Stages conjoin with refusal
-- priority: first 'Fail', else first 'Uncovered', else 'Pass'.
validatePipeline :: JVal -> String -> JVal -> Verdict
validatePipeline schema raw doc =
  combine
    [ CanonicalValidate.validateCanonical raw
    , SchemaValidate.validateSchema schema doc
    , HeaderValidate.validateHeader doc
    , Composer.validateComposed doc
    ]

-- | Verdict conjunction with refusal priority: the first 'Fail'
-- wins, else the first 'Uncovered' wins, else 'Pass'. In
-- particular 'Uncovered' never becomes a pass.
combine :: [Verdict] -> Verdict
combine = foldr step Pass
  where
    step (Fail err) _ = Fail err
    step (Uncovered _) (Fail err) = Fail err
    step (Uncovered u) _ = Uncovered u
    step Pass rest = rest
