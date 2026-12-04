-- SPDX-License-Identifier: Apache-2.0
-- | Full native JSTG admission pipeline: canonical text, bound
-- schema, header, then every delivered semantic slice, then the
-- composed deep legs -- as PHASE BARRIERS over a SINGLE parsed
-- tree, from public slice APIs only.
--
-- Barrier order (each stage MUST 'Pass' before the next runs; the
-- first 'Fail' or 'Uncovered' returns immediately -- later stages
-- never evaluate on an unmet precondition):
--
-- 1. 'CanonicalValidate.validateCanonical' over the raw document
--    text FIRST, before any recursive parse: the canonical
--    preflight bounds text size and caps container depth at 2048
--    (see Note [Sequential statement chains and container depth] in
--    CanonicalValidate), so the
--    unbounded recursive parser below sees only bounded raw input.
--    (Caller supplies strict-UTF8-decoded 'String'; byte encoding
--    remains a caller prerequisite, as does the exact schema hash.)
-- 2. Single JSON parse ('Jstg.Json.parseJson'); a syntax error is
--    a 'Fail'. The resulting tree is the ONLY document every later
--    stage sees -- there is no second parsed input to diverge
--    from the canonical text (no canonicalize-one\/judge-another
--    substitution).
-- 3. 'SchemaValidate.validateSchema' with the caller-bound exact
--    pinned schema document (this module never fetches a schema
--    and never defaults one). The boot pipeline
--    ('validateBootPipelineStages') substitutes the boot document
--    domain 'SchemaValidate.validateBootSchema' here and nowhere else.
-- 4. 'HeaderValidate.validateHeader'.
-- 5. 'FeatureValidate.validateFeatures' (V2.5).
-- 6. 'ExternalValidate.validateExternals' (V4.3).
-- 7. 'MetadataValidate.validateMetadata' (V6.4\/V6.6).
-- 8. 'LiteralValidate.validateLiterals' (V7.2).
-- 9. 'TableValidate.validateTables' (V9.1\/V9.2\/V9.3).
-- 10. 'Composer.validateComposed' (envelope + deep legs +
--    V3\/V4.1\/V4.2 slices) as the deep closer.
--
-- An envelope 'Pass' inside this pipeline genuinely discharges the
-- slices' schema\/header precondition -- unlike a bare 'Composer'
-- call, whose envelope alone does NOT establish full schema or
-- header standing. Do not promote a bare composed pass to this
-- pipeline's verdict.
--
-- What 'Pass' does NOT cover: resource admission
-- ('ResourceAdmission': layout integrity and carried production
-- obligations stays a separate IO obligation). This pipeline is
-- admission of the document's text, shape, and semantics only --
-- not driver completion, not a compiler proof.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base only plus
-- the committed sibling modules (imported read-only, never
-- edited).
module FullValidation
  ( validatePipeline
  , validatePipelineStages
  , validateBootPipelineStages
  ) where

import BootCanonicalJson (BootDecodeFailure (..), decodeBootCanonical)
import qualified CanonicalValidate
import qualified Composer
import qualified ExternalValidate
import qualified FeatureValidate
import qualified HeaderValidate
import Jstg.Json (JVal (..))
import qualified LiteralValidate
import qualified MetadataValidate
import qualified SchemaValidate
import qualified TableValidate
import Validate (Verdict (..))

-- | One pipeline stage: its name (for refusal diagnostics) and its
-- verdict over the single parsed tree.
type Stage = (String, Verdict)

-- | Public admission over raw text ONLY: canonical preflight,
-- then a single parse, then barrier stages over that one tree.
-- The first non-'Pass' stage returns immediately. The document tree
-- comes from 'CanonicalValidate.validateCanonicalDoc', so the raw
-- text is parsed once, not once for the canonical gate and again for
-- the stages: the dropped second-parse branch was unreachable
-- ('validateCanonicalDoc' returns 'Right' exactly when the canonical
-- gate passes, and 'parseJson' is pure, so the staged tree is the
-- tree a second parse would have produced).
validatePipeline :: JVal -> String -> Verdict
validatePipeline schema raw =
  case CanonicalValidate.validateCanonicalDoc raw of
    Left verdict -> verdict
    Right doc -> runBarriers (stages schema doc)

-- | Stage-by-stage verdicts for diagnostics (same barrier order;
-- stages past the first refusal are reported as barred, never
-- evaluated).
validatePipelineStages :: JVal -> String -> [Stage]
validatePipelineStages schema raw =
  case CanonicalValidate.validateCanonicalDoc raw of
    Left verdict -> [("canonical", verdict)]
    Right doc -> ("canonical", Pass) : ("parse", Pass) : takeBarriers (stages schema doc)

-- | Boot-only admission over raw text: a SINGLE 'decodeBootCanonical'
-- over the raw document, then the SAME private barrier stages below.
-- Caller prerequisites: strict-UTF8-decoded 'String' and the 16 MiB
-- byte cap already enforced before this call (the decoder checks its
-- own character domain, not the caller's byte budget or encoding).
-- 'BootMalformed' is a canonical 'Fail'; 'BootLimit' is a canonical
-- 'Uncovered'. Diagnostics use fixed fields only (offset\/reason\/
-- name\/counts), never input fragments. This adds no raw-'JVal'
-- admission API and changes none of the existing stages.
validateBootPipelineStages :: JVal -> String -> [Stage]
validateBootPipelineStages schema raw =
  case decodeBootCanonical raw of
    Left (BootMalformed offset reason) -> [("canonical", Fail ("boot canonical at " ++ show offset ++ ": " ++ reason))]
    Left (BootLimit offset name observed limit) -> [("canonical", Uncovered ("boot " ++ name ++ " at " ++ show offset ++ ": " ++ show observed ++ ">" ++ show limit))]
    Right doc -> ("canonical", Pass) : ("parse", Pass) : takeBarriers (bootStages schema doc)

-- | All barrier stages over the single parsed tree, in order.
stages :: JVal -> JVal -> [Stage]
stages = stagesWith SchemaValidate.validateSchema

-- | Boot barrier stages: identical order and slices; only the schema stage
-- uses the boot document domain ('SchemaValidate.validateBootSchema').
-- 'validateBootPipelineStages' is the ONLY selector of this list.
bootStages :: JVal -> JVal -> [Stage]
bootStages = stagesWith SchemaValidate.validateBootSchema

-- | Barrier stage list parameterized by the schema-stage entry. Ordinary
-- admission selects 'SchemaValidate.validateSchema'; boot admission selects
-- 'SchemaValidate.validateBootSchema'; no other selector exists.
stagesWith :: (JVal -> JVal -> Verdict) -> JVal -> JVal -> [Stage]
stagesWith schemaStage schema doc =
  [ ("schema", schemaStage schema doc)
  , ("header", HeaderValidate.validateHeader doc)
  , ("features", FeatureValidate.validateFeatures doc)
  , ("externals", ExternalValidate.validateExternals doc)
  , ("metadata", MetadataValidate.validateMetadata doc)
  , ("literals", LiteralValidate.validateLiterals doc)
  , ("tables", TableValidate.validateTables doc)
  , ("composed", Composer.validateComposed doc)
  ]

-- | Barrier conjunction: the first non-'Pass' wins immediately.
runBarriers :: [Stage] -> Verdict
runBarriers [] = Pass
runBarriers ((_, Pass) : rest) = runBarriers rest
runBarriers ((_, verdict) : _) = verdict

-- | Diagnostic prefix: stages through the first refusal, then one
-- marker showing the rest never evaluated.
takeBarriers :: [Stage] -> [Stage]
takeBarriers [] = []
takeBarriers ((name, Pass) : rest) = (name, Pass) : takeBarriers rest
takeBarriers ((name, verdict) : _) = [(name, verdict), ("barred", Uncovered "later stages not evaluated past refusal")]
