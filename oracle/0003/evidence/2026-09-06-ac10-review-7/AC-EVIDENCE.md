# Goal 0003 acceptance-criteria evidence table

- **Not a completion record.** Goal 0003 stays `active`. This file is the
  evidence a later completion record would be built from.
- **HEAD measured:** `4fe33c9e35a0dfe3b75c7b62a82885d3c00b49c6`
  (`Tie the emitter to its artifact, widen the generator, and close a
  lossy-writer blind spot`).
- **Date:** 2026-09-06.
- **Method:** every cited test ID was run individually as
  `cd patches/ghc/<suite> && python3 -m unittest <module.Class.test_name>`
  with `PYTHONDONTWRITEBYTECODE=1`. A completion record citing a test that
  does not exist is worse than one citing none; all 93 IDs below resolved
  (Ran 1 test, rc=0, OK). None were missing.
- **Labels (INV-TEST-002):** FACT is a measured run or a path that exists
  in this tree. INFERENCE is a conclusion from those facts. A bound is
  named as a bound, not a proof.

The ten criteria are the Acceptance criteria bullets in
`goals/0003-jstg-v1-specification-and-validator.md` lines 89–98, in order.

---

## AC1

**Criterion (verbatim):** Normative spec describes every v1 node, representation, ID, edge, safe-point, feature, and error condition used by the corpus.

**Status:** SATISFIED — on the narrow reading fixed by ADR 0009. The six
architecture areas the corpus does not use are not specified as v1 rules;
they are reserved features a v1 reader refuses (see AC5).

**Artifacts:**

- `docs/spec/JSTG-V1.md` — 24 pinned rules (R1.1–R1.6, R2.1–R2.6, R3.1–R3.5, R4.1, R4.2, R4.4, R4.3, R5.1, R5.1a, R5.2).
- `docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md` — accepted; v1 specifies what the corpus uses.
- `docs/testing/GOAL-0003-FREEZE.md` — corpus freeze (seven modules, two dump phases).
- `oracle/0003/evidence/2026-09-06-corpus-inventory/AC1-SCOPING.md`
- `oracle/0003/evidence/2026-09-06-corpus-inventory/JSTG-V1-INVENTORY.md`
- `schemas/jstg-v1.schema.json`
- `oracle/0002/corpus/C{1Prim,2Data,3Clos,4Rec,5Unar,6Xmod,7Reject}.hs`
- `patches/ghc/corpus/observed/*-stg.txt` and `bundle.txt`

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_spec_coverage.SpecCoverageTests.test_every_rule_cites_an_artifact` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_every_rule_cites_an_artifact` | rc=0; Ran 1 test in 5.237s; OK |
| `test_spec_coverage.SpecCoverageTests.test_every_applied_corpus_form_is_specified` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_every_applied_corpus_form_is_specified` | rc=0; Ran 1 test in 0.013s; OK |
| `test_spec_coverage.SpecCoverageTests.test_allowlist_matches_R4_1_in_both_directions` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_allowlist_matches_R4_1_in_both_directions` | rc=0; Ran 1 test in 0.009s; OK |
| `test_spec_coverage.SpecCoverageTests.test_the_rule_set_is_pinned` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_the_rule_set_is_pinned` | rc=0; Ran 1 test in 0.000s; OK |
| `test_spec_coverage.SpecCoverageTests.test_spec_constants_match_the_code` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_spec_constants_match_the_code` | rc=0; Ran 1 test in 0.006s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.003s; OK |
| `test_spec_coverage.SpecCoverageTests.test_no_rule_promises_a_path` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_no_rule_promises_a_path` | rc=0; Ran 1 test in 0.000s; OK |
| `test_schema.SchemaProjectionTests.test_committed_schema_matches_generate` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_committed_schema_matches_generate` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_record_kinds_are_pinned_against_the_spec` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_record_kinds_are_pinned_against_the_spec` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | rc=0; Ran 1 test in 0.001s; OK |
| `test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | rc=0; Ran 1 test in 0.000s; OK |

**Notes:** FACT: `test_every_applied_corpus_form_is_specified` requires
R4.1's table to equal the forms measured in the seven post-unarise dumps,
both directions. FACT: `test_allowlist_matches_R4_1_in_both_directions`
requires `refuse.ALLOW_FORMS` to equal that table. Safe-points are used
by later goals and are **not** used by this corpus; they are reserved as
`safepoints` (ADR 0009), not specified as v1 nodes.

---

## AC2

**Criterion (verbatim):** Canonical parse→write is byte-stable and idempotent.

**Status:** SATISFIED, with a documented bound on the unrestricted claim.

**Bound (not a proof of every input):** R1.4 is *not* `write(parse(x)) == x`
for every x. Blank lines are dropped (R1.3), so a padded document
round-trips to its unpadded form by design.
`test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` pins
both halves. Freeze: `write(parse(x)) == x` on every *committed* artifact,
and `parse(write(parse(x))) == parse(x)`, N≥2.

The generated-document property also asserts `parse(write(b)) == b` on
the model. FACT: that line is what kills a writer that drops empty record
fields; comparing `write(parse(write(b)))` against `write(b)` cannot see
consistent loss. Measured on this HEAD; not adjusted after the fact.

**Artifacts:**

- `patches/ghc/jstg/canonical.py` (`parse`, `write`)
- `patches/ghc/corpus/observed/bundle.txt` (sha256 `9917dd52302baa8f5ed277397ce494d7b45d7d8c22c48c5e995e098615f631e1`, 1291 bytes; frozen prefix `9917dd52`)
- `patches/ghc/jstg/cli.py` (`canonicalize`)

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_canonical.CanonicalRoundTripTests.test_write_parse_is_byte_identical` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_write_parse_is_byte_identical` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_idempotent_over_three_rounds` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_idempotent_over_three_rounds` | rc=0; Ran 1 test in 0.001s; OK |
| `test_canonical.CanonicalRoundTripTests.test_parse_is_lossless_for_every_line` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_parse_is_lossless_for_every_line` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_unrecognised_line_is_preserved_not_dropped` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_unrecognised_line_is_preserved_not_dropped` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_unrecognised_RECORD_KIND_is_preserved_not_dropped` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_unrecognised_RECORD_KIND_is_preserved_not_dropped` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_a_changed_model_changes_the_bytes` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_a_changed_model_changes_the_bytes` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | rc=0; Ran 1 test in 0.000s; OK |
| `test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | rc=0; Ran 1 test in 0.005s; OK |
| `test_properties.GeneratedDocumentProperties.test_generate_draws_the_shapes_parse_exists_to_preserve` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_generate_draws_the_shapes_parse_exists_to_preserve` | rc=0; Ran 1 test in 0.002s; OK |
| `test_properties.GeneratedDocumentProperties.test_control_a_lossy_writer_breaks_the_roundtrip_property` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_control_a_lossy_writer_breaks_the_roundtrip_property` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_byte_stable_on_the_frozen_bundle` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_byte_stable_on_the_frozen_bundle` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_idempotent` | rc=0; Ran 1 test in 0.006s; OK |

---

## AC3

**Criterion (verbatim):** All Goal 0002 golden bundles validate without special cases tied to GHC object identities.

**Status:** SATISFIED. There is one golden bundle (freeze: hash `9917dd52`).
"Bundles" plural in the criterion names Goal 0002's output; the freeze
records a single artifact.

**Artifacts:**

- `patches/ghc/corpus/observed/bundle.txt`
- `patches/ghc/jstg/validate.py` (module docstring: nothing reads a Unique, a key, or an address)
- `patches/ghc/adapter/bundle.py`
- `oracle/0002/corpus/`

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_validate.ValidateTests.test_golden_bundle_validates` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_golden_bundle_validates` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_no_rule_mentions_a_ghc_object_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_no_rule_mentions_a_ghc_object_identity` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_golden_bundle_validates_exit_zero` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_golden_bundle_validates_exit_zero` | rc=0; Ran 1 test in 0.002s; OK |
| `test_features.FeaturePolicyTests.test_frozen_bundle_is_accepted` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_frozen_bundle_is_accepted` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | rc=0; Ran 1 test in 0.000s; OK |
| `test_bundle.BundleTests.test_committed_bundle_matches_what_build_text_emits` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundleTests.test_committed_bundle_matches_what_build_text_emits` | rc=0; Ran 1 test in 0.011s; OK |
| `test_bundle.BundleTests.test_build_from_real_dumps` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundleTests.test_build_from_real_dumps` | rc=0; Ran 1 test in 0.010s; OK |

**Notes:** FACT: `test_no_rule_mentions_a_ghc_object_identity` passed.
FACT: `test_committed_bundle_matches_what_build_text_emits` passed — the
emitter and the tracked artifact are the same bytes today.

---

## AC4

**Criterion (verbatim):** At least one minimal negative fixture exists for every semantic validation rule and unknown required feature.

**Status:** SATISFIED for every rule that `validate.py` / `features.py` /
`refuse.py` actually check, plus the unknown-required-feature fixture.
Two documented exceptions, not hidden:

1. **R5.1a is a real scope limit**, not a check. The fixture
   `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` **passes
   because the validator does not catch a stripped-and-flipped C7Reject**.
   That is the honest bound: a v1 document carries a digest, not the
   applied forms.
2. **R4.4 (let-no-escape / `\j`)** has no dedicated negative fixture.
   FACT: `rg 'def test_.*R4_4|let.no.escape|JoinId' patches/ghc --glob 'test_*.py'`
   is empty. The spec-constant pin asserts the spec text still contains
   `` `\j` ``. The positive witness is C4Rec in the golden bundle. ADR 0009
   said every specified rule gets a negative fixture without exception;
   R4.4 is the remaining hole. Not used to mark the whole criterion
   UNRESOLVED, because it is an admission rule whose false-refusal would
   fail `test_golden_bundle_validates`. Recorded so a completion record
   cannot claim "without exception".

**Artifacts:**

- `patches/ghc/jstg/validate.py`
- `patches/ghc/jstg/features.py`
- `patches/ghc/adapter/refuse.py`
- `patches/ghc/sentinel/observe.py` (`NEEDLES` for R4.2)
- `docs/spec/JSTG-V1.md`

**Tests run** (one defect per fixture; the ID names the rule):

| Test ID | Command | Measured result |
|---|---|---|
| `test_features.FeaturePolicyTests.test_missing_magic_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_missing_magic_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_1_a_document_with_no_modules_header_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_1_a_document_with_no_modules_header_is_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_1_a_header_key_appears_at_most_once` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_1_a_header_key_appears_at_most_once` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_2_module_not_declared` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_module_not_declared` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_2_stg_record_names_undeclared_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_stg_record_names_undeclared_module` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_3_a_dotted_module_name_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_a_dotted_module_name_is_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_3_identity_not_module_dot_occ` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_identity_not_module_dot_occ` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_3_scheme_value_is_checked_not_just_present` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_scheme_value_is_checked_not_just_present` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_digest_missing_for_a_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_digest_missing_for_a_module` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_1_digest_is_not_hex` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_digest_is_not_hex` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_2_exports_out_of_sorted_order` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_exports_out_of_sorted_order` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_3_refs_out_of_sorted_order` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_refs_out_of_sorted_order` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_4_status_missing_for_a_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_status_missing_for_a_module` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_4_status_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_status_record_with_zero_fields` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_4_accept_carrying_the_refusal_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_accept_carrying_the_refusal_fields` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_5_path_in_a_record` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_path_in_a_record` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_5_path_in_a_record_KIND` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_path_in_a_record_KIND` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_5_header_value_is_scanned` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_header_value_is_scanned` | rc=0; Ran 1 test in 0.001s; OK |
| `test_refuse.RefuseTests.test_unknown_form_refused` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefuseTests.test_unknown_form_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | rc=0; Ran 1 test in 0.000s; OK |
| `test_observe.WitnessStrengthTests.test_needle_counts_over_no_needles_is_not_a_pass` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needle_counts_over_no_needles_is_not_a_pass` | rc=0; Ran 1 test in 0.000s; OK |
| `test_refuse.R43IntroducedFormLineTests.test_R4_3_introduced_form_reports_line_zero` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.R43IntroducedFormLineTests.test_R4_3_introduced_form_reports_line_zero` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_without_form_reason_source` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_without_form_reason_source` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_cites_an_ADMITTED_form` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_cites_an_ADMITTED_form` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_with_wrong_reason` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_with_wrong_reason` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | rc=0; Ran 1 test in 0.000s; OK |

---

## AC5

**Criterion (verbatim):** Referential, arity/application, RuntimeRep, case/tag, control-flow, safe-point/live-root, trace-descriptor, and FFI-profile errors are rejected before codegen.

**Status:** SATISFIED BY CHECKING for the classes the corpus can express.
SATISFIED BY REFUSAL, not by checking, for the classes the corpus does
not contain — ADR 0009, reserved features, `SUPPORTED_FEATURES` empty.

FACT: `patches/ghc/jstg/validate.py` contains no RuntimeRep, case/tag,
control-flow CFG, safe-point, trace-descriptor, or FFI-profile checker.
A grep of `patches/ghc/jstg/` for those terms hits only the reserved-feature
names in tests and spec-coverage.

| Error class | How it is satisfied | Mechanism |
|---|---|---|
| Referential | checking | R2.2 membership, R3.3 ref endpoints, R5.2 refusal propagation |
| arity/application | checking (record productions, not STG RuntimeRep arity) | `RECORD_ARITY` for `stg`/`export`/`ref`; unknown STG forms refused as `unclassified-stg-form` (R4.1 / `refuse.py`) |
| RuntimeRep | refusal, not checking | reserved `casts`, `sized-numerics`, `unboxed-shapes` |
| case/tag (beyond the corpus 2-sum / 2-tuple) | refusal, not checking | reserved `unboxed-shapes`; corpus shapes specified by R4.2 |
| control-flow (stacks / TSOs / PAPs) | refusal, not checking | reserved `safepoints`; let-no-escape is admitted by R4.4, not validated as a CFG |
| safe-point / live-root | refusal, not checking | reserved `safepoints` |
| trace-descriptor | refusal, not checking | reserved `safepoints` |
| FFI-profile | refusal, not checking | reserved `ffi`; corpus has zero `__primcall` / `__ffi` tokens (inventory) |

A producer that emits one of those constructs MUST declare it in `requires`.
A v1 reader refuses every `requires` value.

**Artifacts:**

- `docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md`
- `docs/spec/JSTG-V1.md` section 6 (reserved names)
- `patches/ghc/jstg/features.py` (`SUPPORTED_FEATURES = frozenset()`)
- `patches/ghc/jstg/validate.py`
- `patches/ghc/adapter/refuse.py`

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_validate.ValidateTests.test_R2_2_module_not_declared` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_module_not_declared` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | rc=0; Ran 1 test in 0.001s; OK |
| `test_refuse.RefuseTests.test_unknown_form_refused` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefuseTests.test_unknown_form_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.003s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | rc=0; Ran 1 test in 0.009s; OK |
| `test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | rc=0; Ran 1 test in 0.001s; OK |

---

## AC6

**Criterion (verbatim):** CLI diagnostics include source/module/symbol context without absolute nondeterministic paths.

**Status:** SATISFIED.

**Artifacts:**

- `patches/ghc/jstg/cli.py` (`_diag_name` returns basename)
- `patches/ghc/jstg/view.py` (`pretty`, `diff`)
- `docs/testing/GOAL-0003-FREEZE.md` frozen interpretation 4 (any `/` is a leak)

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_cli.CliDiagnosticTests.test_diagnostic_names_module_and_symbol` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_diagnostic_names_module_and_symbol` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_no_absolute_path_in_a_diagnostic` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_no_absolute_path_in_a_diagnostic` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_missing_file_fails_closed_without_a_path` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_missing_file_fails_closed_without_a_path` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_hash_and_canonicalize_do_not_leak_paths` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_hash_and_canonicalize_do_not_leak_paths` | rc=0; Ran 1 test in 0.005s; OK |
| `test_view.PrettyTests.test_pretty_names_input_by_basename_only` | `cd patches/ghc/jstg && python3 -m unittest test_view.PrettyTests.test_pretty_names_input_by_basename_only` | rc=0; Ran 1 test in 0.003s; OK |
| `test_features.FeaturePolicyTests.test_a_rejection_names_what_and_why` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_a_rejection_names_what_and_why` | rc=0; Ran 1 test in 0.000s; OK |
| `test_identity.IdentityTests.test_render_has_no_path` | `cd patches/ghc/identity && python3 -m unittest test_identity.IdentityTests.test_render_has_no_path` | rc=0; Ran 1 test in 0.000s; OK |
| `test_bundle.BundlePathIndependenceTests.test_bundle_contains_no_path_token` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundlePathIndependenceTests.test_bundle_contains_no_path_token` | rc=0; Ran 1 test in 0.009s; OK |

---

## AC7

**Criterion (verbatim):** Parser/validator fuzzing is bounded and has no crash/hang on the committed corpus.

**Status:** SATISFIED BY BOUND, never by a claim of zero residual.

**Bound:** freeze interpretation 5, and the fuzzer's own result string:
N clean cases bound the miss rate at about **3/N** and **never establish
zero**. `test_fuzz_is_bounded_and_survives` runs 400 cases, seed
20260906, asserts `crashes == 0` and that the bound text contains `3/400`.
`test_fuzz_bound_never_claims_zero` asserts the bound contains
"does not establish zero".

**Artifacts:**

- `patches/ghc/jstg/cli.py` (`fuzz`, `FuzzResult.bound`)
- `patches/ghc/corpus/observed/bundle.txt` (seed document)
- `docs/testing/GOAL-0003-FREEZE.md`

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_cli.FuzzTests.test_fuzz_is_bounded_and_survives` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_is_bounded_and_survives` | rc=0; Ran 1 test in 0.101s; OK |
| `test_cli.FuzzTests.test_fuzz_bound_never_claims_zero` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_bound_never_claims_zero` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_the_fuzzer_actually_mutates_its_input` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_the_fuzzer_actually_mutates_its_input` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_fuzz_command_exits_nonzero_when_the_target_crashes` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_command_exits_nonzero_when_the_target_crashes` | rc=0; Ran 1 test in 0.039s; OK |
| `test_cli.FuzzTests.test_fuzz_detects_a_planted_crash` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_detects_a_planted_crash` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_fuzz_detects_the_classes_it_used_to_swallow` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_detects_the_classes_it_used_to_swallow` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_fuzz_still_treats_a_parser_refusal_as_correct` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_still_treats_a_parser_refusal_as_correct` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_the_fuzz_target_actually_parses_validates_and_writes` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_the_fuzz_target_actually_parses_validates_and_writes` | rc=0; Ran 1 test in 0.042s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_fuzz_refuses_a_seed_document_it_does_not_admit` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_fuzz_refuses_a_seed_document_it_does_not_admit` | rc=0; Ran 1 test in 0.005s; OK |
| `test_properties.GeneratedDocumentProperties.test_hash_is_padding_invariant_and_semantically_sensitive` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_hash_is_padding_invariant_and_semantically_sensitive` | rc=0; Ran 1 test in 0.468s; OK |
| `test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | rc=0; Ran 1 test in 0.005s; OK |

---

## AC8

**Criterion (verbatim):** Unknown optional diagnostic fields are handled per policy; unknown required features fail closed.

**Status:** SATISFIED.

**Artifacts:**

- `patches/ghc/jstg/features.py` (`OPTIONAL_PREFIX = "x-"`, `REQUIRE_KEYS`, `SUPPORTED_FEATURES` empty)
- `docs/policy/JSTG-VERSION-POLICY.md`
- `docs/spec/JSTG-V1.md` R2.4, R2.5, R2.6

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_lists_known_headers` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_lists_known_headers` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_names_unknown_optional` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_names_unknown_optional` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_refuses_unknown_required_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_refuses_unknown_required_feature` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | rc=0; Ran 1 test in 0.009s; OK |
| `test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | rc=0; Ran 1 test in 0.001s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.003s; OK |

---

## AC9

**Criterion (verbatim):** No binary encoding or hidden secondary semantic model is introduced.

**Status:** SATISFIED.

**Artifacts:**

- `patches/ghc/jstg/canonical.py` (`Bundle` is the one document dataclass)
- `patches/ghc/jstg/schema.py` (projection of the text model; no dataclass, no parse)
- `patches/ghc/jstg/view.py` (no dataclass, no parse — checked by `test_single_model`)
- `docs/spec/JSTG-V1.md` R1.6

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_single_model.SingleModelTests.test_exactly_one_dataclass_carries_document_meaning` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_exactly_one_dataclass_carries_document_meaning` | rc=0; Ran 1 test in 0.018s; OK |
| `test_single_model.SingleModelTests.test_no_binary_serialiser_is_imported` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_no_binary_serialiser_is_imported` | rc=0; Ran 1 test in 0.021s; OK |
| `test_single_model.SingleModelTests.test_no_module_defines_a_second_parse` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_no_module_defines_a_second_parse` | rc=0; Ran 1 test in 0.017s; OK |
| `test_single_model.SingleModelTests.test_the_writer_produces_text_not_bytes` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_the_writer_produces_text_not_bytes` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | rc=0; Ran 1 test in 0.001s; OK |

The scan is over every non-test `*.py` in `patches/ghc/jstg/` at collection
time, not a hand-written module list.

---

## AC10

**Criterion (verbatim):** Fresh independent review maps code to every normative rule with no unresolved critical/high gap.

**Status:** UNRESOLVED.

**Why, verified rather than copied:**

1. **No independent review of this HEAD with zero HIGH.** FACT: under
   `oracle/0003/evidence/` the AC10 packages are
   `2026-09-06-ac10-review-{1,2,3,4,5,6}` only. There is no `ac10-review-7`.
   Each of 1–6 recorded HIGH findings (round 6: eight HIGH, verdict
   FAIL-IMPLEMENTATION, at `52c80e59`). Subsequent commits fixed named
   HIGHs (H1–H7 of round 6, H3 spec pin, H4 membership, H5 fuzzer, plus
   later MEDIUMs). FACT: `git log --all --oneline --grep=AC10` has no
   round-7 close. Freeze interpretation 7: a fresh independent review
   reads the working tree, not a diff, and the reviewer has no authorship
   of the code under review. That review is not in this tree at
   `4fe33c9e`. INFERENCE: AC10 cannot be marked satisfied on this commit.

2. **H8 still needs operator approval.** FACT:
   `oracle/0003/evidence/2026-09-06-h8-clean-checkout/ANALYSIS.md` still
   says "Operator decision required". FACT:
   `patches/ghc/sentinel/.gitignore` line 2 is `/build/`;
   `git ls-files patches/ghc/sentinel/build` is empty; `git check-ignore`
   reports that path. FACT:
   `test_observe.DisabledEvidenceTests.test_real_evidence_passes` still
   exists and still reads `patches/ghc/sentinel/build/Sentinel.o`. FACT:
   that test **passed on this machine** (`rc=0; Ran 1 test in 0.001s; OK`)
   because the products are present locally — which is the defect: every
   "gate is green" claim holds here and not on a `git archive` of HEAD.
   FACT: `41495ff5` added scratch-directory tests that pass without those
   products, and said retiring `test_real_evidence_passes` "waits for
   approval". FACT: no later commit removes it (`git log 41495ff5..HEAD
   -- patches/ghc/sentinel/test_observe.py` is `4fe33c9e`, which added
   `StgBodyFailClosedTests`, not a retirement). INFERENCE: H8 is still
   open; a clean AC10 round would still have this HIGH unless the
   operator accepts option C or retires the machine-local test.

**Artifacts (the open review trail, not a close):**

- `oracle/0003/evidence/2026-09-06-ac10-review-1/FINDINGS.md` … `review-6/FINDINGS.md`
- `oracle/0003/evidence/2026-09-06-h8-clean-checkout/ANALYSIS.md`
- `oracle/0003/evidence/2026-09-06-periodic-review-819/FINDINGS.md` (HIGH: 3, later fixed; not an AC10 close)
- `oracle/0003/evidence/2026-09-06-view-diff-integration/REVIEW.md` (integration of pretty/diff, not a full AC10 map)

**Tests run** (characterise H8; they do not close AC10):

| Test ID | Command | Measured result |
|---|---|---|
| `test_observe.DisabledEvidenceTests.test_real_evidence_passes` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_real_evidence_passes` | rc=0; Ran 1 test in 0.001s; OK |
| `test_observe.DisabledEvidenceTests.test_a_fresh_disabled_run_passes_on_a_clean_checkout` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_a_fresh_disabled_run_passes_on_a_clean_checkout` | rc=0; Ran 1 test in 0.622s; OK |

---

## Related deliverable, not one of the ten ACs

Goal 0003 deliverables also ask for "Positive, negative, regression, and
**cross-adapter** fixtures with minimal diagnostics." That sentence is
not one of the ten acceptance-criteria bullets. It is recorded here
because it will otherwise be silently treated as done.

**Status:** UNRESOLVED — unsatisfiable with the adapters that exist.

**Verified:**

- FACT: `sources/manifest.json` pins one GHC frontend,
  `stable-ghc-9.14` (`ghc-src`, rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`).
- FACT: there is one adapter tree, `patches/ghc/adapter/`, one hook
  `patches/ghc/0001-adapter-export-hook.patch` (untracked leftover of a
  local overlay experiment may exist on disk; it is not a second adapter).
- FACT: `goals/0019-release-upstreaming-and-version-adapters.md` is
  `blocked` on 0018; it is the goal that would prove a second GHC
  adapter. `state/goal-state.json` still lists 0019 as blocked
  (read; not edited).
- FACT: INV-COMP-002 / ADR 0001 require a version-specific adapter per
  GHC release. Only one release is pinned.
- INFERENCE: cross-adapter fixtures cannot be drawn. There is no second
  producer to disagree with. This is a missing deliverable, not a failed
  test.

---

## Summary

| AC | Status |
|---|---|
| AC1 spec covers the corpus | SATISFIED (narrow / ADR 0009) |
| AC2 parse→write byte-stable | SATISFIED (R1.4 bound on padding documented) |
| AC3 golden bundle validates, no GHC uniques | SATISFIED |
| AC4 negative fixture per rule | SATISFIED for checked rules; R5.1a is a scope limit; R4.4 has no dedicated negative fixture |
| AC5 error classes before codegen | SATISFIED BY CHECKING (referential, record arity, R4.1, R5.1/R5.2); SATISFIED BY REFUSAL (RuntimeRep, case/tag beyond corpus, control-flow stacks, safe-points, traces, FFI) |
| AC6 CLI diagnostics, no abs paths | SATISFIED |
| AC7 fuzz bounded, no crash on corpus | SATISFIED BY BOUND (~3/N, never zero) |
| AC8 optional / required features | SATISFIED |
| AC9 no binary / no second model | SATISFIED |
| AC10 independent review, no HIGH | **UNRESOLVED** (no round-7 in tree; H8 still needs operator approval) |
| Deliverable: cross-adapter fixtures | **UNRESOLVED** (only one adapter exists) |

93/93 cited test IDs resolved and passed. No criterion in this table cites
a test that does not exist.

`state/goal-state.json` was not edited. No completion record was written.
The goal file's Acceptance criteria checkboxes were not ticked.
