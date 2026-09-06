# Goal 0003 acceptance-criteria evidence table (v2)

- **Not a completion record.** Goal 0003 stays `active`. This file refreshes
  `agent-scratch/GOAL-0003-AC-EVIDENCE.md` (v1) at a later HEAD, for the
  same reason the freeze inventory was rechecked: values under a moving
  target must not be ratified stale.
- **HEAD measured:** `c37b6ed2f37a4189f26092cca4b1e95d53a32f87`
- **Date:** 2026-09-06
- **Method:** every cited test ID was run individually as
  `cd patches/ghc/<suite> && python3 -m unittest <module.Class.test_name>`
  with `PYTHONDONTWRITEBYTECODE=1`. Results are **not** carried forward
  from v1. 103 unique IDs, all resolved, all rc=0 / Ran 1 / OK.
- **v1 comparison:** v1 cited 92 unique IDs. TWO no longer resolve
  (see below). Twelve IDs are new since v1 (rounds 8 and 9).

## v1 IDs that no longer resolve

| v1 ID | Why |
|---|---|
| `test_spec_coverage.SpecCoverageTests.test_no_rule_promises_a_path` | Renamed this session because the old name overstated the assertion. Replacement: `test_spec_coverage.SpecCoverageTests.test_R3_5_states_the_prohibition_the_code_enforces`. |
| `test_observe.DisabledEvidenceTests.test_unrelated_text_without_evidence_fails_closed` | Renamed this session for the SAME reason: the name promised the TEXT was what failed it, while with no exit file and no products the call returns 2 at the missing-arguments arm and the content is never reached. Replacement: `test_observe.DisabledEvidenceTests.test_arbitrary_content_still_needs_the_evidence_arguments`. **Added by the governor: the table declared one stale ID and cited this second one as live.** |

A second rename in the suite was **not** a v1 cited ID, recorded so a
future table does not resurrect it:
`test_observe.DisabledEvidenceTests.test_unrelated_text_without_evidence_fails_closed`
→ `test_arbitrary_content_still_needs_the_evidence_arguments` (the old
name promised the *text* failed the check; the missing-arguments arm
fires first).

The ten criteria are the Acceptance criteria bullets in
`goals/0003-jstg-v1-specification-and-validator.md` lines 89–98, in order.

---

## AC1

**Criterion (verbatim):** Normative spec describes every v1 node, representation, ID, edge, safe-point, feature, and error condition used by the corpus.

**Status:** SATISFIED — on the narrow reading fixed by ADR 0009. The six
architecture areas the corpus does not use are reserved features a v1
reader refuses (see AC5).

**Artifacts:** `docs/spec/JSTG-V1.md`, `docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md`,
`docs/testing/GOAL-0003-FREEZE.md`, `schemas/jstg-v1.schema.json`,
`oracle/0002/corpus/`, `patches/ghc/corpus/observed/`.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_spec_coverage.SpecCoverageTests.test_every_rule_cites_an_artifact` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_every_rule_cites_an_artifact` | rc=0; Ran 1 test in 11.417s; OK |
| `test_spec_coverage.SpecCoverageTests.test_every_applied_corpus_form_is_specified` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_every_applied_corpus_form_is_specified` | rc=0; Ran 1 test in 0.012s; OK |
| `test_spec_coverage.SpecCoverageTests.test_allowlist_matches_R4_1_in_both_directions` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_allowlist_matches_R4_1_in_both_directions` | rc=0; Ran 1 test in 0.012s; OK |
| `test_spec_coverage.SpecCoverageTests.test_the_rule_set_is_pinned` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_the_rule_set_is_pinned` | rc=0; Ran 1 test in 0.000s; OK |
| `test_spec_coverage.SpecCoverageTests.test_spec_constants_match_the_code` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_spec_constants_match_the_code` | rc=0; Ran 1 test in 0.010s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.005s; OK |
| `test_spec_coverage.SpecCoverageTests.test_R3_5_states_the_prohibition_the_code_enforces` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_R3_5_states_the_prohibition_the_code_enforces` | rc=0; Ran 1 test in 0.006s; OK |
| `test_spec_coverage.SpecCoverageTests.test_R4_2_shapes_are_pinned` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_R4_2_shapes_are_pinned` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_committed_schema_matches_generate` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_committed_schema_matches_generate` | rc=0; Ran 1 test in 0.002s; OK |
| `test_schema.SchemaProjectionTests.test_record_kinds_are_pinned_against_the_spec` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_record_kinds_are_pinned_against_the_spec` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | rc=0; Ran 1 test in 0.002s; OK |
| `test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | rc=0; Ran 1 test in 0.000s; OK |
| `test_refuse.RefusalEvasionTests.test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefusalEvasionTests.test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` | rc=0; Ran 1 test in 0.000s; OK |

---

## AC2

**Criterion (verbatim):** Canonical parse→write is byte-stable and idempotent.

**Status:** SATISFIED, with a documented bound on the unrestricted claim.
R1.4 is not `write(parse(x)) == x` for every x (blank lines dropped).
R1.1 (LF, trailing newline) is now enforced at the reader, not only
stated in the spec.

**Artifacts:** `patches/ghc/jstg/canonical.py`, `patches/ghc/jstg/cli.py`
(`_read_bundle`), `patches/ghc/corpus/observed/bundle.txt`.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_canonical.CanonicalRoundTripTests.test_write_parse_is_byte_identical` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_write_parse_is_byte_identical` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_idempotent_over_three_rounds` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_idempotent_over_three_rounds` | rc=0; Ran 1 test in 0.002s; OK |
| `test_canonical.CanonicalRoundTripTests.test_parse_is_lossless_for_every_line` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_parse_is_lossless_for_every_line` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_unrecognised_line_is_preserved_not_dropped` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_unrecognised_line_is_preserved_not_dropped` | rc=0; Ran 1 test in 0.001s; OK |
| `test_canonical.CanonicalRoundTripTests.test_unrecognised_RECORD_KIND_is_preserved_not_dropped` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_unrecognised_RECORD_KIND_is_preserved_not_dropped` | rc=0; Ran 1 test in 0.001s; OK |
| `test_canonical.CanonicalRoundTripTests.test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_a_changed_model_changes_the_bytes` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_a_changed_model_changes_the_bytes` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | rc=0; Ran 1 test in 0.000s; OK |
| `test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | rc=0; Ran 1 test in 0.004s; OK |
| `test_properties.GeneratedDocumentProperties.test_generate_draws_the_shapes_parse_exists_to_preserve` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_generate_draws_the_shapes_parse_exists_to_preserve` | rc=0; Ran 1 test in 0.001s; OK |
| `test_properties.GeneratedDocumentProperties.test_control_a_lossy_writer_breaks_the_roundtrip_property` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_control_a_lossy_writer_breaks_the_roundtrip_property` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_byte_stable_on_the_frozen_bundle` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_byte_stable_on_the_frozen_bundle` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_canonicalize_is_idempotent` | rc=0; Ran 1 test in 0.008s; OK |
| `test_cli.CliDiagnosticTests.test_R1_1_the_frozen_bundle_still_passes_both_clauses` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_R1_1_the_frozen_bundle_still_passes_both_clauses` | rc=0; Ran 1 test in 0.003s; OK |

---

## AC3

**Criterion (verbatim):** All Goal 0002 golden bundles validate without special cases tied to GHC object identities.

**Status:** SATISFIED. One golden bundle.

**Artifacts:** `patches/ghc/corpus/observed/bundle.txt`,
`patches/ghc/jstg/validate.py`, `patches/ghc/adapter/bundle.py`.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_validate.ValidateTests.test_golden_bundle_validates` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_golden_bundle_validates` | rc=0; Ran 1 test in 0.002s; OK |
| `test_validate.ValidateTests.test_no_rule_mentions_a_ghc_object_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_no_rule_mentions_a_ghc_object_identity` | rc=0; Ran 1 test in 0.005s; OK |
| `test_cli.CliDiagnosticTests.test_golden_bundle_validates_exit_zero` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_golden_bundle_validates_exit_zero` | rc=0; Ran 1 test in 0.012s; OK |
| `test_features.FeaturePolicyTests.test_frozen_bundle_is_accepted` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_frozen_bundle_is_accepted` | rc=0; Ran 1 test in 0.000s; OK |
| `test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | `cd patches/ghc/jstg && python3 -m unittest test_canonical.CanonicalRoundTripTests.test_hash_matches_the_frozen_value` | rc=0; Ran 1 test in 0.000s; OK |
| `test_bundle.BundleTests.test_committed_bundle_matches_what_build_text_emits` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundleTests.test_committed_bundle_matches_what_build_text_emits` | rc=0; Ran 1 test in 0.010s; OK |
| `test_bundle.BundleTests.test_build_from_real_dumps` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundleTests.test_build_from_real_dumps` | rc=0; Ran 1 test in 0.013s; OK |

---

## AC4

**Criterion (verbatim):** At least one minimal negative fixture exists for every semantic validation rule and unknown required feature.

**Status:** SATISFIED for checked rules, with two documented exceptions:

1. **R5.1a is a real scope limit**, not a check.
   `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` passes
   because the validator does not catch a stripped-and-flipped C7Reject.
2. **R4.4** now has a dedicated fixture
   (`test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown`). v1
   recorded this as a hole; that hole is closed.

New since v1: empty `modules=` is refused; R1.1 CRLF / missing trailing
newline are refused at the single read site.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_features.FeaturePolicyTests.test_missing_magic_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_missing_magic_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CliDiagnosticTests.test_R1_1_a_CRLF_document_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_R1_1_a_CRLF_document_is_refused` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_R1_1_a_document_without_a_trailing_newline_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_R1_1_a_document_without_a_trailing_newline_is_refused` | rc=0; Ran 1 test in 0.005s; OK |
| `test_validate.ValidateTests.test_R2_1_a_document_with_no_modules_header_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_1_a_document_with_no_modules_header_is_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_1_an_EMPTY_modules_list_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_1_an_EMPTY_modules_list_is_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R2_1_a_header_key_appears_at_most_once` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_1_a_header_key_appears_at_most_once` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_2_module_not_declared` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_module_not_declared` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_2_stg_record_names_undeclared_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_stg_record_names_undeclared_module` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_3_a_dotted_module_name_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_a_dotted_module_name_is_refused` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_3_identity_not_module_dot_occ` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_identity_not_module_dot_occ` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R2_3_scheme_value_is_checked_not_just_present` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_3_scheme_value_is_checked_not_just_present` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_digest_missing_for_a_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_digest_missing_for_a_module` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_1_digest_is_not_hex` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_digest_is_not_hex` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_2_exports_out_of_sorted_order` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_exports_out_of_sorted_order` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_refs_out_of_sorted_order` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_refs_out_of_sorted_order` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_4_status_missing_for_a_module` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_status_missing_for_a_module` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_4_status_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_status_record_with_zero_fields` | rc=0; Ran 1 test in 0.002s; OK |
| `test_validate.ValidateTests.test_R3_4_accept_carrying_the_refusal_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_4_accept_carrying_the_refusal_fields` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_5_path_in_a_record` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_path_in_a_record` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_5_path_in_a_record_KIND` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_path_in_a_record_KIND` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R3_5_header_value_is_scanned` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_5_header_value_is_scanned` | rc=0; Ran 1 test in 0.001s; OK |
| `test_refuse.RefuseTests.test_unknown_form_refused` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefuseTests.test_unknown_form_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needles_are_pinned_to_the_shapes_R4_2_names` | rc=0; Ran 1 test in 0.000s; OK |
| `test_observe.WitnessStrengthTests.test_needle_counts_over_no_needles_is_not_a_pass` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.WitnessStrengthTests.test_needle_counts_over_no_needles_is_not_a_pass` | rc=0; Ran 1 test in 0.000s; OK |
| `test_refuse.R43IntroducedFormLineTests.test_R4_3_introduced_form_reports_line_zero` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.R43IntroducedFormLineTests.test_R4_3_introduced_form_reports_line_zero` | rc=0; Ran 1 test in 0.000s; OK |
| `test_refuse.RefusalEvasionTests.test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefusalEvasionTests.test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_without_form_reason_source` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_without_form_reason_source` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_cites_an_ADMITTED_form` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_cites_an_ADMITTED_form` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_1_refusal_with_wrong_reason` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1_refusal_with_wrong_reason` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | rc=0; Ran 1 test in 0.001s; OK |

---

## AC5

**Criterion (verbatim):** Referential, arity/application, RuntimeRep, case/tag, control-flow, safe-point/live-root, trace-descriptor, and FFI-profile errors are rejected before codegen.

**Status:** SATISFIED BY CHECKING for the classes the corpus can express
(referential, record arity, R4.1, R5.1/R5.2). SATISFIED BY REFUSAL, not
by checking, for the classes the corpus does not contain — ADR 0009,
reserved features, `SUPPORTED_FEATURES` empty.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_validate.ValidateTests.test_R2_2_module_not_declared` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R2_2_module_not_declared` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_target_is_a_bare_module_not_an_identity` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_1_stg_record_with_no_digest` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_2_export_record_with_zero_fields` | rc=0; Ran 1 test in 0.001s; OK |
| `test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | `cd patches/ghc/jstg && python3 -m unittest test_validate.ValidateTests.test_R3_3_ref_record_with_one_endpoint` | rc=0; Ran 1 test in 0.001s; OK |
| `test_refuse.RefuseTests.test_unknown_form_refused` | `cd patches/ghc/adapter && python3 -m unittest test_refuse.RefuseTests.test_unknown_form_refused` | rc=0; Ran 1 test in 0.000s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.005s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | rc=0; Ran 1 test in 0.010s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_non_v1_magic` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_non_v1_magic` | rc=0; Ran 1 test in 0.014s; OK |
| `test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | rc=0; Ran 1 test in 0.001s; OK |

---

## AC6

**Criterion (verbatim):** CLI diagnostics include source/module/symbol context without absolute nondeterministic paths.

**Status:** SATISFIED.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_cli.CliDiagnosticTests.test_diagnostic_names_module_and_symbol` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_diagnostic_names_module_and_symbol` | rc=0; Ran 1 test in 0.005s; OK |
| `test_cli.CliDiagnosticTests.test_no_absolute_path_in_a_diagnostic` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_no_absolute_path_in_a_diagnostic` | rc=0; Ran 1 test in 0.005s; OK |
| `test_cli.CliDiagnosticTests.test_missing_file_fails_closed_without_a_path` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_missing_file_fails_closed_without_a_path` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CliDiagnosticTests.test_the_nonutf8_fixture_is_valid_except_for_its_encoding` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_the_nonutf8_fixture_is_valid_except_for_its_encoding` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_R1_1_a_CRLF_document_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_R1_1_a_CRLF_document_is_refused` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CliDiagnosticTests.test_R1_1_a_document_without_a_trailing_newline_is_refused` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CliDiagnosticTests.test_R1_1_a_document_without_a_trailing_newline_is_refused` | rc=0; Ran 1 test in 0.005s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_hash_and_canonicalize_do_not_leak_paths` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_hash_and_canonicalize_do_not_leak_paths` | rc=0; Ran 1 test in 0.007s; OK |
| `test_view.PrettyTests.test_pretty_names_input_by_basename_only` | `cd patches/ghc/jstg && python3 -m unittest test_view.PrettyTests.test_pretty_names_input_by_basename_only` | rc=0; Ran 1 test in 0.003s; OK |
| `test_features.FeaturePolicyTests.test_a_rejection_names_what_and_why` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_a_rejection_names_what_and_why` | rc=0; Ran 1 test in 0.000s; OK |
| `test_identity.IdentityTests.test_render_has_no_path` | `cd patches/ghc/identity && python3 -m unittest test_identity.IdentityTests.test_render_has_no_path` | rc=0; Ran 1 test in 0.000s; OK |
| `test_bundle.BundlePathIndependenceTests.test_bundle_contains_no_path_token` | `cd patches/ghc/adapter && python3 -m unittest test_bundle.BundlePathIndependenceTests.test_bundle_contains_no_path_token` | rc=0; Ran 1 test in 0.016s; OK |

---

## AC7

**Criterion (verbatim):** Parser/validator fuzzing is bounded and has no crash/hang on the committed corpus.

**Status:** SATISFIED BY BOUND, never by a claim of zero residual.
N clean cases bound the miss rate at about **3/N** and **never establish
zero**. `test_fuzz_is_bounded_and_survives` asserts the bound text
contains `3/400`.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_cli.FuzzTests.test_fuzz_is_bounded_and_survives` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_is_bounded_and_survives` | rc=0; Ran 1 test in 0.215s; OK |
| `test_cli.FuzzTests.test_fuzz_bound_never_claims_zero` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_bound_never_claims_zero` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.FuzzTests.test_the_fuzzer_actually_mutates_its_input` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_the_fuzzer_actually_mutates_its_input` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_fuzz_command_exits_nonzero_when_the_target_crashes` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_command_exits_nonzero_when_the_target_crashes` | rc=0; Ran 1 test in 0.061s; OK |
| `test_cli.FuzzTests.test_fuzz_detects_a_planted_crash` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_detects_a_planted_crash` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.FuzzTests.test_fuzz_detects_the_classes_it_used_to_swallow` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_detects_the_classes_it_used_to_swallow` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.FuzzTests.test_fuzz_still_treats_a_parser_refusal_as_correct` | `cd patches/ghc/jstg && python3 -m unittest test_cli.FuzzTests.test_fuzz_still_treats_a_parser_refusal_as_correct` | rc=0; Ran 1 test in 0.001s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_the_fuzz_target_actually_parses_validates_and_writes` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_the_fuzz_target_actually_parses_validates_and_writes` | rc=0; Ran 1 test in 0.083s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_fuzz_refuses_a_seed_document_it_does_not_admit` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_fuzz_refuses_a_seed_document_it_does_not_admit` | rc=0; Ran 1 test in 0.004s; OK |
| `test_properties.GeneratedDocumentProperties.test_hash_is_padding_invariant_and_semantically_sensitive` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_hash_is_padding_invariant_and_semantically_sensitive` | rc=0; Ran 1 test in 0.769s; OK |
| `test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_parse_write_roundtrip_is_byte_stable_and_idempotent` | rc=0; Ran 1 test in 0.004s; OK |

---

## AC8

**Criterion (verbatim):** Unknown optional diagnostic fields are handled per policy; unknown required features fail closed.

**Status:** SATISFIED.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_OPTIONAL_field_is_accepted_and_named` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | `cd patches/ghc/jstg && python3 -m unittest test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | rc=0; Ran 1 test in 0.000s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_lists_known_headers` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_lists_known_headers` | rc=0; Ran 1 test in 0.002s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_names_unknown_optional` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_names_unknown_optional` | rc=0; Ran 1 test in 0.005s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_refuses_unknown_required_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_feature_inventory_refuses_unknown_required_feature` | rc=0; Ran 1 test in 0.004s; OK |
| `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | `cd patches/ghc/jstg && python3 -m unittest test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | rc=0; Ran 1 test in 0.010s; OK |
| `test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | `cd patches/ghc/jstg && python3 -m unittest test_properties.GeneratedDocumentProperties.test_unknown_required_feature_is_refused_on_every_draw` | rc=0; Ran 1 test in 0.001s; OK |
| `test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | `cd patches/ghc/jstg && python3 -m unittest test_spec_coverage.SpecCoverageTests.test_reserved_features_match_the_policy` | rc=0; Ran 1 test in 0.005s; OK |

---

## AC9

**Criterion (verbatim):** No binary encoding or hidden secondary semantic model is introduced.

**Status:** SATISFIED.

**Tests run:**

| Test ID | Command | Measured result |
|---|---|---|
| `test_single_model.SingleModelTests.test_exactly_one_dataclass_carries_document_meaning` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_exactly_one_dataclass_carries_document_meaning` | rc=0; Ran 1 test in 0.025s; OK |
| `test_single_model.SingleModelTests.test_no_binary_serialiser_is_imported` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_no_binary_serialiser_is_imported` | rc=0; Ran 1 test in 0.027s; OK |
| `test_single_model.SingleModelTests.test_no_module_defines_a_second_parse` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_no_module_defines_a_second_parse` | rc=0; Ran 1 test in 0.022s; OK |
| `test_single_model.SingleModelTests.test_the_writer_produces_text_not_bytes` | `cd patches/ghc/jstg && python3 -m unittest test_single_model.SingleModelTests.test_the_writer_produces_text_not_bytes` | rc=0; Ran 1 test in 0.001s; OK |
| `test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | `cd patches/ghc/jstg && python3 -m unittest test_schema.SchemaProjectionTests.test_schema_module_defines_no_dataclass_and_calls_no_parse` | rc=0; Ran 1 test in 0.002s; OK |

---

## AC10

**Criterion (verbatim):** Fresh independent review maps code to every normative rule with no unresolved critical/high gap.

**Status:** UNRESOLVED.

FACT: `oracle/0003/evidence/` has AC10 reviews 1–7. Rounds 8 and 9
landed implementation fixes (this table's new IDs) but are not a
fresh independent review of *this* HEAD with zero HIGH.
FACT: `test_real_evidence_passes` still exists and still needs
`patches/ghc/sentinel/build/` products (gitignored). It passed here
because those products exist on this machine. H8 still needs an
operator decision.
INFERENCE: AC10 cannot be marked satisfied.

New since v1 on the H8 / check_disabled surface (do not close AC10):

| Test ID | Command | Measured result |
|---|---|---|
| `test_observe.DisabledEvidenceTests.test_real_evidence_passes` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_real_evidence_passes` | rc=0; Ran 1 test in 0.848s; OK |
| `test_observe.DisabledEvidenceTests.test_a_fresh_disabled_run_passes_on_a_clean_checkout` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_a_fresh_disabled_run_passes_on_a_clean_checkout` | rc=0; Ran 1 test in 1.654s; OK |
| `test_observe.DisabledEvidenceTests.test_a_failed_compile_is_not_evidence_of_a_successful_one` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_a_failed_compile_is_not_evidence_of_a_successful_one` | rc=0; Ran 1 test in 0.952s; OK |
| `test_observe.DisabledEvidenceTests.test_a_product_postdating_the_recorded_exit_fails_closed` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_a_product_postdating_the_recorded_exit_fails_closed` | rc=0; Ran 1 test in 1.046s; OK |
| `test_observe.DisabledEvidenceTests.test_arbitrary_content_still_needs_the_evidence_arguments` | `cd patches/ghc/sentinel && python3 -m unittest test_observe.DisabledEvidenceTests.test_arbitrary_content_still_needs_the_evidence_arguments` | rc=0; Ran 1 test in 0.801s; OK |

---

## Related deliverable, not one of the ten ACs

**Cross-adapter fixtures:** UNRESOLVED. One GHC pin (`stable-ghc-9.14`),
one adapter tree. Goal 0019 remains blocked. No second producer exists
to fixture.

---

## Summary

| AC | Status |
|---|---|
| AC1 spec covers the corpus | SATISFIED (narrow / ADR 0009) |
| AC2 parse→write byte-stable | SATISFIED (R1.4 padding bound; R1.1 now enforced at the reader) |
| AC3 golden bundle validates, no GHC uniques | SATISFIED |
| AC4 negative fixture per rule | SATISFIED for checked rules; R5.1a is a scope limit; R4.4 now has a fixture |
| AC5 error classes before codegen | SATISFIED BY CHECKING (referential, record arity, R4.1, R5.1/R5.2); SATISFIED BY REFUSAL (RuntimeRep, case/tag beyond corpus, stacks, safe-points, traces, FFI) |
| AC6 CLI diagnostics, no abs paths | SATISFIED |
| AC7 fuzz bounded, no crash on corpus | SATISFIED BY BOUND (~3/N, never zero) |
| AC8 optional / required features | SATISFIED |
| AC9 no binary / no second model | SATISFIED |
| AC10 independent review, no HIGH | **UNRESOLVED** |
| Deliverable: cross-adapter fixtures | **UNRESOLVED** (only one adapter exists) |

103 unique cited test IDs, all resolved and passed at this HEAD.
v1 IDs that no longer resolve: 2
(`test_spec_coverage.SpecCoverageTests.test_no_rule_promises_a_path`).

`state/goal-state.json` was not edited. No completion record was written.
The goal file's Acceptance criteria checkboxes were not ticked.
