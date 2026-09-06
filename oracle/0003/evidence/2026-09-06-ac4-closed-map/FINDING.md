<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC4 closed map: 24 rules → negative fixtures

Read-only. Worktree `.worktrees/0003-ac4-closed-map` at
`c6c5302ea9708ac461baaced6b1702d2a4b11bbc`. No test was edited. No commit.

AC4 as written: *"At least one minimal negative fixture exists for every
semantic validation rule and unknown required feature."*

The freeze (`docs/testing/GOAL-0003-FREEZE.md` item 2): each fixture is
OBSERVED FAILING for its own rule and for that rule alone, **with the
diagnostic naming the rule**. An exit code is not evidence.

A **qualifying** fixture here is: a constructed violating input, refused,
diagnostic contains the rule id `Rn.n`, and (where `_assert_only` applies)
the error set is exactly that rule. That is what the freeze asks for.

## Count

| bucket | n | rules |
|---|---:|---|
| Qualifying negative fixture (refused **naming** `Rn.n`, minimal) | **11** | R1.1, R2.1, R2.2, R2.3, R3.1, R3.2, R3.3, R3.4, R3.5, R5.1, R5.2 |
| Refusal fixture exists; diagnostic does **not** contain `Rn.n` | **4** | R1.2, R2.4, R2.6, R4.1 |
| Cannot have a refusal fixture (reason in the row) | **9** | R1.3, R1.4, R1.5, R1.6, R2.5, R4.2, R4.3, R4.4, R5.1a |
| **Simply missing** — could have one, has none | **0** | — |

**The last number is zero.** Every rule that *can* be failed by a document
has some refusing test. Three of those tests (R1.2, R2.4, R2.6) plus R4.1
do not name the rule id, which is a freeze-item-2 gap, not an empty row.

11 + 4 + 9 + 0 = 24.

## 24-row table

Rule order is document order (`test_spec_coverage.RULE_IDS`).

`_assert_only` means: `validate.validate` error set is exactly `{rule}` and
`rule` occurs in `errors[0].message`. Verified by wrapping
`ValidateTests._assert_only` and re-running the class: 51 captures, 54 tests,
0 failures. Every capture for the named rule was unique and named the rule.

Individual tests below were also run as
`cd patches/ghc/{jstg,adapter} && python3 -m unittest <id>` with `rc` read on
the next line. All listed ids: `rc=0`.

| rule | fixture test id | minimal? | verified how |
|---|---|---|---|
| **R1.1** | `test_cli.CliDiagnosticTests.test_R1_1_a_CRLF_document_is_refused` (also `…_without_a_trailing_newline_is_refused`) | **yes** — refused in `_read_document` before parse/validate, so no neighbour can fire | Constructed CRLF rewrite of `bundle.txt`; `jstg validate` rc=2, stderr=`crlf.txt: R1.1: document is not LF-terminated (carries CR)`. No-trail sibling names R1.1 the same way. `rc=0` on the tests |
| **R1.2** | `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_non_v1_magic`; `test_features.FeaturePolicyTests.test_missing_magic_is_rejected` | refusal is sole outcome at the magic check; **diagnostic does not contain `R1.2`** | Constructed `NOT-A-JSTG-DOCUMENT` first line. `features.check` → REJECT, reason=`magic is 'NOT-A-BUNDLE', expected 'GHC-JVM-ADAPTER-BUNDLE-v0'; …`. CLI validate stderr is that reason. `R1.2` not in the string. Tests assert rc=2, not the rule id. `rc=0` |
| **R1.3** | **none — cannot** | — | A line that is neither HEADER nor RECORD is **preserved** (R1.5), not refused. A fixture that refused it would violate R1.5. `test_parse_is_lossless_for_every_line` is a positive on the golden bundle |
| **R1.4** | **none — cannot** | — | Idempotence / byte-stability of parse→write. The subject is the writer, not a document to refuse. `test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` pins both the bounded claim and that padding does *not* round-trip. `rc=0` |
| **R1.5** | **none — cannot** | — | Reader MUST preserve unrecognised lines. `test_unrecognised_line_is_preserved_not_dropped` asserts `write(parse(bundle+bare-line))` equals the probe. Refusing the line would be the defect. `rc=0` |
| **R1.6** | **none — cannot** | — | “Exactly one semantic model / no binary encoding” is a property of the implementation (`test_single_model.py`), not of a JSTG document |
| **R2.1** | `test_validate.ValidateTests.test_R2_1_an_EMPTY_modules_list_is_refused` (5 `_assert_only` captures: empty list, empty element, missing header, duplicate key) | **yes, by `_assert_only`** | Wrapped captures: error set `{R2.1}` and message contains `R2.1`. `rc=0` |
| **R2.2** | `test_validate.ValidateTests.test_R2_2_module_not_declared` (also `test_R2_2_stg_record_names_undeclared_module`) | **yes, by `_assert_only`** | Document = golden + `export ZZZGhost.f`. Error set `{R2.2}`. `rc=0` |
| **R2.3** | `test_validate.ValidateTests.test_R2_3_identity_not_module_dot_occ` (also dotted module, scheme value) | **yes, by `_assert_only`** | Document = golden + `export no-dot-here`. Error set `{R2.3}`. `rc=0` |
| **R2.4** | `test_features.FeaturePolicyTests.test_unknown_NON_prefixed_header_is_rejected` | refusal is sole `features.check` outcome; **diagnostic does not contain `R2.4`** | `features.with_header(golden, "mystery", "value")` → REJECT, reason=`header 'mystery' is not a known key and is not marked optional with the 'x-' prefix; …`. No `R2.4`. Test asserts `status==REJECT` only. `rc=0` |
| **R2.5** | **none — cannot** (positive/non-interpretation test exists) | — | MUST accept `x-`, MUST NOT interpret, MUST name. A violating *reader* is the subject. `test_R2_5_an_optional_header_VALUE_is_never_interpreted`: tempting values (`REFUSE`, `C1Prim`, …) produce `validate` error set `[]`. Constructed `x-probe=REFUSE` on the golden bundle: errors=`[]`. Naming is `test_unknown_OPTIONAL_field_is_accepted_and_named`. `rc=0` |
| **R2.6** | `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` (also empty `requires`, reserved `safepoints`) | refusal is sole `features.check` outcome; **diagnostic does not contain `R2.6`** | See “unknown required feature” below. `rc=0` |
| **R3.1** | `test_validate.ValidateTests.test_R3_1_stg_digest_missing_for_a_module` (8 `_assert_only` captures) | **yes, by `_assert_only`** | Drop C4Rec stg record. Error set `{R3.1}`. `rc=0` |
| **R3.2** | `test_validate.ValidateTests.test_R3_2_exports_out_of_sorted_order` (3 captures) | **yes, by `_assert_only`** | Swapped first/last export. Error set `{R3.2}`. `rc=0` |
| **R3.3** | `test_validate.ValidateTests.test_R3_3_ref_target_module_undeclared` (8 captures) | **yes, by `_assert_only`** | Added `ref C6Xmod ZZZGhost.x`. Error set `{R3.3}`. `rc=0` |
| **R3.4** | `test_validate.ValidateTests.test_R3_4_status_missing_for_a_module` (8 captures) | **yes, by `_assert_only`** | Drop C3Clos status. Error set `{R3.4}`. `rc=0` |
| **R3.5** | `test_validate.ValidateTests.test_R3_5_path_in_a_record` (8 captures, two from the windows/timestamp loop) | **yes, by `_assert_only`** | Added `x-note` field `see oracle/0002/corpus/X.hs`. Error set `{R3.5}`. `rc=0` |
| **R4.1** | `test_refuse.RefuseTests.test_unknown_form_refused` | adapter REFUSE of a dump, not a JSTG document; **names the reason token `unclassified-stg-form`, not `R4.1`** | Constructed STG text with `mysteryPrim#`. `refuse.classify_text` → `REFUSE module=UnknownForm source=unknown-stg.txt:missing form=mysteryPrim# reason=unclassified-stg-form`. A JSTG document cannot carry the form (digest). `rc=0` |
| **R4.2** | **none — cannot** | — | Defines the only unboxed shapes. A v1 document cannot carry a shape. A third shape in a dump would be `unclassified-stg-form` under R4.1, not R4.2. `test_R4_2_shapes_are_pinned` is a spec-text pin. `rc=0` |
| **R4.4** | **none — cannot** | — | MUST NOT treat `\j` as unknown. Refusing a join binder would *violate* the rule. `test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` ACCEPTs a join body and REFUSEs the same body with `quux#` (that control is R4.1). `rc=0` |
| **R4.3** | **none — cannot** | — | Diagnostic obligation: unarise-introduced `word2Int#` MUST report line 0. Not a document-refusal rule. `test_R4_3_introduced_form_reports_line_zero`: `source_location(C5Unar.hs, "word2Int#") == "C5Unar.hs:0"` and `pickSum` is not `:0`. Constructed: same two values. `rc=0` |
| **R5.1** | `test_validate.ValidateTests.test_R5_1_refusal_without_form_reason_source` (5 captures) | **yes, by `_assert_only`** | C7Reject status stripped to `REFUSE` with no fields. Error set `{R5.1}`. `rc=0` |
| **R5.1a** | **none — cannot** | — | Stated limit: a flipped `ACCEPT` with no form fields is **not** detected. `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` asserts error set `[]`. Constructed the same document: errors=`[]`. A negative fixture that *refused* it would falsify the rule. `rc=0` |
| **R5.2** | `test_validate.ValidateTests.test_R5_2_accepted_module_reaches_a_refused_one` | **yes, by `_assert_only`** | Inserted sorted `ref C1Prim C7Reject.inspect`. Error set `{R5.2}`. `rc=0` |

## Unknown required feature (the other half of AC4)

Three shapes, all through `features.check` / CLI, **none naming `R2.6`**:

| shape | test | constructed diagnostic |
|---|---|---|
| Unknown feature **name** | `test_features.FeaturePolicyTests.test_unknown_REQUIRED_feature_is_rejected` | `requires=teleportation` → REJECT `header 'requires' names required feature 'teleportation', which this reader does not implement; an unknown required feature is refused rather than ignored` |
| **Reserved** but unimplemented | `test_cli.CanonicalizeHashInventoryTests.test_every_interpreting_command_refuses_a_reserved_feature` | `requires=safepoints` → same template with `'safepoints'`; pretty/canonicalize/hash/validate all rc=2 and contain `safepoints` |
| **Empty** value | `test_features.FeaturePolicyTests.test_a_requires_header_naming_NO_feature_is_refused` | `requires=` / `,` / `,,,` / ` ` / ` , ` → REJECT `header 'requires' names no feature; …` |

All three tests `rc=0`. The “unknown required feature” conjunct of AC4 **has
fixtures**. They do not satisfy freeze item 2’s “diagnostic naming the rule”.

## What this does to the earlier AC4 remark

The AC1–AC9 review said there was no closed map, and that name-matching
missed `test_R2_4` / `test_R2_6`. Both true as far as they went. The map is
now closed:

- **0 rules simply have no refusing test** among those that can have one.
- **11/24** meet the freeze (named rule, minimal).
- **4/24** refuse a violating input without saying `Rn.n` (R1.2, R2.4, R2.6,
  R4.1). That is the residual, if AC4 is read with freeze item 2.
- **9/24** cannot have a refusal fixture, with a reason each.

If “every semantic validation rule” is read as only the rules
`validate.py` implements, the set is R2.1–R2.3, R3.1–R3.5, R5.1, R5.2 —
**10/10 qualifying**, plus R2.4/R2.6 which live in `features.check` and do
not name themselves.

## Bound

- `_assert_only` wrap: 51 captures / 54 `ValidateTests`, 0 failures.
- Direct construction: features.check (7 probes), CLI validate (CRLF,
  no-trail, bad magic), `refuse.classify_text` (mysteryPrim#),
  `refuse.source_location`, R2.5 `x-probe=REFUSE`, R5.1a flip.
- 27 named unittest ids, each `rc=0`, `PYTHONDONTWRITEBYTECODE=1`.
- Did not run `make check`. Did not mutate.
