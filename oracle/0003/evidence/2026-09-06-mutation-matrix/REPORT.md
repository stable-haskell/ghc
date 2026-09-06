<!-- SPDX-License-Identifier: Apache-2.0 -->
# JSTG v1 rule mutation matrix

Goal 0003: each normative rule's test can fail when its rule is broken.
Fail-open mutations. Four suites every scored row: adapter, identity,
sentinel, jstg. Sentinel is recorded, never a kill (H8).

## Verdicts

| value | means |
|---|---|
| **KILLED** | a fail-open mutation was applied; a scored suite went red |
| **SURVIVED** | a fail-open mutation was applied; adapter+identity+jstg stayed green |
| **NO-SITE-FOUND** | no mutation was applied. An unrun row. **Not a hole, not a survivor.** |

A row with `mutation=none` is **NO-SITE-FOUND**. Labelling it SURVIVED
overstates a hole. The five rows that previously read SURVIVED with
`mutation=none` (R4.1, R4.2, R4.4, R4.3, R5.1a) are relabelled.

## Harness

- Mirror: `git archive HEAD` of `004ee3d583504d140d14f1b97bc8785f0fc2b86e`
  into `/tmp/jvm-ghc-jstg-mutation-matrix`, then `git init && git add -A
  && git commit`. `git ls-files` = 7302.
- `PYTHONDONTWRITEBYTECODE=1`.
- Anchors unique (exactly once) **before** substitute; a non-unique
  anchor refuses the row (`ANCHOR-NOT-UNIQUE`) and does not call
  `replace`. Storing only the first line of a multi-line old-string is
  how R2.4's recorded anchor became `'        return Verdict('`, which
  occurs three times in `features.py` (L57 magic/R1.2, L66 requires,
  L77 unknown-header). `replace(..., 1)` would take the first. The
  truncated prefix is now refused (count=3). Restore after each row.
- Kill scoring: adapter, identity, jstg. Sentinel is H8
  (`test_real_evidence_passes` needs gitignored
  `patches/ghc/sentinel/build/`). Seed with `cp -Rp` so mtimes stay
  behind the recorded exit.
- R4 family lives in `patches/ghc/adapter/refuse.py`, not in the four
  jstg modules. Adapter-site kills below are **operator-measured**, taken
  as given, with a surviving refuse.py comment-only control.

## No-op controls (must SURVIVE)

| file | anchor | mutation | verdict |
|---|---|---|---|
| `patches/ghc/jstg/validate.py:2` | `# SPDX-License-Identifier: Apache-2.0` | comment only | **SURVIVED** (this harness; sentinel rc=0 after `cp -Rp`) |
| `patches/ghc/adapter/refuse.py:2` | `# SPDX-License-Identifier: Apache-2.0` | comment only | **SURVIVED** (operator; refuse.py control) |

If a control is killed, the harness is broken. Both survived.

## Per-rule table

Spec order. 24 rules (`test_spec_coverage.RULE_IDS`). Where a rule has
both a jstg-module row and an adapter-site row, the **rule verdict** is
KILLED if any real-site mutation killed.

| rule | site | file:line | anchor | mutation | verdict |
|---|---|---|---|---|---|
| R1.1 | jstg | cli.py:78 | `if b"\r" in raw:` | skip CR check | **KILLED** `test_R1_1_a_CRLF_document_is_refused` |
| R1.2 | jstg | features.py:56 | `if b.magic != MAGIC:` | skip magic check | **KILLED** `test_every_interpreting_command_refuses_a_non_v1_magic` |
| R1.3 | jstg | canonical.py:69 | `if "\t" in ln:` | stop treating tabs as records | **KILLED** (jstg; 82 fail / 6 error) |
| R1.4 | jstg | canonical.py:90 | `return "\\n".join(out) + "\\n"` | drop trailing newline | **KILLED** `test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not` |
| R1.5 | jstg | canonical.py:80 | `records.append((ln, ()))` | drop unrecognised lines | **KILLED** `test_unrecognised_line_is_preserved_not_dropped` |
| R1.6 | jstg | canonical.py:47 | `class Refusal(ValueError):` | add `@dataclass ShadowModel` | **KILLED** `test_exactly_one_dataclass_carries_document_meaning` |
| R2.1 | jstg | validate.py:168 | `r.fail("R2.1", "document declares no modules…` | skip empty-modules fail | **KILLED** `test_R2_1_a_document_with_no_modules_header_is_refused` |
| R2.2 | jstg | validate.py:343 | `r.fail("R2.2", f"{kind} record names module…` | skip stg/status membership | **KILLED** `test_R2_2_stg_record_names_undeclared_module` |
| R2.3 | jstg | validate.py:183 | `r.fail("R2.3", f"scheme {val!r} is not {SCHEME!r}…` | skip scheme-value check | **KILLED** `test_R2_3_scheme_value_is_checked_not_just_present` |
| R2.4 | jstg | features.py:72 | `if key in KNOWN_HEADERS:` | `if True:` (unknown headers treated as known) | **KILLED** `test_unknown_NON_prefixed_header_is_rejected` (redone; unique anchor). Previous recorded prefix `'        return Verdict('` was not unique. |
| R2.5 | jstg | features.py:75 | `unknown_optional.append(key)` | accept x- but do not name | **KILLED** `test_unknown_OPTIONAL_field_is_accepted_and_named` |
| R2.6 | jstg | features.py:65 | `if feat not in SUPPORTED_FEATURES:` | skip requires refusal | **KILLED** `test_every_interpreting_command_refuses_a_reserved_feature` |
| R3.1 | jstg | validate.py:190 | `r.fail("R3.1", … no stg digest)` | skip missing digest | **KILLED** `test_R3_1_stg_digest_missing_for_a_module` |
| R3.2 | jstg | validate.py:301 | `r.fail("R3.2", "export records are not sorted")` | skip sort | **KILLED** `test_R3_2_exports_out_of_sorted_order` |
| R3.3 | jstg | validate.py:304 | `r.fail("R3.3", "ref records are not sorted")` | skip sort | **KILLED** `test_R3_3_refs_out_of_sorted_order` |
| R3.4 | jstg | validate.py:196 | `r.fail("R3.4", … no status)` | skip missing status | **KILLED** `test_R3_4_status_missing_for_a_module` |
| R3.5 | jstg | validate.py:28 | `LEAKY = re.compile(r"/|\\|\bpid[=:]…` | never-match regex | **KILLED** `test_leak_and_leaky_are_the_same_pattern` |
| R4.1 | jstg four files | — | — | none (unrun) | **NO-SITE-FOUND** |
| R4.1 | adapter | refuse.py:477 | `if form not in ALLOW_FORMS:` | `if False` | **KILLED** (operator) |
| R4.1 | adapter | refuse.py:154 | `ALLOW_FORMS` | add an unlisted form | **KILLED** (operator; both directions) |
| R4.1 | adapter | refuse.py:154 | `ALLOW_FORMS` | drop a listed form | **KILLED** (operator; both directions) |
| R4.2 | jstg four files | — | — | none (unrun) | **NO-SITE-FOUND** |
| R4.4 | jstg four files | — | — | none (unrun) | **NO-SITE-FOUND** |
| R4.4 | adapter | refuse.py classify_text | join-binder admission (`\j` / JoinId / let-no-escape) | deny a join binder | **KILLED** (operator) `test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` |
| R4.3 | jstg four files | — | — | none (unrun) | **NO-SITE-FOUND** |
| R4.3 | adapter | refuse.py:285 | `mention[0] if mention else 0` | `else 1` | **KILLED** (operator) `test_R4_3_introduced_form_reports_line_zero` |
| R4.3 | adapter | refuse.py:276 | `return f"{shown}:missing"` | `:missing` → `:0` | **KILLED** (operator) `test_a_missing_source_file_is_not_reported_as_line_zero` |
| R5.1 | jstg | validate.py:311 | `if len(f) > 1 and f[1] == "REFUSE":` | skip REFUSE form/reason/source | **KILLED** `test_R5_1_refusal_without_form_reason_source` |
| R5.1 | adapter | refuse.py:469 | `if form in DENY_FORMS:` | `if False` | **KILLED** (operator) |
| R5.1 | adapter | refuse.py:149 | `DENY_FORMS["unpackClosure#"]` | move unpackClosure# into ALLOW_FORMS | **KILLED** (operator) |
| R5.1a | — | — | — | none: the rule is the absence of a check | **NO-SITE-FOUND** |
| R5.2 | jstg | validate.py:355 | `if src in accepted and tmod in refused:` | skip document-level propagate | **KILLED** `test_R5_2_accepted_module_reaches_a_refused_one` |
| R5.2 | adapter | refuse.py:591 | `bad = sorted(d for d in dests if status.get(d) == "REFUSE")` | `bad = []` | **KILLED** (operator) |
| R5.2 | adapter | refuse.py:585 | `changed = True` (fixpoint) | `changed = False` | **KILLED** (operator) |

R4.2 is pinned in the spec by `test_R4_2_shapes_are_pinned` (span must
contain `(# Int# | Char# #)` and `2-tuple`). That test kills a spec-text
edit. It is not a fail-open of a reader check, so it does not convert
the R4.2 row from NO-SITE-FOUND to KILLED.

## Genuine survivors

**None.** No fail-open mutation of a rule stayed green on the scored
suites.

The only SURVIVED rows are the two comment-only controls
(`validate.py`, `refuse.py`). Those are harness checks, not spec holes.

## NO-SITE-FOUND (unrun, not holes)

| rule | why the row was not mutated |
|---|---|
| R4.1–R4.4, looking only at `validate.py` / `features.py` / `canonical.py` / `cli.py` | no fail-open site in those four files. Relabelled so they cannot read as SURVIVED. R4.1, R4.3, R4.4 were then killed at `refuse.py` (operator). |
| **R4.2** | still NO-SITE-FOUND as a reader fail-open. Spec pin `test_R4_2_shapes_are_pinned` exists; operator did not record an adapter fail-open kill for this rule. |
| **R5.1a** | the rule *is* the absence of a check (`test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` requires the reader to stay green). Nothing to fail-open. |

## Bound

- Spec total: **24** rules (`R1.1`–`R1.6`, `R2.1`–`R2.6`, `R3.1`–`R3.5`,
  `R4.1`, `R4.2`, `R4.4`, `R4.3`, `R5.1`, `R5.1a`, `R5.2`).
- Covered (at least one KILLED fail-open at a real site): **22 / 24**.
- Not covered: **R4.2**, **R5.1a**.

Raw logs: `/tmp/jvm-ghc-jstg-mutation-matrix/MATRIX.json` (25 harness
rows with the five unrun relabelled NO-SITE-FOUND, plus operator adapter
kills).
