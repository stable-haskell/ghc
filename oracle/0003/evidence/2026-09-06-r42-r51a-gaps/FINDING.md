<!-- SPDX-License-Identifier: Apache-2.0 -->
# R4.2 and R5.1a — covered elsewhere, or real gaps?

HEAD `efb2cc8f`. Read-only. Spec not edited. Worktree
`agent/grok/0003-r42-r51a-gaps`, not the main checkout.

The mutation matrix left these two of 24 rules as NO-SITE-FOUND (no
fail-open kill in a reader). This file decides whether each is covered
by something else, or is a gap. UNRESOLVED is allowed; it is not needed.

Mirror: `git archive HEAD` → `/tmp/jvm-ghc-r42-r51a-mirror`, `git init &&
git add -A && git commit`, `git ls-files` = 7313.
`PYTHONDONTWRITEBYTECODE=1`. Sentinel `build/` via `cp -Rp`, not scored.
Every file touched had a comment-only no-op that **SURVIVED** adapter +
identity + jstg. Anchors unique (exactly once) before substitute.

## R4.2 — COVERED (spec-text pin only)

R4.2: the unboxed sum `(# Int# | Char# #)` and the unboxed 2-tuple are
the only unboxed shapes v1 defines. Cited to `C5Unar.hs` / `C5Unar-stg.txt`,
not to a reader function.

### 1. Can `test_R4_2_shapes_are_pinned` fail?

**Yes.** Isolated mirror, spec only (never the real spec):
`(# Int# | Char# #)` → `(# Word# | Char# #)` at `JSTG-V1.md:146`
(unique in that file).

- Targeted: `test_R4_2_shapes_are_pinned` **FAIL** (`assertIn` of the
  Int# sum in the R4.2 span).
- Four suites: jstg **KILLED**; adapter and identity green.

That is the edit the test's own docstring names as the round-7 M5
regression. The pin works.

### 2. Empty span — the "compared nothing" shape?

**No. Empty span does not pass.** `_rule_span` `return self.text[pos:end]`
→ `return ""` (unique, `test_spec_coverage.py:261`).

- Targeted `test_R4_2_shapes_are_pinned`: **FAIL** at the same `assertIn`
  (`"(# Int# | Char# #)"` is not in `""`).
- Four suites: jstg **KILLED** (`test_R4_2_shapes_are_pinned` and every
  other `_rule_span` consumer: R2.1, R3.5, `test_spec_constants_match_the_code`).

`assertIn(needle, span)` on a non-empty needle cannot succeed against an
empty span. This is not two empty sets comparing equal. The third assert
in that test reads `self.text` (the R4.1 table) and would still see
`` `(#,#)` `` even if the span were empty; the first two asserts already
fail first.

### 3. Any CODE that would notice a third unboxed shape in the corpus?

**No R4.2-specific code.** The rule is a spec-text pin. Say that plainly.

What exists nearby is **R4.1's allowlist**, a different claim (applied
*forms*, not defined *shapes*):

- `UNBOXED_CON` will *see* extra DataCon applications (`(#,,#)`,
  `(# _| #)`, …).
- `ALLOW_FORMS` contains `(#,#)` among unboxed constructors, not the
  extras. `if form not in ALLOW_FORMS` refuses them as
  `unclassified-stg-form` (operator-killed as R4.1).
- `test_allowlist_matches_R4_1_in_both_directions` pins that set to the
  R4.1 table.

A third *application* in a dump is therefore an R4.1 event, not an R4.2
event.

A third *type* in corpus Haskell — e.g. adding `(# Int# | Word# #)` to
`oracle/0002/corpus/C5Unar.hs` — is **not** read by
`test_R4_2_shapes_are_pinned` (that test never opens C5Unar.hs). No
`test_*.py` under `patches/ghc/` asserts the Int#/Char# sum except as
spec-span text. Sentinel `NEEDLES` watch pre-unarise STG constructors
`(# _| #)` / `(# |_ #)` / `(#,#) a`, which the same test's docstring
says are *not* R4.1 admitted forms and must not be required to appear in
R4.2.

**Bound:** COVERED as a pin of the spec wording. GAP if the question is
"would a new unboxed type in the corpus `.hs` fail a test?" — nothing
would. That is not UNRESOLVED; it was measured by search. No fail-open
of a *reader* exists, which is why the matrix said NO-SITE-FOUND. The
matrix row and this pin can both be true.

## R5.1a — COVERED (pin of a documented limit)

R5.1a is not a MUST-refuse. It is a CANNOT: a v1 reader cannot see that
a module ought to be refused when the document carries no applied-form
record. `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected`
(`test_validate.py:507`) requires `validate` of the stripped C7Reject
ACCEPT document to return **no errors**.

### 1. Can that test fail?

**Yes.** Isolated mirror, `validate.py` only: after the verdict check,
if `C7Reject` + `ACCEPT` then `r.fail("R5.1a", …)` (unique insert at
`allowed = STATUS_ARITY[f[1]]`, line 293).

- Targeted: `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected`
  **FAIL** — `Error(rule='R5.1a', …)` vs `[]`, message "the validator
  now detects a flipped verdict — R5.1a … is stale".
- Four suites: jstg **KILLED** (that test, and
  `test_R3_4_accept_carrying_the_refusal_fields`, which is ACCEPT with
  fields retained — the confirmation-round *different* case).

It is not a test that cannot fail.

### 2. Real limit, or would it pass no matter what?

**Real limit.** Evidence:

- The fixture is the field-stripped flip the spec names (`status
  C7Reject ACCEPT` only). It is not the retained-fields case (that is
  R3.4 and already refused).
- The test calls `validate.validate` and asserts `errors == []`. If
  validate raises, the test ERRORs. If validate reports any error, it
  FAILs. Hardcoded C7Reject detection (this probe), a future encoding
  that carries forms, or a broken validator all go red.
- It would **not** pass if the reader ignored the document and always
  returned errors. It passes today because that specific document is
  actually valid under v1.

What it does *not* do: it does not fail-open a missing refuse-check,
because the missing check **is** the rule. Closing it needs applied
forms in the document (spec: "a v1 encoding change and therefore a
governor decision"). That is out of scope here, not UNRESOLVED about
the pin.

**Bound:** COVERED as a pin that the limit still holds (verified it can
go red). Still NO-SITE-FOUND as a fail-open of a reader MUST. Both
labels stand. Not a silent tautology.

## Bound

Checked: the two tests named in the task; spec-text mutation of R4.2;
empty `_rule_span`; reader-side C7Reject ACCEPT detection; search of
`patches/ghc/**/test_*.py` for the Int#/Char# sum; ALLOW_FORMS /
UNBOXED_CON as R4.1, not R4.2; no-ops on the three files.

Not checked: adding a real extra unboxed type to `C5Unar.hs` and
rebuilding dumps (would need the overlay compiler); whether Goal 0004
should treat R4.2 as a freeze input beyond the spec pin.

Spec on disk: untouched. Main checkout: untouched.
