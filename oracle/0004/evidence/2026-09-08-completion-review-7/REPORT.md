<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 7 — NOT COMPLETE, ROUND CLEAN

**Reviewer:** Fable 5.1. **Pinned at `fc6fa428`.** Read-only on the main
checkout; mutations only in `git archive` copies; main checkout verified
byte-identical at the end (`git diff HEAD --quiet`, tracked-dirty 0).

Retained because it was missing from `evidence/` while completion-review-1
through -6 and tree-wide-review-49 were present — the same prose-only gap
this goal has already had to fix twice.

**Verdict: GOAL 0004: NOT COMPLETE. ROUND 7 CLEAN: YES — no HIGH in the code.**
**AC10: UNRESOLVED.**

## Mid-review tree change, fourth round running

`f16c16b4` landed at 08:41:51 during the review. It touches only
`MANIFEST.json`, `SHA256SUMS` and a new evidence REPORT;
`git diff --quiet fc6fa428 f16c16b4 -- backend tests docs goals patches` is
empty, so the code and tests reviewed are identical at both commits. The new
REPORT is excluded and unreviewed. The reviewer noted that under §5 as
written a commit after the pin forces another round, that amendment 2 is not
adopted, and that this is the operator's call.

## Executed outcomes

* Suite in the clean export: `python3 -m unittest discover -s backend/tests
  -t . -p "test_*.py"` — **248 tests, OK, rc=0** (round 6: 234; +14 matches
  this commit's additions).
* Mutation: deleting the `_check_case_tag(tag)` call turns **7 tests / 9
  subtests** in `test_lower.AlphabetTests` red; restored -> 45 OK.
* Mutation: reverting the order guard to case-sensitive reddens
  `test_the_order_guard_flags_every_allow_form`, naming
  `(subpath "/users/angerman")`; restored -> OK.
* Java probe: `Long.parseLong` accepts Unicode digits `٣`/`７` (3, 7).
* Budget: one suite run, two targeted mutation probes, one Java probe, no
  gate attempt.

## Findings

**No HIGH.** Predicate reach confirmed: `_lower_case`'s only fast path,
`_is_strict_seq`, fires solely for a single `__DEFAULT` alt, so every
non-default tag reaches `_check_case_tag`. `Emit.emitCase` is a linear
`lcmp`/`ifeq` chain, not a `lookupswitch`, so duplicate-by-value tags
(`7#`/`07#`) cannot become a verifier error. `_LIT_INT` excludes `+5#`,
`1_000#`, ` 5#`, `5#\n`, `0x10#`, `-#`, `#`.

**MEDIUM-X, MEDIUM-Y, BOUND-Z: CLOSED**, each observed failing under
mutation. The order guard is one shared function used by both the production
assertion and its control, so round 5's duplicated-comprehension failure mode
is gone.

**LOW-AA: HALF CLOSED.** AC6 now cites `test_loader_door.py:51`, correct. But
the same row cited `test_lower.py:293` and AC7 cited `:179`; at HEAD those
are 530 and 416, because the commit claiming to re-derive every citation
inserted 195 lines above them. Third wrong AC6 citation.

**Clause 2: NOT MET.** MEDIUM-R declared in three places but no patch existed
under `evidence/`, and the ask named "three assertions" without naming them.
**R06 confirmed** — `test_corpus_lower.py:84-90` builds identity where
`Sentinel.hs:22-25` swaps; `test_execute.py:149-152` builds the swap, so the
suite carries two contradictory transcriptions. Graded MEDIUM: the only test
asserting component order end to end uses the correct swap, so a real
ordering bug would be caught, but `MUST_LOWER` validates that an identity
function lowers, which says nothing about `swapTup`. Not covered by
`admit.py:28-30`, which bounds bodies the tree cannot check.

**Unicode over-refusal, LOW, undeclared**: twenty Arabic-Indic zeros refuse
on length where Java parses 0 — safe direction.

**Ledger**: six items not derivable, including a header citing "uncommitted
changes staged alongside this file", a set no later reader can reconstruct.

## Per-AC

AC1 PASS-WITH-BOUND (R06 outside the declared bound) · AC2 PASS-WITH-BOUND ·
AC3 PASS · AC4 PASS-WITH-BOUND · AC5 PASS-WITH-BOUND · AC6 PASS (citation
half-wrong) · AC7 PASS (citation wrong) · AC8 PASS-WITH-BOUND · AC9
PASS-WITH-BOUND · **AC10 UNRESOLVED**.

## Not covered

`make ready` / full gate (barred by the retry budget); the `tests/provenance`
failures; the seven repository-wide HIGHs; `.agent-runs/`; the
`tree-wide-review-49` REPORT; the withheld MEDIUM-R patch (not in the tree at
the time); Linux; JIT.
