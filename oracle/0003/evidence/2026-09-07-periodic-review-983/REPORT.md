<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic in-depth review — review-928..HEAD (review-983)

Three reviewers ran in cleared context with no prior contact with the tree —
validator semantics, the R1.6 single-model guards, gate wiring — alongside an
audit by the governor of commit authorship and of the acceptance-criteria
documents. Read-only for the delegates; every fix below was made and verified
by the governor in the main checkout.

Range: `review-928`..`fea50c46`, 51 commits at dispatch, 20 non-evidence files.

**Method note.** An agent report is not evidence. Every item graded below was
reproduced against source by the governor before being recorded; everything
else is listed as a candidate and explicitly marked unverified. This is not
ceremony — three of the governor's own conclusions this week were wrong in the
flattering direction, so a delegate's report is weaker evidence than that.

**Verdict: 7 HIGH, 2 fixed in-review, 1 correcting an operator-facing claim,
1 correcting a finding of this review's own.**

**Green baseline, established after every fix:** `make check-report` **17/17,
rc=0**, at `fbff29cb`. The earlier run in this review was 16/17 — reddened by
this review's own H1 commit message, see the H1 correction.

## Findings

| # | sev | file | one line | state |
|---|---|---|---|---|
| H1 | HIGH | `tests/foundation/test_manifest.py` | The attribution guard checks one vendor's one trailer; rule 12 forbids the class | filed §17 |
| H2 | HIGH | `oracle/0003/AC-STATUS.md:30` | AC9 reads DEMONSTRATED against the one property AC10 cannot close; §11 may move both rows | documented |
| H3 | HIGH | `patches/ghc/jstg/validate.py:404` | A refusal citing an **admitted** form as `unclassified-stg-form` validated clean — all 7 | **fixed** |
| H4 | HIGH | `scripts/supervise_nix_realization.py:71` | `ROOT` pointed outside the repository; nix built with `cwd` outside the tree | **fixed** |
| H5 | HIGH | `patches/ghc/jstg/test_cli_surface.py` | The runtime guard's premise is false for ASCII armour; §11 cited it as broader than it is | §11 corrected |
| H6 | HIGH | `tests/foundation/test_normative_documents_frozen.py:71` | The freeze derivation's four directory prefixes are unbound; a live freeze document is outside them | filed §18 |
| H7 | HIGH | `tests/foundation/test_gate_covers_all_suites.py:132` | `check-report`'s recipe is bound to `CHECKS` by name, not behaviour; the loop can narrow unseen | filed §19 |

### H1 — the attribution guard checks one vendor's one trailer

Project rule 12 forbids LLM/tool attribution. The test named for it checks the
literal `Co-authored-by: Cursor <cursoragent@cursor.com>`. Four other
attributions pass; the positive control fires. **The class repaired at one
instance, in the test policing the rule.** Live: this session's tooling
instructed a `Claude-Session:` trailer on every commit, and only the operator's
standing rule stopped it. Filed as decision 17 — widening is a test change.
See `H1-attribution-test-checks-one-vendor.md`.

### H2 — AC9 and R1.6

The spec binds them (`R1.6 … (AC9; test_single_model.py.)`), so they are one
chain, and the split is between two questions about it: whether the rule
**holds** (it does) and whether review can **certify** it (it cannot). Recorded
because a reader takes one row or the other at face value and prices §11
wrongly either way — and because if the operator's reading of AC9 is the
enforcement one, AC9 moves to PARTIAL too.
See `H2-ac9-and-r16-read-as-contradictory.md`.

### H3 — the R4.1 reason-widening dropped the admitted half

A regression introduced in this range. Reproduced through the suite's own
fixture builder before any change; red-green 7 failures / 91 OK. Fixed with a
fourth arm and a cross-pinned `ADMITTED_FORMS`.
See `H3-r41-reason-widening-dropped-the-admitted-half.md`.

### H4 — the supervisor's ROOT left the repository

A comment that outlived a file move. `parents[1]` overshot after the move from
`agent-scratch/<dir>/` to `scripts/`; `SCRIPTS` named a nonexistent path, so
the `sys.path` insert was inert and the import it enabled survived only because
a script's own directory is on `sys.path` anyway. Fixed, with anchor tests.
See `H4-supervisor-ROOT-pointed-outside-the-repo.md`.

### H5 — the runtime guard is narrower than it was described

Confirmed by construction from the guard's own `ALLOWED_CONTROL = {0x09, 0x0A}`
and UTF-8 decode: a base64-armoured encoding is ASCII and passes. It still
kills round 18's control-byte codec. §11 cited it as covering "a second
encoding leaving the process" — corrected there, recommendation unchanged.

## Candidates, reported but NOT verified here

Recorded in `REVIEW-TRIAGE.md` so nothing is lost: the freeze derivation's
unbound root list, `SUITES` mirroring a directory listing unbound,
`validate_handoff`'s heading list against `goals/TEMPLATE.md`, `check-report`'s
recipe bound to `CHECKS` by name only, `test_no_test_hides_after_main` taking
the last `__main__` block, the supervisor's unbounded `--evidence-dir` against a
walk scoped to `oracle/0001/evidence/`, three further single-model evasions
(flag-reached codec, stderr payload, `metavar=` hiding), guard false positives
on `dataclasses.replace` and `from json import dumps`, and `SCAN_FLOOR` as a
magnitude rather than coverage check.

Each is plausible and none is established. They are the next review's inbox,
not this one's findings.

## Note for the next review

The pattern across H1, H3 and several candidates is one thing: **an enumerated
set standing in for a property**. One trailer for a class of attribution, one
reason-check without its form half, four directory prefixes for "normative
document", four suite names for a directory listing. Round 17 named this and it
is still the tree's most productive defect class. A guard that hardcodes a list
should be assumed wrong until a test binds the list to the thing it mirrors,
in both directions.
