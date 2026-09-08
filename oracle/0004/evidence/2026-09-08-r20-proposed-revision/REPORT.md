<!-- SPDX-License-Identifier: Apache-2.0 -->
# R20 — proposed §5 revision, NOT ACCEPTED

`r20-proposed.patch` in this directory: 26 added lines, **0 deletions**. It
is a draft for the operator, not applied to `GOAL-0004-FREEZE.md`. Nothing in
the tree behaves differently because this file exists.

## The terminal case

§5 clause 1 requires two consecutive rounds with no HIGH, each covering every
commit since the previous round, and says *"any commit landing after the
round that cleared it forces another round regardless"*. It also says *"a
round that reviews only unchanged code does not count"*.

Together these cannot terminate. The commit that **records** the second clean
round is itself a commit after that round, so it forces a further round;
that round's record forces another. And if no code changed, the round cannot
count at all.

This is not hypothetical. Round 6 cleared at `29fc60ee`; `f16c16b4` and
`4ec99006` then landed, both record-only, and round 7 stated plainly that
under §5 as written they force another round and that the carve-out "is not
adopted. That is for the operator."

An external reviewer raised the same case independently as R20, and added
the constraint that matters: **the predicate must not be satisfiable by
manufacturing a gratuitous change**, and independent review of unchanged code
can produce new evidence. Round 7 is the proof of that second point — it
reviewed code round 6 had already seen and found three record defects, a
provenance gap in the probe fixture, and the two stale citations my own
"re-derived by opening each file" commit had introduced.

## THE DRAFT'S CARVE-OUT IS UNSAFE — do not apply this version

An external review identified a real hole. Exempting `oracle/**` and
`docs/testing/**` by directory is wrong:

* `oracle/**` holds **protected sources and expected results**. A change
  there can invalidate evidence or alter an expectation without touching one
  line of implementation.
* `docs/testing/**` contains **the normative freeze itself** — including the
  acceptance criteria and §5. A directory carve-out would let the rule that
  judges the work be edited under the exemption it grants.

And "the next round verifies it by hash" is not review: a hash detects that
a file changed, not whether the change weakened an expectation. It also
re-creates the terminal obligation it was meant to remove, since the
verification is still owed to a later round.

Any narrowed exception must be limited to an **append-only review
attestation over an immutable reviewed tree**, must receive **semantic**
review of that attestation, and must **exclude** oracle inputs, expected
results, acceptance criteria, classifications and source pins.

The patch adds **35** lines, not the 26 I reported — I counted additions
with a filter that dropped the diff's own context markers.

## What the draft does (the unsafe version, for reference)

**Amendment 1, record-only commits.** A commit touching only `oracle/**`,
`docs/testing/**`, `MANIFEST.json` and `SHA256SUMS` does not force another
round; the next round verifies it by hash. If anything outside those four
paths changes, the carve-out does not apply.

**Amendment 2, unchanged code.** The second clean round counts even when the
range contains no code change, provided it re-runs the authoritative suite in
a clean export of the pinned commit and re-executes the controls behind any
instrument the first round's repairs touched.

## What it deliberately does not do

**The no-unresolved-HIGH bar is untouched.** Two consecutive rounds must
still return no HIGH in the code; clause 2 still requires every MEDIUM closed
or declared with its measurement; a round finding a HIGH still resets the
count. A record-only commit cannot introduce a HIGH in code it does not
contain — that is the whole basis for the carve-out, and it is why the
amendment is narrow rather than a general "small commits don't count".

It also does not adopt round 6's other four amendments — the failure-side
budget, the clause-2 anti-parking conditions, the scope floor, and
working-tree discipline. Those are real and remain open; this draft addresses
only the termination paradox, because that is the one currently blocking
AC10 from being decidable either way.

## Why it is not applied

`GOAL-0004-FREEZE.md` is a frozen normative document, now in the normative
set (`tests/foundation/test_normative_documents_frozen.py`) precisely so it
cannot be edited with the gate green. Changing a goal's criteria after
results are visible requires an **explicit invalidating revision**, which is
an operator act. Applying this myself would be the governor rewriting the
rule that judges the governor's work.

## Revision patch — mechanically applicable, still unaccepted

`r20-revision.patch` replaces the prose draft. `git apply --check` passes; 2
hunks, +34/-2, repository-relative. **Not applied**: `GOAL-0004-FREEZE.md` is
in the normative frozen set, and changing a goal's criteria after results are
visible requires an explicit invalidating revision, which is an operator act.

An independent read-only policy reviewer confirmed two termination traces the
prose draft did not close. Its report is retained at
`.agent-runs/codebase-review-2026-09-08/r20-policy-review-cb9883f3.md`.

**Trace 1 — clause 1 was never amended.** The narrowed prose added an
attestation clause but left lines 90-93 intact, including *"a round that
reviews only unchanged code does not count toward the two."* So a second
independent round over an unchanged tree remained uncountable and the
predicate still could not be satisfied without a code change. The patch now
edits that sentence directly: such a round **does** count, provided it
re-runs the authoritative suite in a clean export of the pinned commit and
re-executes the controls behind any instrument the previous round's repairs
touched.

**Trace 2 — "semantic review in the following round" does not terminate.**
After the second clean round R2, its attestation A2 was owed review by R3,
whose report A3 would be owed R4, and so on. Deferring the obligation is not
discharging it. The patch makes verification **structural**: an attestation
satisfying the four conditions is not owed a later review at all, because
those conditions are checkable by any later reader without a round.

**Manifest handling — a proposal gap, not a gate bypass.** The reviewer was
explicit and the distinction is preserved here: unconstrained
`MANIFEST.json` / `SHA256SUMS` edits were a weakness *in my proposal's
eligibility conditions*, **not** an established hole in the gate.
`scripts/validate_handoff.py:373-388` and `scripts/update_hashes.py:78-91`
already provide separate checks. The patch tightens eligibility only —
condition 2 now requires canonical additive regeneration with every
pre-existing entry byte-identical — so a commit that rewrites history in
those files is simply not an attestation and forces a round as normal.

## Delta review at `b1720137` — three defects resolved, five clarifications

Report: `.agent-runs/codebase-review-2026-09-08/r20-delta-review-b1720137.md`.
The reviewer confirmed the two termination traces and the manifest gap are
resolved, and was explicit that **it does not claim a completion bypass**.
Five clarifications are folded into `r20-revision.patch` (v2, 2 hunks, +53):

1. **The contradicting sentence is amended.** Line 112 still read *"any
   commit landing after the round that cleared it"* forces a round. Left
   alone, that contradicts the attestation clause outright. It now reads
   "any commit other than a qualifying attestation".
2. **Coordinator review is named for what it is.** An attestation is owed no
   further *adversarial round*, but still gets ordinary coordinator review
   before integration — the governor reads the report and satisfies itself
   the content is sound. That is not a round and does not count as one.
3. **What structure can and cannot do.** The four conditions preserve the
   reviewed tree and make a change mechanically checkable. They cannot
   establish that a report's counts or verdicts are accurate; only a reader
   can. The clause says so, and says it is not a completion bypass.
4. **The derived `file_count` increase is permitted**, since it is computed
   rather than authored, while every pre-existing entry stays byte-identical.
5. **The normative-pin procedure is included.** Both this revision and a
   budget amendment change files pinned by
   `test_normative_documents_frozen.py`. The procedure recomputes the digest
   *the way that test computes it* — `sha256` after `_normalise`, first 16
   hex — and updates `NORMATIVE_DOCS` in the same commit, naming which pin
   moved and why. **The guards are not disabled**; the pin moves visibly.

Point 5 matters beyond bookkeeping: I have mis-derived that digest once
already by hashing the raw file instead of the normalised text.
