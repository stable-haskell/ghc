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

## What the draft does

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
