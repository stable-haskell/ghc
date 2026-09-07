<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 6 — NOT COMPLETE, ROUND CLEAN

**Reviewer:** Fable 5.1. Pinned at `29fc60ee`, tested as a `git archive`
export. Suite in the clean export: **234 tests, OK, rc=0**. A second run
started in the main checkout was **cancelled** at 200 ok / 0 fail because the
governor was editing `Soak.java` and `test_sandbox.py` during it; not cited.

**This is the first round the §5 stopping rule binds.**

**Verdict: GOAL 0004 NOT COMPLETE. ROUND 6 CLEAN: YES — no HIGH in the code.**
**AC10: UNRESOLVED** — clause 1 half met, clause 2 unmet.

## Findings

**MEDIUM-X — the MEDIUM-S retraction re-encodes the premise it retracts.**
`test_a_trailing_users_allow_reopens_only_its_own_subtree` launched nothing;
since the only read allow after the deny is the work directory, its assertion
reduced to `not str(work).startswith("/Users")` — the deleted test in
different clothes. Its docstring said allow-after-deny is correct while its
body forbade it. The adjacent docstring still stated the retracted premise
verbatim.

**MEDIUM-Y — the LOW-T control does not exist in the suite.** The commit
claimed a control catching the `regex` form; no test injected any allow after
the deny. The guard works — verified by probe — but freeze §4 wants the
control in the suite.

**BOUND-Z** `(subpath "/users/angerman")` lists the home at `count=252`;
APFS is case-insensitive and the textual guard was case-sensitive.
**LOW-AA** the AC6 correction cited the wrong file again.

**Ledger not derivable, fifth time**: eight items, including a commit message
that misreports its own diff, and round 5 having no evidence directory.

## The §5 audit — six amendments required

1. **No failure-side bound.** Goal 0003's rule has an option B ("no round 22"
   either way); §5 stops only on success, so on persistent HIGHs it is the
   unbounded "one more round" it claims to refuse.
2. **Termination paradox.** "Any commit after the clearing round forces
   another" includes the commit recording the second clean round. Carve out
   record-only commits, hash-verified rather than reviewed.
3. **Clean-round paradox.** "A round reviewing only unchanged code does not
   count" means a clean round makes the next uncountable — rewarding churn.
4. **Clause 2 parks.** "Declared" has no expiry, no requirement the withheld
   fix exist in the tree, and no statement of whose severity grade binds.
5. **Scope floor**, and "in the code" must be defined as `backend/**`
   including tests and plants.
6. **Working-tree discipline.** A round names a commit; the checkout must stay
   at it. Rounds 4, 5 and 6 all suffered mid-review mutation.

## Governor note

Three of this round's findings are the governor's own repairs. Amendments 2
and 3 were independently raised by an external reviewer as R20 and are the
terminal case: after a clean round with nothing to change, the predicate
requires a gratuitous change to progress. That must be resolved through the
goal's revision process, not by manufacturing a change.
