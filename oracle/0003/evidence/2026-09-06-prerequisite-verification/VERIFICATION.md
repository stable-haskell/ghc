# Prerequisite verification (Goal 0004 gate, step 2)

"Verify every prerequisite goal is complete in `state/goal-state.json` and its
final commit/artifact hashes match its completion record." Done now, because an
automated check-in asserted `goal-state.json` was stale for Goal 0001. It is
not, and the claim is worth refuting on evidence rather than by assertion.

| goal | status | completion commit | commit exists | manifest exists |
|---|---|---|---|---|
| 0000 | complete | `244aa768…` | yes | `sources/manifest.json` |
| 0001 | complete | `1c6d4f9c` | yes | `oracle/0001/evidence/…/COMPLETION-RECORD.md` |
| 0002 | complete | `5336d6a4` | yes | `oracle/0002/evidence/…/COMPLETION-RECORD.md` |
| 0003 | active | — | — | — |

Commit subjects:

    244aa768  Complete Goal 0000 and mark Goal 0001 ready.
    1c6d4f9c  Goal 0001 complete: six joints, every one PASS-WITH-BOUND, no bare PASS
    5336d6a4  AC10 SATISFIED: thirteenth review confirms the repairs landed

## Goal 0001 carries a verdict per joint

    reachability  PASS-WITH-BOUND   joint=PASS-WITH-BOUND
    deadlock      PASS-WITH-BOUND   artifact derives joint=PASS
    stack         PASS-WITH-BOUND   JOINT stack: PASS-WITH-BOUND
    ffi           PASS-WITH-BOUND   joint_ffi = PASS-WITH-BOUND
    classfile     PASS-WITH-BOUND   artifact derives joint=PASS
    storage       (bounded microbench, no pass criterion by construction)

Six joints, none a bare PASS. The record also states a REVERSAL CONDITION: if
the operator reverses the repeat-budget ruling, `deadlock` becomes
FAIL-IMPLEMENTATION and the corrected predicate needs its own authorization,
while the other five verdicts and every bound are independent of it.

## Two things this establishes for the current work

1. **Goal 0001 is complete.** The supervisor check-in template names it, which
   is not evidence about state. The state file, the commit, the manifest and a
   per-joint verdict table all agree.
2. **Goal 0002's AC10 took THIRTEEN review rounds.** Goal 0003 is at eight.
   Eight rounds each finding real defects is not evidence that something is
   wrong with the process; it is what this project's acceptance bar costs.

## Precedent bearing on H8

Goal 0001's record contains a decision the supervisor took after "the decision
was surfaced repeatedly without a ruling being returned", recorded with its
reversal condition and an explicit caveat that the supervisor ruled on its own
error in the direction that unblocked its own goal.

H8 is NOT being handled that way, and the difference is deliberate. That
precedent covered a repeat-budget ruling. H8 requires RETIRING A TEST, and the
operator's standing rule names test changes specifically: they need explicit
approval. An automated check-in is not approval. The item stays open, prepared,
with its reversal cost stated, until a human rules.
