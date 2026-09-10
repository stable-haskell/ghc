<!-- SPDX-License-Identifier: Apache-2.0 -->
# R05 closed — a clear that ran before the caller had finished deciding

`SemanticPass.run` ends by clearing every ACTIVE weak whose key is unmarked.
`DeadlockPass` called it at `:84`, **then** ran its wait-resource fixed point at
`:104-108`, which discovers additional semantic roots. Clearing is irreversible
and waiter discovery never reactivates, so a weak whose key is reachable **only
through a live wait edge** was destroyed as though it were garbage.

## Executably reproduced — DEAD-009

`mvar` is a semantic root; `fiber` waits on it and is reachable only by the wait
edge; a weak record keys on `fiber`.

    before:  DEAD-009 FAIL  fiberMarkedViaWaitEdge=true weakStillActive=false
                            weakState=CLEARED clearCount=1
    after:   DEAD-009 PASS  fiberMarkedViaWaitEdge=true weakStillActive=true
                            weakState=ACTIVE   clearCount=0

The `fiber` was marked in **both** runs. The mark phase was never wrong — the
composition was. That is why no existing case caught it: every one of them
checks marking, and none checks a weak against the *final* answer.

## The repair

Split mark from clear.

* `SemanticPass.markOnly(heap)` — reachability with no clearing.
* `SemanticPass.clearInactiveAgainst(heap, marked)` — the deferred half, taking
  the caller's **final** answer.

`DeadlockPass` now marks, completes the wait-edge fixed point, then clears.

**This is not `Defect.NEVER_CLEAR`.** That flag exists to reintroduce a defect
for falsification and never clears at all. `markOnly` defers the clear to a
caller that is then obliged to perform it.

## Consequence for Goal 0001 — verdicts UNCHANGED

Goal 0021 requires this statement, and its stop condition distinguishes a
verdict shown *bounded* from one shown *wrong*. This is the first.

    deadlock:      DEAD-001..008 all PASS, determined_fail=0, joint=PASS, rc=0
                   r7_unseen=0  (every negative control still fires)
    reachability:  verify rc=0, joint=PASS-WITH-BOUND, oracle_disagree=0,
                   r7_unseen=0

**No pre-existing verdict moved in either spike.** `SemanticPass` is shared, so
the reachability gate is the load-bearing regression check here, and it was run
in full — `test negative crosscheck crosscheck-control mutants` — not just its
suite.

So Goal 0001's recorded verdicts stand. R05 closes a gap **none of them
observed**: the instrument was not measuring the property in a case no case
constructed. No operator regrade is required, and none is claimed to be
unnecessary for any *other* finding.

## Bound

DEAD-009 constructs one shape: a weak keyed on an object reachable solely
through a wait edge. **Not covered:** weaks keyed on objects reachable only
through other late-discovered root kinds — the native-registry roots at `:78-82`
are added *before* the mark phase and so are unaffected, but nothing here
establishes that every future root discovery will also precede the clear. The
obligation is now structural — a caller using `markOnly` must call
`clearInactiveAgainst` — but nothing enforces that it does.
