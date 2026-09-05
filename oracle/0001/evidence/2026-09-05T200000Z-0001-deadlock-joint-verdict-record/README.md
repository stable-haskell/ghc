# deadlock joint verdict: PASS-WITH-BOUND.
# This record exists because a commit message claimed it and nothing else did.

## The gap this closes

Commit `705d7a04` stated "the joint is recorded PASS-WITH-BOUND". IT WAS NOT.
The supervisor asserted it in prose and created no record. As of the final
review, every artifact in the tree still said otherwise:

    spikes/deadlock/out/dead-outcomes.txt   joint=PASS
    spikes/deadlock/REPORT.md               PASS
    continuation-manifest.draft.json        FAIL-IMPLEMENTATION

The supervisor then listed this among five false claims, wrote an erratum about
it, and STILL did not create the record. Describing an error is not repairing
one. This file is the repair.

## Verdict

**PASS-WITH-BOUND**, recorded BELOW the `joint=PASS` the artifact derives.

The artifact is right on its own terms: with the corrected predicate every DEAD
row passes and no R7 control is unseen. The joint is recorded lower because it
carries a bound the artifact cannot see -- the SEMANTICS it now conforms to is
itself measured, not given.

## What it rests on

The predicate at `spikes/deadlock/src/ghcjvm/deadlock/DeadlockPass.java`:

    deliver = !marked(resource) && !marked(fiber)

replacing `!marked(resource)` alone. This follows S-6
(`docs/architecture/SELECTED-SEMANTICS.md`): a blocked fiber is classified only
when the fiber itself is unreachable; the resource being unreachable is
NECESSARY BUT NOT SUFFICIENT.

All eight DEAD rows were re-audited, not just DEAD-004. Seven are unchanged and
ONE moved. The reason seven are unchanged is measured rather than argued, and
the FIRST stated reason was WRONG:

  * REJECTED: "they have no ThreadId root". Over 140 traced wait evaluations,
    FOUR mark the fiber with no ThreadId anywhere in the heap -- DEAD-003 among
    them, via the wait-edge fixpoint from a semantically-rooted MVar.
  * CORRECT: their RESOURCE. 133 evaluations have resource and fiber both
    unmarked; 5 have the resource marked. Exactly 2 of 140 differ between the
    old and new predicates, both DEAD-004.

Honest consequence, stated rather than implied: on all 138 paths reaching the
shipped predicate, `marked(resource)` implies `marked(fiber)`, so the resource
conjunct is DEAD CODE in this corpus. It is kept because it is the correct S-6
rule, not because this corpus exercises it.

## The bound

S-6 rests on 20/20 per arm, which bounds each arm at ~15% and DOES NOT establish
zero. It is scoped to the pinned 9.14 oracle, `-threaded`, `-N1`, the MIO
manager, default `-I`, the copying GC and `-O0`, with the handle reachable from
a bound thread's stack. Of those, only `-threaded` was RECORDED; `-N1`, MIO and
the copying GC are ASSERTED -- no `+RTS --info` output exists in the evidence.

It says nothing about `-N>1`, the nonmoving GC, the non-threaded RTS,
`mkWeakThreadId`, `StablePtr`, `threadStatus`, or handles held only by other
unreachable fibers.

Goals 0002/0003/0004 INHERIT this bound. A downstream goal relying on
classification behaviour outside that configuration has no evidence here.

## Controls

`make -C spikes/deadlock check` (`test` + `negative`) exits 0, `r7_unseen=0`.
The R7 control for this row reintroduces the old predicate as data
(`resourceOnlyDeadlock`) and is observed producing `blockedDelivered=true` with
`why=resource-only delivery ignored a live ThreadId/TSO root`.

That control was itself defective until `614181b5`: `pass` included
`&& !resourceOnly`, making the status a function of the injected flag rather
than of the measurement, so neutralising the defect while leaving the flag set
still printed a FAIL over a run that observed the opposite. The conjunct is
gone, and the same shape was found and removed in DEAD-005 through DEAD-008.

## Repeat budget

This joint spent its ONE justified repeat here. The prior spend was ruled VOID
rather than restored (`2026-09-05T160000Z-...`): it was made against S-2 as then
stated, S-2 was false, and the change was fully reverted, so the prototype had
never received its one repair. That ruling was made by the supervisor about the
supervisor's own error and is recorded for operator reversal. NO COUNTERSIGN
EXISTS. The final review requires one before Goal 0001 completes.
