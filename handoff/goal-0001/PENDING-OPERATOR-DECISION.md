# Goal 0001 — finished except for ONE decision, and it is yours

Read time: about two minutes. Nothing else is outstanding.

## State

Six joints, every one PASS-WITH-BOUND, every instrument demonstrably able to
fail, all gates green in the main checkout, tree clean at `f7e862e1`.

`state/goal-state.json` is UNTOUCHED. Goal 0001 is still `active` and Goals
0002-0004 are still `blocked`. That is deliberate, not an oversight.
**STALE AS OF 2026-09-06.**

> **STALE AS OF 2026-09-06** (periodic whole-tree review). The paragraph above
> was true when written and is not true now. `state/goal-state.json` records
> goal 0001 as `complete` with `active_goal: 0002`, and Goal 0002 work has been
> proceeding all day.
>
> So state advanced while this decision was outstanding. The decision below was
> NOT countersigned; it was overtaken. That is recorded here rather than
> resolved, because countersigning or reversing it is the operator's call and
> not the supervisor's to make retroactively.
>
> Nothing in `handoff/` is read by `test_goal_status_consistency.py`, which is
> why a document asserting the opposite of `goal-state.json` survived. A
> consistency check that spans `handoff/` would have caught it.

## The decision

The frozen contract grants a FAIL-IMPLEMENTATION joint ONE JUSTIFIED REPEAT
(`docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md:58`).

The `deadlock` joint's repeat was recorded as ALREADY SPENT -- on the
supervisor's false S-2, "modifying a working classifier to match a false
target". Then DEAD-004 turned out to be a genuine FAIL-IMPLEMENTATION and needed
the budget.

The supervisor ruled that spend VOID rather than restored -- an accounting
correction, not the return of a consumed resource -- on three grounds:

  1. the target was never real (S-2 was false);
  2. the change was FULLY REVERTED, so the prototype had never actually received
     its one repair;
  3. the error was the supervisor's, not the prototype's, and the budget exists
     to stop the PROTOTYPE being tuned against real failures until it goes green.

An independent reviewer verified the factual basis -- `git diff 4d6ca7fd
dff91a96 -- spikes/deadlock/src` touches only the `classified == 1 -> 2`
assertion, and `DeadlockPass.java` / `DeadMain.java` returned byte-identical --
and called the reasoning sound. It nevertheless required a countersign before
completion, because THE SUPERVISOR MADE THIS RULING ABOUT THE SUPERVISOR'S OWN
ERROR, IN THE DIRECTION THAT UNBLOCKED THE SUPERVISOR'S OWN GOAL.

That is why it is not self-countersignable, and why the supervisor stopped here
rather than proceeding.

## Your two options

COUNTERSIGN -> Goal 0001 completes with six PASS-WITH-BOUND verdicts. Every
bound is INHERITED, not discharged, by Goals 0002/0003/0004; they are listed in
`oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/continuation-manifest.json`.

REVERSE -> the repeat stays spent, `deadlock` takes FAIL-IMPLEMENTATION as its
final Goal 0001 verdict with the prototype UNREPAIRED, and the manifest records
that instead. This is an honest outcome, merely a less useful one. The corrected
predicate would then need a separate authorization to land.

## Read these three, in order

  1. `oracle/0001/evidence/2026-09-05T160000Z-0001-dead004-selection-and-repeat-ruling/GOVERNOR-RULING-repeat-budget.md`
     -- the ruling, including its own conflict-of-interest note.
  2. `oracle/0001/evidence/2026-09-05T200000Z-0001-deadlock-joint-verdict-record/README.md`
     -- what the repeat actually bought, and what it did not.
  3. `oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/COMPLETION-RECORD.md`
     -- the four blockers the final review raised; three closed, this one open.

## Also awaiting you, but NOT blocking completion

  * The d9c subprocess suite is load-sensitive: three red `make ready` runs, each
    a DIFFERENT test, each green 5/5 in isolation. Harden them, mark them as
    requiring a quiet machine, or leave them? They test real timing properties of
    process-group reaping, and a test that passes only on an idle machine may be
    reporting something true. Evidence:
    `oracle/0001/evidence/2026-09-05T190000Z-0001-d9c-gate-noise-and-process-failure/`.
  * ~~`spikes-build-check` is not a prerequisite of root `check`~~ -- CLOSED
    2026-09-05 in `5bcadfb0`. `make ready` now runs the six spike gates and
    compares their artifacts, so a green gate DOES cover them. The spikes run
    into a gitignored `.gate-run/` and the tracked artifacts are compared
    rather than overwritten.

## One thing to know before you trust any of this

The supervisor made EIGHT false claims during this goal, every one caught by
review rather than by the supervisor, and every one retracted in-tree. The
mechanism was identical each time: observing that something FIRED, or that a
number was PRODUCED, and inferring that it had MEASURED THE RIGHT THING. Two
were in normative documents. One was a verdict asserted in a commit message,
listed as false, written up in an erratum, and STILL not recorded until a third
review caught it.

The `not_citable` list in the continuation manifest exists because of that
pattern. Four of its nine entries are retractions of the supervisor's own
claims. Read it before quoting any Goal 0001 result downstream.
