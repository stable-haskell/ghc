<!-- SPDX-License-Identifier: Apache-2.0 -->
# The stopping rule for AC10, fixed BEFORE round 21 runs

The operator authorised **"A′, else B"**. A′ has now run three rounds:

```
round 18   5 HIGHs
round 19   2 HIGHs   (both against revision 1's coverage claims)
round 20   2 HIGHs   (both against amendment 1a's repairs, one layer in)
```

Every repair has held against its own attack, and every round has found the
edge of the previous repair. That is the pattern §11 predicted for the
syntactic era, and it is a fair question whether A′ has escaped it or merely
moved it.

**This file fixes the criterion before the evidence arrives**, because
`GOAL-0003-FREEZE.md` exists so *"a result cannot retroactively choose the bar
it is measured against"*, and I am as subject to that as any reviewer.

## The rule

Round 21 runs against the coverage as amended by 1a and 1b. Then:

* **If round 21 finds NO undeclared dimension** — that is, every finding either
  lands in a dimension already written down, or is not a second encoding at all
  — then AC10 is graded **SATISFIED-WITH-BOUNDS** and the bounds are the
  declared list. A round that finds only declared dimensions has found nothing,
  and the threat model says so.

* **If round 21 finds ANY undeclared dimension** — a gap the revision failed to
  declare, or a coverage claim the code does not deliver — then **A′ has not
  converged, and I invoke option B**: AC10 is recorded **PARTIAL on R1.6** with
  the full bound stated, Goal 0003's completion record says so plainly, and
  **no round 22 is run.** Three rounds finding undeclared gaps at successively
  finer scopes is enough evidence that the declaration cannot be completed by
  this method.

Option B is not a failure state. The operator authorised it as the fallback,
`AGENTS.md` requires a PARTIAL row to be honest rather than waived, and a
recorded PARTIAL with a complete bound is worth more than a SATISFIED that the
next round would overturn.

## What this rule refuses

It refuses "one more round". Each of rounds 19 and 20 produced a genuine repair,
so each felt like progress, and that feeling is exactly what would justify round
22, then 23. The project has already recorded what happens when an obvious
candidate is adopted untested; this is the same error in the time dimension.

Recorded before dispatching round 21.
