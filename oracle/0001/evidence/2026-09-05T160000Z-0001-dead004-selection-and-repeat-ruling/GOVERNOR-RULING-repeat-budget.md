# GOVERNOR RULING: the deadlock joint's justified repeat is UNSPENT

`GOAL-0001-EXPERIMENT-CONTRACT.md:58` grants a FAIL-IMPLEMENTATION joint ONE
justified repeat. For `deadlock` that repeat is recorded as spent
(`.../2026-09-05T100000Z-0001-errata-s2-false-verdicts-void/README.md:41-42`):

> The contract's ONE justified repeat was spent modifying a working classifier
> to match a false target.

DEAD-004 is now genuinely FAIL-IMPLEMENTATION (S-6), so the question is live.

RULING: that spend was VOID, and the budget is untouched. This is not the
restoration of a consumed resource; it is the correction of a mis-recorded one.

Reasons, in order of weight:

1. THE PREMISE WAS FALSE. The repeat was spent against S-2 as then stated, and
   S-2 was subsequently shown false -- its probe forked AND waited in the same
   function, so the cycle it claimed to observe never existed. A repeat spent
   against a target that was never real repairs nothing.

2. THE CHANGE WAS FULLY REVERTED. `DeadlockPass.java` and `DeadMain.java` were
   restored to their pre-repair state and DEAD-002's assertion was corrected
   back from `classified == 1` to `classified == 2`. The prototype today is
   byte-identical, in the relevant path, to the prototype before the spend. It
   has therefore never received its one repair.

3. THE ERROR WAS THE SUPERVISOR'S, NOT THE PROTOTYPE'S. The budget exists to
   stop the prototype being tuned repeatedly against real failures until it goes
   green. Nothing was tuned against a real failure here. Charging the prototype
   for a measurement error made above it inverts what the budget is for.

WHAT THIS RULING DOES NOT LICENSE. It restores exactly ONE repeat, for the
DEAD-004 defect identified in S-6. If the corrected predicate fails to make the
DEAD rows pass, that is the end of the budget: the next state is
FAIL-ARCHITECTURE or UNRESOLVED, not a second repair. It does not license
revisiting any other joint's budget, and it does not license re-opening S-2,
which stands as corrected.

AUDIT NOTE. This ruling is made by the same supervisor whose error caused the
void spend, which is a conflict worth naming. It is recorded here rather than
applied silently so the operator can reverse it. If reversed, `deadlock` takes
FAIL-IMPLEMENTATION as its final Goal 0001 verdict with the prototype unrepaired
-- which is a legitimate and honest outcome, merely a less useful one.
