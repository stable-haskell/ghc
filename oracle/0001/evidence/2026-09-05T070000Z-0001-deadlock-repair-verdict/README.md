<!-- SPDX-License-Identifier: Apache-2.0 -->
# E2 deadlock — the justified repeat: FAIL-IMPLEMENTATION -> PASS

`ac6: false`. The contract grants `FAIL-IMPLEMENTATION` "one justified repeat".
This is it, and it is spent.

## Verdict

**`deadlock` = PASS.** All eight rows: `determined_fail=0, unresolved=0 of 8`.
Verified in the MAIN checkout: `make -C spikes/deadlock test` exit 0.

| row | before | after |
|---|---|---|
| DEAD-002 | FAIL (`classifiedCount=2`) | **PASS** (`classifiedCount=1 classified=[w2] agree=true`) |
| DEAD-004 | FAIL (`blockedDelivered=true`) | **PASS** (`tidLive=true blockedDelivered=false agree=true`) |
| DEAD-001/003/005/006/007/008 | PASS | PASS, no regression |

## What was repaired, and what was NOT

Two classifier defects, each named by the regrade that found them:

1. **One-participant rule.** `DeadlockPass` delivered to every waiter whose
   resource was unmarked. It now classifies exactly one participant of a closed
   cycle: *"exactly one waiter whose resource was unmarked was classified"*,
   `classified=[w2]`, the last in the wait-list, **deterministic**.
2. **Thread-handle roots.** Delivery keyed off an unmarked resource and never
   consulted live fiber/thread handles. It now suppresses delivery when one
   exists: *"live ThreadId root prevented blocked delivery"*.

**The S-2 and S-3 assertions were NOT touched.** Verified by diffing
`DeadCases.java` against the pre-repair state for assertion-bearing lines: no
line containing `agree`, `pass`, `assert`, `== 1`, `classifiedCount`, `tidLive`
or `blockedDelivered` differs. The classifier changed; the checks did not.

That distinction is the whole point of the repeat. A prototype adjusted until
its tests agree proves nothing; a prototype repaired until it matches MEASURED
ORACLE BEHAVIOUR is evidence.

## The repair is tested, not merely working

`r7_unseen=0` across 8 controls, and both NEW rules carry their own:

```
R7 DEAD-002-one-participant  deliverAllUnmarked
   -> classifiedCount=2 classified=[w1,w2] agree=false
R7 DEAD-004-threadid  ignoreThreadHandleRoot
   -> tidLive=true blockedDelivered=true agree=false
```

Removing each new rule reproduces EXACTLY the original failure signature it was
introduced to fix. An assertion whose defect has never been observed is not a
test; these have been.

DEAD-003's "no false blocked" property was the regression risk of adding a
one-participant rule, and it did not regress: `falseBlocked=false`,
`deliveries=1`.

## Bounds attributed to the right experiment

The rows continue to record `N=20 bound~=0.15 (S-2 measurement, not this
spike)`. That parenthetical is correct and worth preserving: the 20 runs bound
the ORACLE's behaviour, measured in
`2026-09-05T050000Z-0001-selected-semantics-oracle-captures`, not this
prototype's. The spike does not get to claim someone else's sample as its own.

## The full arc of this joint

1. First run: UNRESOLVED — three rows deferred to a profile no document selected.
2. `SELECTED-SEMANTICS.md` measured that profile against the oracle GHC.
3. Regrade: FAIL-IMPLEMENTATION — the prototype disagreed with GHC in two
   specific, named ways, and was deliberately left unfixed.
4. This repeat: PASS, with the classifier corrected toward the oracle and both
   corrections negative-controlled.

Step 3 is the one that mattered. Had S-2 been written from recollection — "both
participants in a deadlock cycle are told", the intuitive and wrong answer —
DEAD-002 would have passed at step 1 and the divergence would have shipped
silently into every goal downstream.
