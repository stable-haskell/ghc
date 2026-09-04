<!-- SPDX-License-Identifier: Apache-2.0 -->
# Regrade against SELECTED-SEMANTICS — and Goal 0001's first falsification

`ac6: false`. Regrades the rows that were UNRESOLVED only because no document
selected a profile.

## Verdict changes

| joint | was | now |
|---|---|---|
| reachability | UNRESOLVED | **PASS** |
| deadlock | UNRESOLVED | **FAIL-IMPLEMENTATION** |

`determined_fail=2, unresolved=0 of 8`. Every deadlock row is now graded; none
is unresolved.

## THE FALSIFICATION — measured semantics caught two real prototype defects

This is the result Goal 0001 exists to produce, and it exists ONLY because the
profiles were measured against the oracle GHC instead of asserted.

**DEAD-002 FAILS against S-2.**
```
classifiedCount=2  classified=[w1,w2]  S-2=one-participant  agree=false
why = DeadlockPass delivers to every unmarked-resource waiter; no one-participant rule
```
GHC classifies and delivers to ONE participant of a mutual blocked cycle
(measured 20/20). The prototype delivers to BOTH.

**Had S-2 been written from recollection, this would have shipped.** "Both
participants in a deadlock cycle are told" is the intuitive answer, it is what a
reasonable engineer would have declared, and under that declaration DEAD-002
would have PASSED. The divergence is invisible without the measurement.

**DEAD-004 FAILS against S-3.**
```
tidLive=true  fiberMarked=true  mvarMarked=false  blockedDelivered=true
S-3=ThreadId-prevents  agree=false
why = delivery keys off unmarked resource, not off a live ThreadId/fiber root
```
A live `ThreadId` prevents blocked-indefinitely classification in GHC (measured
20/20). The prototype delivers regardless, because its rule keys off the
resource being unmarked and never consults thread-handle roots.

Both failures name the DEFECT IN THE PROTOTYPE, not merely the symptom. That is
what makes them actionable.

**The classifier was left unfixed, deliberately.** The writer was instructed
that if a row disagrees with the selected semantics it must report and stop, and
never adjust the spike until it agrees. It did exactly that. A spike tuned until
it matches proves nothing.

## HRP-006 now PASSES, on an assertion it previously lacked

```
phase1Dead=true  ordinaryLive=true  stillCleared=true  retrievable=false
reactivateCleared=false  S-1=clearing-is-terminal
```

Before the regrade, HRP-006 asserted only that key/val/fin were MARKED after the
finalizer object became a root. Marking is not `deRefWeak` returning a value, so
the test never checked what S-1 actually constrains: that the record REMAINS
CLEARED. Filling in the silent document made this row HARDER to pass, not easier
— and it now passes on the stronger assertion, negative-controlled
(`reactivate-if-key-marked -> retrievable=true`, `r7_unseen=0`).

`ordinaryLive=true` with `retrievable=false` is S-1's subtle distinction holding
in the prototype: a finalizer closing over the value keeps it alive by ordinary
reachability while the weak record stays cleared.

## DEAD-005 passes; bounds attributed honestly

DEAD-005 agrees with S-4 (STM retry with no possible writer is classified), with
a negative control showing a live TVar root suppresses classification.

The spike records `N=20 bound~=0.15 (S-2 measurement, not this spike)` — it
attributes the bound to the ORACLE measurement rather than claiming it as its
own sample. That distinction is worth preserving: the 20 runs bound GHC's
behaviour, not the prototype's.

## What happens next

The contract defines `FAIL-IMPLEMENTATION` as "prototype defect; one justified
repeat". The deadlock joint is entitled to that repeat: the classifier needs a
one-participant rule and must consult thread-handle roots. Both defects are
named precisely enough to fix.

This is NOT `FAIL-ARCHITECTURE`. Nothing here shows the hybrid CANNOT represent
the selected semantics — only that this prototype's classifier does not yet.
