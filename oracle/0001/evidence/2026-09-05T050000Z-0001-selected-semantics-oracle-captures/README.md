<!-- SPDX-License-Identifier: Apache-2.0 -->
# Oracle captures backing `docs/architecture/SELECTED-SEMANTICS.md`

`ac6: false`. Measurements taken to select semantics profiles, rather than
asserting them.

## Why these captures exist

Nine matrix rows across four joints deferred to "the selected semantics" or to a
platform profile, and no document selected one. The frozen Goal 0001 oracle
corpus could NOT answer them: it uses `mkWeak k v Nothing` and exercises no
finalizer, no blocking, and no STM. So the profiles had to be either asserted
from recollection or measured.

`REACHABILITY-AND-GC.md` settles which: "The actual GHC weak-pointer algorithm
and public behavior are the oracle." They were measured.

Compiler: the Goal 0020 artifact, `bin/ghc` sha256
`4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`,
`ghc_rev 2c2ebfa8`. Flags `-O0` (matching the corpus contract), plus `-threaded`
for the concurrency probe.

These captures are ADDITIONAL to `oracle/expected/0001/programs.json` and do not
modify it. The frozen corpus is untouched, so no prior comparison is voided.

## FinalizerProfile.hs

```
("FINPROFILE", 1, Just True, Nothing, 555)
```

| field | meaning |
|---|---|
| `1` | the finalizer ran EXACTLY ONCE |
| `Just True` | the weak was ALREADY CLEARED when the finalizer ran |
| `Nothing` | the finalizer's resurrection attempt found nothing to resurrect |
| `555` | a finalizer closing over the value could still READ it |

**N = 20, 20/20 identical, bound ~3/20 ≈ 15%.**

The fourth field is the subtle one and is why the probe tests it separately: a
finalizer that closes over the value keeps that value alive by ORDINARY
reachability from the finalizer closure. That is not resurrection — the weak
record stays cleared — and conflating the two would have produced a wrong
profile.

Selects S-1. Resolves A-01, A-02, A-06, A-08. Unblocks HRP-006.

## BlockedProfile.hs

```
("BLOCKPROFILE",
 "A=TIMEOUT-no-classification,B=BlockedIndefinitelyOnMVar",
 "tidLive=True,blocked=TIMEOUT",
 "BlockedIndefinitelyOnSTM")
```

**N = 20, 20/20 identical, bound ~3/20 ≈ 15%.**

**The first result contradicts the intuitive answer.** In a closed mutual MVar
cycle GHC classifies and delivers to ONE participant, not both. "Both
participants in a deadlock cycle are told" is the natural assumption and it is
WRONG. A spike asserting it would have been graded against a false profile and
would have passed, with nobody the wiser. This single observation is the clearest
justification in Goal 0001 for measuring rather than asserting.

**The second is also counterintuitive.** Holding a live `ThreadId` PREVENTS
blocked-indefinitely classification: the handle acts as a semantic root. Compare
fiber B in the first result, which had no live handle and WAS classified. The
probe holds the handle demonstrably live across the observation (`show tid`
forced after the wait) so the result cannot be an artifact of the handle being
optimised away.

Selects S-2, S-3, S-4. Resolves DEAD-002, DEAD-004, DEAD-005.

## Method notes

- Each blocked case runs in its own fiber behind `System.Timeout.timeout`, so a
  fiber that is never classified reports `TIMEOUT-no-classification` rather than
  wedging the probe. An earlier version without that isolation deadlocked its own
  harness, which is recorded here because it is the obvious way to get this
  wrong.
- `TIMEOUT-no-classification` is reported as its own outcome, never folded into
  either "classified" or "completed". A null is a result.
- 20 runs BOUND a variation rate at roughly 15%; they establish nothing at zero.
  An intermittent classification rarer than that would not have been seen. The
  same caution that applies to the Goal 0020 determinism claims applies here.

## Not measured

The S-5 platform profile (safe / unsafe / interruptible) is not captured here.
Its first two clauses are selected to MATCH GHC's defined FFI behaviour, where
divergence would be a compatibility break rather than a platform choice. Its
third clause is selected from this project's own FFM spike evidence, which
established that an interruptible call into arbitrary native code is cancellable
only by deferral to call return, force-killing being FFI-007's own falsifier.
