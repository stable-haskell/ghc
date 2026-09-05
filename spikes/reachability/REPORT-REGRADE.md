> **SUPERSEDED — DO NOT CITE THIS DOCUMENT.**
>
> This report was written mid-Goal-0001 and asserts claims the tree has since
> RETRACTED. It is kept for provenance, not as a statement of fact. Several of
> its figures appear on the `not_citable` list in
> `oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/continuation-manifest.json`,
> which is the authority.
>
> For the joint's actual verdict and bounds, read that manifest and the
> completion record beside it. Where this document and a spike's own
> `results/` or `out/` artifact disagree, THE ARTIFACT IS CORRECT: the reports
> were not regenerated when the spikes were.
>
> Known contradictions in this file are listed under "Superseded claims" below.

<!-- SPDX-License-Identifier: Apache-2.0 -->
# Regrade against SELECTED-SEMANTICS S-1..S-4

**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-regrade-selected-semantics`
**Branch:** `agent/grok/0001-regrade-selected-semantics`
**HEAD (unchanged):** `ed54e41bc7875b705d7e75aee084516ec9a5c297`
**Commit:** none. Push: none.

| Joint | Verdict |
|---|---|
| `reachability` | `PASS` |
| `deadlock` | `FAIL-IMPLEMENTATION` |

S-2/S-3/S-4 measurements: N=20, bound ~3/20 ≈ 15%. Not a zero-rate claim.

The deadlock classifier was **not** edited after seeing S-2/S-3 disagreement.

---

## HRP-006 — S-1 clearing is terminal — **PASS** (agrees)

**Deciding assertion.** After phase 2 (finalizer is a semantic root):
`stillCleared` = `!semanticallyRetrievable()` and `state==CLEARED` and
`clearCount==1`. Key/value may be **marked** via ordinary STRONG edges
from the live finalizer; that is not resurrection / `deRefWeak`.

Observed (restored): `phase1Dead=true ordinaryLive=true stillCleared=true retrievable=false`.

**R7.** `SemanticPass.run(..., reactivateClearedIfKeyMarked=true)`:
`stillCleared=false retrievable=true` — FAIL of remaining-cleared.
`r7_unseen=0`.

---

## DEAD-002 — S-2 one participant — **FAIL** (disagrees)

**Deciding assertion.** `classifiedCount == 1`.

Observed: `classifiedCount=2 classified=[w1,w2]`. Both waiters whose
resources are unmarked receive `BLOCKED_INDEFINITELY`. Wait order `w1,w2`.
`DeadlockPass` has no one-participant rule.

S-2 measured `A=TIMEOUT-no-classification, B=BlockedIndefinitelyOnMVar`.
A hybrid that classifies both differs from the oracle.

**Not adjusted.** Prototype defect: `FAIL-IMPLEMENTATION`. Continuations
still survive.

---

## DEAD-004 — S-3 ThreadId prevents classification — **FAIL** (disagrees)

**Deciding assertion.** live ThreadId root ⇒ `blockedDelivered=false`.

Observed: `tidLive=true fiberMarked=true mvarMarked=false blockedDelivered=true`.
Delivery keys off an unmarked resource, not off a live ThreadId/fiber.

S-3 measured `tidLive=True, blocked=TIMEOUT`.

**Not adjusted.** Prototype defect: `FAIL-IMPLEMENTATION`.

---

## DEAD-005 — S-4 STM retry is classified — **PASS** (agrees)

**Deciding assertion.** One fiber retrying on a TVar with no writer
receives blocked-indefinitely.

Observed: `classified=true tvarMarked=false`.

**R7.** `keepTvarRoot=true` (writer exists): `classified=false`.
`r7_unseen=0`.

---

## Porcelain

`git status --porcelain=v1 -uno`:

```
 M spikes/deadlock/out/dead-outcomes.txt
 M spikes/deadlock/src/ghcjvm/deadlock/DeadCases.java
 M spikes/deadlock/src/ghcjvm/deadlock/DeadMain.java
 M spikes/reachability/out/hrp-outcomes.txt
 M spikes/reachability/src/ghcjvm/reachability/HrpCases.java
 M spikes/reachability/src/ghcjvm/reachability/HrpMain.java
 M spikes/reachability/src/ghcjvm/reachability/SemanticPass.java
 M spikes/reachability/src/ghcjvm/reachability/WeakRecord.java
```

No writes under `reference/`, `stack/`, `ffi/`, `classfile/`, `goals/`,
`docs/adr/`, `oracle/`, or `SELECTED-SEMANTICS.md`.


## Superseded claims in this file

This entire regrade is VOID. It recorded `reachability=PASS` and
`deadlock=FAIL-IMPLEMENTATION` on the basis of S-2 and S-3 as then stated. S-2
was false (its probe forked AND waited, so no cycle existed) and S-3 was
WITHDRAWN as unsupported by its own probe. Neither verdict here stands.
