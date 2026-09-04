<!-- SPDX-License-Identifier: Apache-2.0 -->
# Writer A — blocked-indefinitely spike report (Goal 0001 / E2)

**Joint:** `deadlock`
**Verdict:** `UNRESOLVED`
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-spike-deadlock`
**Branch:** `agent/grok/0001-spike-deadlock`
**HEAD (unchanged):** `2c90c77050fde0174d5da0d274bee2acc300cfe9`
**Commit:** none. Push: none.

Labels follow INV-TEST-002.

---

## Why the joint is UNRESOLVED

**Fact.** E2 PASS needs both halves: classification **and** a continuation
that still exists and can receive its exception. E2’s two-resource cycle
row is DEAD-002, whose required observation is “selected GHC behavior”.

**Fact.** No frozen document pins a GHC blocked-indefinitely / ThreadId /
STM profile. That is the same class of gap that left E1 UNRESOLVED on
HRP-006 (tracer PASSed a resurrection profile it chose; the independent
model refused to grade).

**Decision.** DEAD-002, DEAD-004, and DEAD-005 are **UNRESOLVED** with the
silent document named. They are not PASSed against an author-chosen
profile. The joint is therefore `UNRESOLVED`. Dependents stay blocked.

This is not `FAIL-ARCHITECTURE`: DEAD-001’s falsifier (continuation Java
reference prevents detection) was **not** observed in the correct
configuration, and DEAD-008’s native-frame table **is** enumerable
without JNI/Unsafe/stack inspection.

There is no independent DEAD reference model (the E1 model declined the
wait-resource half). This slice cannot discharge an E1-style comparison
PASS.

---

## Paths created (lease: `spikes/deadlock/` only)

| Path | Role |
|---|---|
| `spikes/deadlock/src/ghcjvm/deadlock/World.java` | Heap + wait/native tables |
| `spikes/deadlock/src/ghcjvm/deadlock/WaitRecord.java` | resource→waiter (not a STRONG edge) |
| `spikes/deadlock/src/ghcjvm/deadlock/NativeFrame.java` | enumerable registered foreign root |
| `spikes/deadlock/src/ghcjvm/deadlock/Delivery.java` | single-slot continuation delivery |
| `spikes/deadlock/src/ghcjvm/deadlock/WaitState.java` | CAS wait-queue protocol |
| `spikes/deadlock/src/ghcjvm/deadlock/DeadlockPass.java` | §5 wait-resource half on `SemanticPass` |
| `spikes/deadlock/src/ghcjvm/deadlock/DeadCases.java` | DEAD-001..008 |
| `spikes/deadlock/src/ghcjvm/deadlock/DeadMain.java` | suite + `--negative` |
| `spikes/deadlock/Makefile` | compile / test / negative |
| `spikes/deadlock/README.md` | how to run |
| `spikes/deadlock/out/` | generated classes + `dead-outcomes.txt` |

Reachability types are **read-only** (`../reachability/src/...` compiled
onto this spike’s classpath). `spikes/reachability/` including
`reference/` was not modified.

---

## Commands and exits

JDK: Temurin 25, `java -Xverify:all`.

```
make -C spikes/deadlock negative    # NEG_EXIT=0
make -C spikes/deadlock test        # TEST1_EXIT=0
make -C spikes/deadlock test        # TEST2_EXIT=0 (same outcomes)
```

Artifact `spikes/deadlock/out/dead-outcomes.txt`
sha256 `bfc400f74105cdfacb009745486722eda9cf54183b6ae62ec46592b5db3ef1b7`
(identical on both test runs).

---

## Per-case outcomes

| ID | spec | status | observation (short) | silent document |
|---|---|---|---|---|
| DEAD-001 | determined | PASS | `mvarIndependent=false blockedDelivered=true continuationSurvived=true` | — |
| DEAD-002 | silent | UNRESOLVED | §5 hypothesis `bothBlocked=true` **NOT_GRADED** | `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` (no blocked-indefinitely profile); matrix DEAD-002 “selected GHC behavior” |
| DEAD-003 | determined | PASS | `falseBlocked=false waiterLive=true continuationReceivedAsync=true` | — |
| DEAD-004 | silent | UNRESOLVED | ThreadId-as-root probe **NOT_GRADED** | `docs/architecture/REACHABILITY-AND-GC.md` §3 “according to the selected semantics”; contract pins no ThreadId-root profile |
| DEAD-005 | silent | UNRESOLVED | STM watch cycle probe **NOT_GRADED** | matrix DEAD-005 “selected blocked behavior”; contract pins no STM profile |
| DEAD-006 | determined | PASS | N=32 bad=0 lost=0 notReceived=0; `DeadlockPass.takeDeadlock` vs `WaitRecord.tryWake` on the same wait-record | — |
| DEAD-007 | determined | PASS | N=32 notOne=0 fiberLost=false; mechanism=single-slot `Delivery.offer`; winner identity **NOT_GRADED** | — |
| DEAD-008 | determined | PASS | `enumerable=true resourceLive=true prematureDead=false` | — |

`determined_fail=0` `unresolved=3 of 8`.

---

## Continuation survival (E2 second half)

**DEAD-001 (determined).** After classification the continuation is still
in the heap registry and receives `BLOCKED_INDEFINITELY` (`deliveries=1`).
Classification was not obtained by destroying it.

**DEAD-002 (ungradeable classification, survival still recorded).** Both
continuations remain in the registry and both receive a blocked
exception under the §5 *hypothesis*. That is evidence for the second
half, not a PASS of “selected GHC behavior”.

**DEAD-003.** Continuation stays live via wait-edge and then receives
`ASYNC` (positive “can still receive its exception”).

---

## R7 — fail, then restore

`make -C spikes/deadlock negative` (`--negative`):

| assertion | defect | observed |
|---|---|---|
| DEAD-001 MVar not independently live | `continuationJavaRoot` (follow ADMIN_ONLY as STRONG) | `status=FAIL mvarIndependent=true blockedDelivered=false` |
| DEAD-003 no false blocked | `ignoreWaitEdge` | `status=FAIL falseBlocked=true` |
| DEAD-006 one valid transition | naive `WaitState` on the wait-record | `status=FAIL bad=32` (`takeDeadlock` and `tryWake` both report success) |
| DEAD-007 exactly one path | unbounded delivery list | `status=FAIL notOne=32` |
| DEAD-008 registered root live | `skipNativeRegistry` | `status=FAIL prematureDead=true resourceLive=false` |

`r7_unseen=0`. Restored `make test`: DEAD-001/003/006/007/008 `status=PASS`.

---

## R2 — DEAD-006 / DEAD-007

N = 32, seed `20260820` (the only frozen contract seed: reachability
random graphs; **no deadlock-specific seed exists**). Rule-of-three bound
on a disagreement rate: **~3/32 ≈ 0.09375 (95%)**. That bound is weak.

**Mechanisms (named, structural):**

- DEAD-006: each wait-record holds a `WaitState`. `DeadlockPass` claims
  it with `takeDeadlock()` before offering `BLOCKED_INDEFINITELY`;
  `WaitRecord.tryWake()` claims it with `wake()` before offering `WAKE`.
  `compareAndSet(BLOCKED, *)` — both cannot succeed. The suite builds a
  real blocked-fiber graph and interleaves pass vs wake; it does not
  call `WaitState` as a standalone gadget.
- DEAD-007: single-slot `Delivery.offer` — a second offer returns false.

Matching runs are not a zero-rate claim. Async-vs-blocked *winner* is
not graded (no frozen document selects the order).

---

## Architecture falsifiers (not observed in the correct configuration)

- **DEAD-001** “continuation’s Java reference prevents detection”:
  observed **only** under R7 defect. Correct pass: MVar unmarked,
  blocked delivered, continuation retained.
- **DEAD-008** “native roots are not enumerable”: the native-frame
  **table** is enumerable (`natives=1`). No JNI, Unsafe, or Java-stack
  walk. Skipping the table (R7) causes premature death.

---

## Porcelain

`git status --porcelain=v1 -uno` (tracked changes):

```
(empty)
```

`git status --porcelain=v1`:

```
?? spikes/deadlock/
```

HEAD was not advanced. No writes under `spikes/reachability/`,
`spikes/stack/`, `goals/`, `docs/adr/`, `oracle/expected/`, or
`oracle/0001/`.
