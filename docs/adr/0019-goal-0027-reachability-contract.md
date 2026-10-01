<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0019: Goal 0027 reachability-pull-ahead contract

- **Status:** Draft (for operator/governor acceptance)
- **Date:** 2026-10-01
- **Goal:** Goal 0027 (draft `e1011a3e`, operator verdict
  ACCEPT-WITH-REVISIONS)
- **Refines:** ADR 0003 (HRP over host objects);
  `docs/architecture/REACHABILITY-AND-GC.md` §§4–5/7 (closed edge
  classification, key-conditioned A-09 fixed point, safepoint gate);
  ADR 0013 §3 (memory-order rows — one new row, §5);
  ADR 0004 (scheduler-owned deadlock path)
- **Does not amend in place:** accepted ADRs stay byte-identical
- **Scope record (verdict):** 0027 owns the MVar
  `BlockedIndefinitely` check; STM stays Goal 0012; D2 splits into
  D2a (0027) / D2b (I/O goal)

## Context

Goal 0012 is blocked behind Goal 0011, but `mkWeak#` must link and
run now while key death, finalizer firing, and `deRefWeak#` need the
Haskell reachability pass (HRP). The verdict pulls the HRP core plus
weak firing ahead as Goal 0027 with pre-result acceptance criteria.
This ADR is the small frozen contract 0027 implements from: the root
baseline enumerated from code, the pass inputs, the triggers and
bounds, the pass locations, and the memory-order rows. Authority
order: the verdict scope record above, the goal draft `e1011a3e`,
then code facts at `693ab7fb`.

## Decision

### 1. Frozen root baseline (enumerated from code at `693ab7fb`)

| Class | Path:line | HRP role |
|---|---|---|
| `StableTable` | `jvm/rts/src/ghcjvm/rts/StableTable.java:12` | owns the `ptrs`/`names` maps; `RUNTIME` is the program table |
| `StableTable.StablePtr` (nested; no standalone file) | `jvm/rts/src/ghcjvm/rts/StableTable.java:20` | strong registered root until `free` |
| `MutVar` | `jvm/rts/src/ghcjvm/rts/MutVar.java:8` | mutable cell; payload is a strong edge from a marked holder |
| `HsArray` | `jvm/rts/src/ghcjvm/rts/HsArray.java:25` | array payload; element slots are strong edges from a marked holder |
| `TVar` | `jvm/rts/src/ghcjvm/rts/TVar.java:16` | versioned cell; value is a strong edge; `waitEdges` feeds §2 |
| `MVar` | `jvm/rts/src/ghcjvm/rts/MVar.java:25` | content + take/put/read queues; the 0027 deadlock probe site |
| `Thunk` | `jvm/rts/src/ghcjvm/rts/Thunk.java:42` | state/payload; INDIRECTION settles key liveness (draft F-8) |
| `Fiber` | `jvm/rts/src/ghcjvm/rts/Fiber.java:29` | TSO analogue; explicit stack frames are strong roots |
| `Capability` | `jvm/rts/src/ghcjvm/rts/Capability.java:16` | runqueues published at the safepoint |
| `Scheduler` | `jvm/rts/src/ghcjvm/rts/Scheduler.java:31` | registry, safepoint handshake, deadlock path |
| `Pap` | `jvm/rts/src/ghcjvm/rts/Pap.java:30` | payload words/refs are strong edges |
| `CafRegistry` | `jvm/rts/src/ghcjvm/rts/CafRegistry.java:16` | strong map while 0012 keeps CAF liveness non-SRT (target-defined) |
| `WaitEdge` | `jvm/rts/src/ghcjvm/rts/WaitEdge.java:8` | classified wait relations consumed by the fixed point |

Fact: no `Weak#` record class exists at the base commit (only
`Thunk.touch` javadoc and pin predicates mention weakness). Hello
weak slice 1 lands the self-contained record; 0027 depends on that
slice and adds the RTS-owned registry. 0027's freeze step classifies
every reference field of the table above; unclassified fields fail
the build (REACHABILITY-AND-GC §4).

### 2. Liveness inputs

- **Strong roots:** capability/fiber/explicit-stack state published
  at a completed safepoint handshake; the scheduler registry;
  `StablePtr` referents until freed; `CafRegistry` entries;
  payloads of marked holders (`MutVar`/`HsArray`/`TVar`/`MVar`/
  `Thunk`/`Pap`/closures).
- **Conditional inputs:** weak-registry records under the
  key-conditioned ephemeron fixed point (A-09; value and finalizer
  take one activation condition); `WaitEdge.RESOURCE_TO_WAITER`
  relations, traced only when the resource is independently marked.
- **`ADMIN_ONLY` edges never justify liveness alone**
  (`WaitEdge.java:23-28`); `StablePtr.edge` is already so
  classified (`StableTable.java:83-90`).
- **Non-inputs:** host-GC timing or hints (HRP-only decider,
  INV-HEAP-003 — no `java.lang.ref` in the decider path); Java
  stack or locals (INV-STACK-003).
- `deRefWeak#` reads the last-pass bit (draft FORK-7).

### 3. Triggers and bounds

- **`performGC` routes to the HRP.** The routing is owned by 0027
  across the Goal 0024 primop-ABI interface.
- **The MVar deadlock path forces a pass** and runs resulting
  finalizer fibers before declaring `BlockedIndefinitelyOnMVar`
  (staged FORK-8, §4). STM classification stays Goal 0012.
- **Every pass is gated by a completed global safepoint.**
  Timeout/abort yields zero semantic transitions and a recorded
  incident (REACHABILITY-AND-GC §7).
- **The weak registry carries a size bound.** 0027 owns the bound:
  the registry enforces bounded growth and unbounded growth is
  refused loudly. The numeric value and enforcement mechanism are
  frozen by 0027's pre-execution freeze (governor-owned), not here.
- Every bounded retry loop carries a wall-clock cap; 0027 freezes
  and measures the trigger policy (pause, edge count, fixed-point
  rounds, retention).

### 4. Pass locations

- Gate: `Scheduler.handshake` (`Scheduler.java:894`) — succeeds
  only with no fiber in the accelerator; failure is a bounded
  incident, never a partial trace.
- Probe site: `Scheduler.applyBlockedIndefinitely`
  (`Scheduler.java:410`) via `MessageBlockedIndefinitely`
  (`MessageBlockedIndefinitely.java:12`) — 0027 inserts the
  pass-plus-finalizers probe for MVar-blocked fibers only.
  MVar/STM exceptions are already distinct (`TopHandler.java:43-47`);
  the STM side stays Goal 0012.
- Finalizer vehicle: RTS fibers enqueued through the scheduler,
  starting unmasked, batched through the `Apply.applyVoid` seam
  (`Apply.java:57`).
- `WaitEdge`'s "Goal 0012 consumes these" (`WaitEdge.java:5-6`)
  re-homes HRP-core consumption to 0027 (mechanical comment update
  by 0027/governor at integration).

### 5. Memory-order rows (ADR 0013 §3 / RTS-SEMANTICS §8 shape)

Thunk/CAF rows stay ADR 0013 §3 unchanged. Rows below are read from
code at the base commit, except `Weak-LIVE` (new, decided here):

| Location | Writers → readers | Allowed races | VarHandle mode | Happens-before | Litmus |
|---|---|---|---|---|---|
| `MutVar.value` | any fiber → any fiber | concurrent read/write/CAS | `getAcquire`/`setRelease`, `compareAndSet`, `compareAndExchange`, `getAndSet` (`MutVar.java:25-64`) | acquire observe ⇒ written value | 0027 race litmus |
| `HsArray` elements | mutator → mutator/HRP | HRP reads only at a completed safepoint (§3) | plain `get`/`set` (`HsArray.java:76-88`); acquire + CAS loop for `compareAndExchange` (`:176-189`) | safepoint publication, else CAS linearisation | 0027 race litmus |
| `TVar` version/value | committer under `commitLock` → snapshot readers | concurrent commits/snapshots | `getAcquire`/`setRelease`, payload before version bump (`TVar.java:57-129`); watcher queue under `RtsLock` | stable value/version pair; no torn new-ver/old-val | 0027 race litmus |
| `StableTable` maps | any thread → any thread | concurrent mk/deRef/free | `ConcurrentHashMap` + `AtomicLong` (`StableTable.java:78-80`); entry fields final | map/ID atomicity + safe publication | 0027 race litmus |
| `WaitEdge.state` | waker/canceller → pass/waiter | settle vs settle | `volatile` + `synchronized` `tryAwake`/`tryCancel` (`WaitEdge.java:46-81`) | exactly-once BLOCKED exit | 0027 race litmus |
| `Weak-LIVE` word (new) | pass xor `finalizeWeak#` → `deRefWeak#`/pass | pass-vs-explicit race | single-word CAS claim LIVE→DEAD, exactly once; acquire reads | winner schedules/clears; loser observes | 0027 pass-vs-explicit litmus |

0027's freeze mints the litmus IDs, seeds, and N (ADR 0013 §5 shape);
each litmus ships with a failing plant.

### 6. Scope record detail

- 0027 pins D2a; D2b belongs to the I/O goal. The a/b boundary is
  the verdict's; the governor quotes its exact lines at integration
  — this ADR does not restate it.
- Staying in Goal 0012 per the draft: compact serialization,
  stable-name cleanup, CAF SRT-liveness and the registry-weakening
  turn, multi-capability stress, native-frame/bound-thread roots,
  host-GC qualification, STM deadlock classification, and the final
  support verdict.

## Consequences

- 0027 implements from §§1–5; its freeze pins per-field
  descriptors, the registry-bound value, and litmus IDs/seeds.
- Integration adds this file's freeze pin in
  `tests/foundation/test_normative_documents_frozen.py` (this branch
  is `docs/adr/`-only per its allowlist, so the pin is governor-owned).
- No packed guest heap (ADR 0003 / INV-HEAP-004); no Java interop
  surface (INV-COMP-005).

## Rejected alternatives

- Fixing the registry-bound number here: rejected — governor-owned
  freeze value, frozen with its resource evidence.
- Restating the D2a/D2b boundary here: rejected — verdict-owned;
  restating risks drift.
- Letting 0027 share STM deadlock classification: rejected —
  needs Goal 0010 STM; stays 0012.

## Acceptance checklist (operator / reviewer)

- [ ] §§1/4/5 paths and line numbers match code at the merge base,
      including all five required classes (`StablePtr`,
      `StableTable`, `MutVar`, `HsArray`, `TVar`).
- [ ] No numeric registry bound and no D2a/D2b restatement crept in.
- [ ] Governor quoted the verdict's D2a/D2b lines and added the
      freeze pin at integration.
