<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0019: Goal 0027 reachability-pull-ahead contract

- **Status:** Draft (for operator/governor acceptance)
- **Date:** 2026-10-01
- **Rev:** R-1..R-9 per verdict `ADR-0019-aa637a42`
  (operator decisions F-A..F-G, 2026-10-01); short delta review
  pending. R-10 (freeze pin + `WaitEdge` move) is governor-owned
  at integration.
- **Goal:** Goal 0027 (draft `e1011a3e`, operator verdict
  ACCEPT-WITH-REVISIONS)
- **Refines:** ADR 0003 (HRP over host objects);
  `docs/architecture/REACHABILITY-AND-GC.md` §§3–5/7 (administrative
  roots, closed edge classification, key-conditioned A-09 fixed
  point, safepoint gate); ADR 0013 §3 (memory-order rows — one new
  row, §5, with a one-line pointer back in ADR 0013 per F-B/R-9);
  ADR 0004 (scheduler-owned deadlock path);
  `docs/architecture/GOAL-0011-MEMORDER.md` (mutator-side modes —
  the 0027 litmus question is pass-vs-mutator, not mutator-vs-mutator)
- **Does not amend in place:** accepted ADRs stay byte-identical,
  except the single F-B pointer line in ADR 0013
  (operator-authorized, R-9) and the new Goal-0027-owned pending
  rows in `docs/adr/0015-allowlist-v3.json` (operator-authorized, R-6)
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

The table below names the semantic holders found by reading every
class under `jvm/rts/src` at the base commit (79 files). It is an
index, not the rule. The rule is mechanical: 0027's freeze step
classifies **every reference-typed field — instance and static —
of every RTS type, including nested, anonymous, local and record
types and lambda/captured state, in `jvm/rts/src`, plus every
compiler-generated `statics` array and static field emitted into
program classes**, enumerated mechanically at 0027's first freeze
commit with no exclusions — including static holders such as the
`RtsExceptions` static `Con` closures and `DeviceErrno.BOUND`.
The check is a standing gate, so a reference field added after the
freeze without a row fails the build; and the classification is
closed over every runtime object kind (REACHABILITY-AND-GC §4).
Fail-closed handling: any reference field without a row fails the
freeze build; any object kind the pass cannot trace (opaque
lambdas, unregistered native handles) fails the freeze unless
redesigned into a traceable form — there is no silent default
kind.

| Class | Path:line | HRP role |
|---|---|---|
| `StableTable` | `jvm/rts/src/ghcjvm/rts/StableTable.java:12` | owns the `ptrs`/`names` maps; `RUNTIME` is the program table |
| `StableTable.StablePtr` (nested; no standalone file) | `jvm/rts/src/ghcjvm/rts/StableTable.java:20` | strong registered root until `free` |
| `StableTable.names` | `jvm/rts/src/ghcjvm/rts/StableTable.java:79` | `StableName` table is `ADMIN_ONLY` (§2; F-G) — otherwise every stable-named key is immortal |
| `MutVar` | `jvm/rts/src/ghcjvm/rts/MutVar.java:8` | mutable cell; payload is a strong edge from a marked holder |
| `HsArray` | `jvm/rts/src/ghcjvm/rts/HsArray.java:25` | array payload; element slots are strong edges from a marked holder |
| `TVar` | `jvm/rts/src/ghcjvm/rts/TVar.java:16` | versioned cell; value is a strong edge; `waitEdges` feeds §2 |
| `MVar` | `jvm/rts/src/ghcjvm/rts/MVar.java:25` | content + take/put/read queues; the 0027 deadlock probe site; `postHandOff` (`:333-347`) parks the handed value in `r[0]` under an in-flight message |
| `Thunk` | `jvm/rts/src/ghcjvm/rts/Thunk.java:42` | state/payload; INDIRECTION settles key liveness (draft F-8) |
| `Fiber` | `jvm/rts/src/ghcjvm/rts/Fiber.java:29` | TSO analogue; `r[]` (`:33`), `rs` slots, `raised` (`:157`), `pending` (`:171`), `deferredAsync` (`:104`), `stmWatchTokens` (`:114`), `currentTxn` (`:121`) are strong edges **only from a true-root fiber** (§2); `stmResumeBody` (`:127`) is an opaque lambda — the freeze refuses it or 0027 redesigns it; `blockedOn` (`:88`) is the waiter→resource edge, which may not justify liveness during deadlock analysis |
| `Capability` | `jvm/rts/src/ghcjvm/rts/Capability.java:16` | `runq` (`:21`) fibers are true roots; `inbox` (`:34`) in-flight messages are semantic (§2, G-6c) |
| `Scheduler` | `jvm/rts/src/ghcjvm/rts/Scheduler.java:31` | `registry` (`:47`) is `ADMIN_ONLY` (§2); `throwToRequests` (`:69`) is semantic while pending; `handshake` (`:894`) is the safe-point seam 0027 must make real (§4) |
| `Message*` | `jvm/rts/src/ghcjvm/rts/MessageThrowTo.java:13` | `target`/`sender`/`exception`/payload fields are semantic in-flight edges until applied |
| `HsException` | `jvm/rts/src/ghcjvm/rts/HsException.java:11` | `payload` (`:29`) is a strong edge from a marked holder |
| `ApStack` | `jvm/rts/src/ghcjvm/rts/ApStack.java:13` | captured `frames` (`:15`) / `refs` (`:61`) are strong edges from a marked holder |
| `Con` subclasses | `jvm/rts/src/ghcjvm/rts/Con.java:125` | payload words/refs (`ConN.r`, `:127`) are strong edges |
| `Pap` | `jvm/rts/src/ghcjvm/rts/Pap.java:30` | payload words/refs are strong edges |
| `TimerService.Handle` | `jvm/rts/src/ghcjvm/rts/TimerService.java:26` | `fiber` (`:29`) has an external waker — a true root (§2) |
| `NioWait.Registration` | `jvm/rts/src/ghcjvm/rts/NioWait.java:29` | `fiber` (`:31`) has an external waker — a true root (§2) |
| `BoundThread` | `jvm/rts/src/ghcjvm/rts/BoundThread.java:1` | fibers in bound/foreign calls are externally wakeable roots (G-12.3) |
| `Linker` statics | `jvm/rts/src/ghcjvm/rts/Linker.java:164` | `staticValues` (`:164`), `nullary` (`:165`), `Plan.statics` (`:62`, `:140`) are static/link-time closures — true roots (§2); plus the Goal 0026 RTS root file (`jvm/rts/rts-roots.json`) |
| `CafRegistry` | `jvm/rts/src/ghcjvm/rts/CafRegistry.java:16` | strong map while 0012 keeps CAF liveness non-SRT (target-defined); code uses `ConcurrentHashMap` + `VarHandle` (`:21-30`), see the §5 CAF delta note |
| `AsyncHarness` | `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:22` | `all` (`:30`) + `lastRaised` (`:36`) are `ADMIN_ONLY` (append-only diagnosis, `:89`) |
| `SparkPool.Spark` | `jvm/rts/src/ghcjvm/rts/SparkPool.java:20` | sparks are **weak** (F-C, native parity): a spark never keeps its `thunk` (`:21`) alive |
| `ByteArray` / `Addr` / `NativeSegment` | `jvm/rts/src/ghcjvm/rts/ByteArray.java:1` | leaf/key kinds; a weak key may be a pinned/foreign buffer (e.g. `mallocForeignPtr` over `MutableByteArray#`) |
| `DeviceWorker` | `jvm/rts/src/ghcjvm/rts/DeviceWorker.java:1` | lane queues are foreign-thread in-flight state, traced or drained at the safe point (G-6c) |
| `WaitEdge` | `jvm/rts/src/ghcjvm/rts/WaitEdge.java:8` | classified wait relations consumed by the fixed point |

Fact: no `Weak#` record class exists at the base commit (only
`Thunk.touch` javadoc and pin predicates mention weakness). Hello
weak slice 1 lands the self-contained record; 0027 depends on that
slice and adds the RTS-owned registry. Unclassified fields fail the
build (REACHABILITY-AND-GC §4).

### 2. Liveness inputs

- **Strong roots (true fiber roots only).** The pass marks from:
  (a) the current fiber and fibers on run queues; (b) fibers with
  an external wake source (timer, NIO, bound/foreign call —
  G-12.3); (c) fibers reached through a reachable `ThreadId`
  (S-6; verdict OF-1); (d) the register, explicit-stack, async,
  and STM state of those fibers published at a completed
  safepoint handshake; plus `StablePtr` referents until freed,
  `CafRegistry` entries, static/link-time closures (§1 Linker /
  `rts-roots.json`), and payloads of marked holders
  (`MutVar`/`HsArray`/`TVar`/`MVar`/`Thunk`/`Pap`/`Con`/
  `ApStack`/`HsException`).
- **The scheduler registry is `ADMIN_ONLY`, not a root**
  (`Scheduler.java:46-47`: "all fibers ever spawned", append-only
  at `:113`, iterated at `:867`/`:930`). Blocked fibers and wait
  resources retained for diagnosis or exception delivery are
  administrative roots per REACHABILITY-AND-GC §3: they are not
  inserted into the initial semantic mark set merely because Java
  holds them strongly. Rooting the registry would mark every
  blocked fiber, so the OF-1 MVar `BlockedIndefinitelyOnMVar`
  deliverable could never fire and dead keys would stay alive on
  dead fibers' stacks. `Fiber.blockedOn` is the waiter→resource
  edge and may not justify liveness during deadlock analysis (§4).
- **In-flight messages are semantic.** Until the owner applies a
  message, its target, sender, exception, and payload are live:
  `Capability.inbox`, `Scheduler.throwToRequests` (while
  pending), `TimerService`/`NioWait`/`DeviceWorker` queues.
  Witness (`MVar.java:333-347`): `postHandOff` writes the value
  into `fiber.r[0]` of a still-`BLOCKED` fiber, removes it from
  the MVar queue, and posts `MessageHandOffComplete` — until the
  owner applies it, the value is reachable only through
  `Capability.inbox → target → r[0]`. A pass that roots only
  runqueues and explicit stacks would kill a weak key inside that
  value and falsely report `BlockedIndefinitelyOnMVar`.
- **Conditional inputs:** weak-registry records under the
  key-conditioned ephemeron fixed point (A-09; value and finalizer
  take one activation condition); `WaitEdge.RESOURCE_TO_WAITER`
  relations, traced only when the resource is independently
  marked. Dead weaks' values and finalizers are traced **after**
  the fixed point and do not re-enter it: a key reachable only
  through a dead weak's finalizer still dies in that pass
  (G-11a; A-09's `FA→K2` witness; oracle-pinned, R-8).
- **Static/CAF/link-time closures as keys never die** (G-11b;
  oracle-pinned, R-8). Weak death is decided before unreachable
  blocked fibers are resurrected (R-8): a key reachable only from
  a deadlocked fiber's stack dies and its finalizer runs. Both
  orderings are INFERENCE about native GHC and are pinned by the
  D-capture before the criteria freeze — the oracle capture comes
  before the pin.
- **`ADMIN_ONLY` edges never justify liveness alone**
  (`WaitEdge.java:23-28`): the scheduler registry,
  `StableTable.names` (the StableName table is `ADMIN_ONLY` now,
  F-G; its cleanup stays Goal 0012), `AsyncHarness.all` /
  `lastRaised`, and `StablePtr.edge` (already so classified,
  `StableTable.java:83-90`).
- **Sparks are weak** (F-C, native parity): native prunes sparks
  whose thunk is dead, and so does the HRP (§1 `SparkPool`).
- **Non-inputs:** host-GC timing or hints (HRP-only decider,
  INV-HEAP-003 — no `java.lang.ref` in the decider path); Java
  stack or locals (INV-STACK-003).
- `deRefWeak#` reads the `Weak-LIVE` word (§5 — one name
  everywhere; draft FORK-7).

### 3. Triggers and bounds

- **`performGC` routes to the HRP.** The routing is owned by 0027
  (OF-4) via ADR 0015 allowlist rows owned by Goal 0027 (F-D):
  the rows are staged as pending in
  `docs/adr/0015-allowlist-v3.json` (`rows_owned_by_goal_0027`,
  not admitted by any reader) and join the admitted `rows` only
  after the separate ADR 0015 v3-admission amendment (OF-R3, own
  ADR-event review) has landed **and** 0027 lands its routing
  test. It is not a Goal 0024
  primop-ABI item (Haskell `performGC` is plain Haskell, `=
  performMajorGC`; the `foreign import ccall` symbols are
  `performMajorGC`, `performBlockingMajorGC`, and `performGC` —
  bound by Haskell `performMinorGC` — all safe; pinned ghc-src
  rev `2c2ebfa8`,
  `libraries/ghc-internal/src/GHC/Internal/System/Mem.hs:37-54`,
  C decls `rts/include/rts/storage/GC.h:290-292`;
  `Admission.java:72` refuses other labels). The residual of that file (jstg-2.1-draft /
  rts-0.3-draft re-verified current at 693ab7fb against
  `Abi.java` and `profiles/initial-profile.json`) is recorded
  here and closed by the OF-R3 amendment event; the live
  INV-COMP-003 claim stays in `profiles/`.
- **The MVar deadlock path forces a pass** and runs resulting
  finalizer fibers before declaring `BlockedIndefinitelyOnMVar`
  (staged FORK-8, §4). STM classification stays Goal 0012.
- **Registry overflow schedules a pass, it never refuses** (F-A,
  OF-2): registry growth past the frozen threshold schedules an
  automatic pass at the next safe point — the third pass
  location, in §4. Refusal is only the hard cap after a failed
  pass. (Native never refuses `mkWeak#`; it collects.)
- **Bound governance:** every number comes from the native
  capture or `docs/operations/RESOURCE-BUDGETS.md`, never from
  JVM runs, and is frozen before any implementation commit. The
  freeze fixes all of: the registry threshold, the per-pass
  wall-clock cap, the peak-RSS ceiling, the fixed-point work cap
  (traced-edge/object budget; no fixed round count, native
  parity), and the seeds and N.
- **Every pass is gated by a completed global safepoint.**
  Timeout/abort yields zero semantic transitions and a recorded
  incident (REACHABILITY-AND-GC §7). A pass that aborts **on the
  deadlock path** retries boundedly, then raises a loud RTS fault
  (exit 4) — fibers are never left blocked forever by an
  aborted pass (F-F).
- Every bounded retry loop carries a wall-clock cap; 0027 freezes
  the trigger policy (pause, edge count, retention) and measures
  fixed-point rounds as an observation, never as a bound.

### 4. Pass locations

- **Safe-point contract (the gate 0027 must make real).** The
  gate succeeds only when **all** hold: (i) every carrier is
  parked at a scheduler boundary, **including the running
  fiber**; (ii) no fiber has `inAccelerator` set, and the flag
  is actually written by accelerator entry/exit; (iii) carriers
  are stopped with a happens-before edge for plain `Fiber`
  fields and plain `HsArray` stores read by the pass (e.g. a
  release/acquire under `RtsLock`); (iv) a scheduler is
  present and the caller exists. `Scheduler.handshake`
  (`Scheduler.java:894-907`) is the seam, **not** an existing
  gate: at the base commit it checks `f.inAccelerator` only for
  fibers in `c.runq` (the running fiber was already removed by
  `takeNext`), nothing in `jvm/rts/src` writes `inAccelerator`
  (`Fiber.java:67`, read at `Scheduler.java:898`), it stops no
  carrier, and it has no caller — so it always succeeds. 0027
  makes it real; failure stays a bounded incident, never a
  partial trace.
- **First slice (F-E): wire the production Scheduler into
  `Main`.** At the base commit production `Main.java:148-167`
  runs the entry fiber with `Dispatcher.run(f)`, `f.scheduler`
  stays null, nothing in `jvm/rts/src` or `jvm/compiler/src`
  constructs a `Scheduler`, and
  `Dispatcher.drainAtSafePoint` is a no-op on a null scheduler
  (`Dispatcher.java:150-157`). That wiring is the FIRST slice
  of Goal 0027 and an explicit prerequisite of every pass.
- **`performGC` suspends its caller** (G-6a): the call bounces
  (BLOCK-resume) so the pass runs from the scheduler with every
  live value on the explicit stack, never inside the call.
- **Java-local negative** (G-6b): a test holds a key only in a
  Java local across `performGC` and native answers `Just` —
  the HRP must agree (Java locals are never inputs, §2).
- **Foreign-thread in-flight messages** (G-6c): `Capability.inbox`,
  `Scheduler.throwToRequests`, `TimerService`, `NioWait`, and
  `DeviceWorker` state is traced or drained at the safe point.
  `touch#` (`Thunk.touch` → `Reference.reachabilityFence`,
  `Thunk.java:145-147`) is a host-GC fence only; under the HRP
  it keeps nothing alive except through the suspended caller (a).
- **Automatic-trigger pass** (F-A, §3): registry growth past the
  frozen threshold runs a pass at the next safe point.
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
  by 0027/governor at integration, with a `Goal-0005-Category:`
  trailer — R-10).

### 5. Memory-order rows (ADR 0013 §3 / RTS-SEMANTICS §8 shape)

Mutator-side modes are cited from
`docs/architecture/GOAL-0011-MEMORDER.md` (MutVar acquire/release/
CAS with `mut-*`, `HsArray` plain with `arr-*`, `StablePtr` map
publication with `sptr-*`, plus ByteArray/NativeSegment rows).
The 0027 litmus question is pass-vs-mutator — "the pass observes
the last pre-safe-point write" — not the mutator-vs-mutator races
owned by Goals 0010/0011. Rows below are read from code at the
base commit, except `Weak-LIVE` (new, decided here):

| Location | Writers → readers | Allowed races | VarHandle mode | Happens-before | Litmus |
|---|---|---|---|---|---|
| `MutVar.value` | any fiber → any fiber | concurrent read/write/CAS | `getAcquire`/`setRelease`, `compareAndSet`, `compareAndExchange`, `getAndSet` (`MutVar.java:25-64`) | acquire observe ⇒ written value | pass-observes-write litmus (GOAL-0011-MEMORDER `mut-*` for mutator-vs-mutator) |
| `HsArray` elements | mutator → mutator/HRP | HRP reads only at a completed safepoint (§3) | plain `get`/`set` (`HsArray.java:76-88`); acquire + CAS loop for `compareAndExchange` (`:176-189`) | safepoint publication, else CAS linearisation | pass-observes-write litmus (`arr-*` for mutator-vs-mutator) |
| `TVar` version/value | committer under `commitLock` → snapshot readers | concurrent commits/snapshots | `getAcquire`/`setRelease`, payload before version bump (`TVar.java:57-129`); watcher queue under `RtsLock` | stable value/version pair; no torn new-ver/old-val | pass-observes-write litmus |
| `StableTable` maps | any thread → any thread | concurrent mk/deRef/free | `ConcurrentHashMap` + `AtomicLong` (`StableTable.java:78-80`); entry fields final | map/ID atomicity + safe publication | pass-observes-write litmus (`sptr-*` for mutator-vs-mutator) |
| `WaitEdge.state` | waker/canceller → pass/waiter | settle vs settle | `volatile` + `synchronized` `tryAwake`/`tryCancel` (`WaitEdge.java:46-81`) | exactly-once BLOCKED exit | pass-observes-write litmus |
| **CAF registry map — known delta.** ADR 0013 §3 says "plain under confinement until 0008"; the code uses `ConcurrentHashMap` plus a `VarHandle` (`CafRegistry.java:21-30`). The pass reads this map, so the freeze re-derives this row from code; the 0013 line is recorded stale, not silently followed. | | | | | |
| weak registry insert/remove | `mkWeak#`/`finalizeWeak#` → pass | insert vs pass | TBD at freeze (volatile CAS or safepoint-confined) | pass observes every pre-safe-point insert | pass-observes-write litmus |
| finalizer queue | pass → finalizer fibers | enqueue vs drain | TBD at freeze | every scheduled finalizer runs exactly once | finalizer-delivery litmus |
| per-pass mark state | pass → pass (single-threaded or carrier-partitioned) | none across passes | confined; discarded at pass end | no mark bit leaks into the next pass | mark-hygiene plant |
| pass cross-carrier read of `Fiber`/explicit-stack state | carriers → pass | pass vs parked mutator | safe-point HB edge (§4(iii)); no plain cross-carrier read | pass observes the last pre-safe-point write | pass-observes-write litmus. This row overrides ADR 0013's "Fiber fields … none cross-thread" assumption — the pass is the first cross-thread reader. |
| `Weak-LIVE` word (new) | pass xor `finalizeWeak#` → `deRefWeak#`/pass | pass-vs-explicit race | **one** single-word volatile CAS claiming LIVE→DEAD, exactly once; `getAcquire` reads; exactly one winner; the loser observes DEAD and returns `Nothing`/schedules no finalizer | winner schedules the finalizer; fields are cleared, if ever, only by the pass at a safe point; loser observes | 0027 pass-vs-explicit litmus |

One name everywhere: the word is the `Weak-LIVE` word (§2 reads
it too — there is no separate "last-pass bit"). No `Just null`
window: no weak field is cleared outside a safe point (native
`finalizeWeak#` changes the info pointer and does not clear the
value), so a `deRefWeak#` that read LIVE with acquire can never
observe a cleared value; the litmus ships with an eager-clear
plant that must fail.

0027's freeze mints the litmus IDs, seeds, and N (ADR 0013 §5 shape);
each litmus ships with a failing plant.

### 6. Scope record detail

- 0027 pins D2a; D2b belongs to the I/O goal. The a/b boundary is
  the verdict's; the governor quotes its exact lines at integration
  — this ADR does not restate it.
- The StableName table is `ADMIN_ONLY` now, in 0027 (F-G); its
  cleanup stays Goal 0012.
- Staying in Goal 0012 per the draft: compact serialization,
  stable-name cleanup, CAF SRT-liveness and the registry-weakening
  turn, multi-capability stress, native-frame/bound-thread roots,
  host-GC qualification, STM deadlock classification, and the final
  support verdict.

## Consequences

- 0027 implements from §§1–5; its freeze pins per-field
  descriptors, the registry-bound value, and litmus IDs/seeds.
- Integration adds this file's freeze pin in
  `tests/foundation/test_normative_documents_frozen.py` and
  re-pins ADR 0013 for the one-line F-B pointer (governor-owned,
  R-10; this branch is `docs/adr/`-only per its allowlist).
- 0027's performGC routing criterion is prerequisite on the
  separate ADR 0015 v3-admission amendment (OF-R3, own ADR-event
  review); this event only stages the pending rows, it admits
  nothing.
- No packed guest heap (ADR 0003 / INV-HEAP-004); no Java interop
  surface (INV-COMP-005).

## Rejected alternatives

- Fixing the registry-bound number here: rejected — governor-owned
  freeze value, frozen with its resource evidence.
- Restating the D2a/D2b boundary here: rejected — verdict-owned;
  restating risks drift.
- Letting 0027 share STM deadlock classification: rejected —
  needs Goal 0010 STM; stays 0012.
- Refusing `mkWeak#` loudly at the registry cap: rejected (F-A) —
  native never refuses, it collects; overflow schedules a pass and
  refusal is only the post-failed-pass hard cap.
- Routing `performGC` across the Goal 0024 primop-ABI interface:
  rejected (F-D) — they are safe `ccall` symbols (Haskell
  `performGC` itself is `= performMajorGC`) and go via the ADR
  0015 allowlist rows owned by 0027.

## Acceptance checklist (operator / reviewer)

- [ ] §§1/4/5 paths and line numbers match code at the merge base,
      including all five required classes (`StablePtr`,
      `StableTable`, `MutVar`, `HsArray`, `TVar`).
- [ ] No numeric registry bound and no D2a/D2b restatement crept in.
- [ ] Governor quoted the verdict's D2a/D2b lines, added the
      freeze pin, and re-pinned ADR 0013 at integration.
- [ ] The `WaitEdge.java:5-6` comment move lands with a
      `Goal-0005-Category:` trailer (R-10).
