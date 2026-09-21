<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — interface and path map

Reconciliation gate step 5. Prerequisite Goal 0009 is complete at signing pin
`16f1ebc8` (`oracle/0009/AC-STATUS.md`). This map changes no acceptance
criterion. `docs/testing/GOAL-0010-FREEZE.md` is the bar.

## 1. Protected

| Surface | Path |
|---|---|
| Goal criteria | `goals/0010-stm-sparks-timers-nio-bound-threads.md` |
| This freeze | `docs/testing/GOAL-0010-FREEZE.md` |
| Goal 0009 scheduler/MVar | `docs/testing/GOAL-0009-FREEZE.md`, `jvm/rts/.../{Scheduler,MVar,Capability,Fiber}.java` |
| Goal 0008 async delivery | `docs/testing/GOAL-0008-FREEZE.md`, `jvm/rts/.../AsyncHarness.java` |
| ADRs 0002, 0003, 0004, 0008, 0012, 0013 | `docs/adr/` |
| Selected semantics S-4/S-6 | `docs/architecture/SELECTED-SEMANTICS.md` |
| Reachability edge vocabulary | `docs/architecture/REACHABILITY-AND-GC.md` |
| Earlier oracles | `oracle/0005/**` through `oracle/0009/**` expected results |

JSTG v2 is not amended. Blocked-indefinitely classification policy remains Goal
0012; this goal exposes classified wait/reachability metadata Goal 0012 can
read. Ordinary C FFI is Goal 0015. Full `base` Handle port is Goal 0013.

## 2. Surfaces this goal adds

| Path | Role |
|---|---|
| `TVar` | Versioned mutable cell; FIFO retry watchers; VarHandle publish |
| `StmTxn` / `Stm` | Transaction log, validate/commit, `retry`, `orElse`, async cleanup |
| `stm/StmModel` (Java or Python) | Independent small reference model for serializability |
| `Spark` / `SparkPool` | Create/convert/fizzle accounting; work-stealing deque per capability |
| `TimerService` | Virtual-time and real-time timers; cancel; completion queue |
| `NioWait` (`NioDevice` alias) | Selector-backed wait; sandboxed pipe/socketpair; cancel/close |
| `BoundThread` | Dedicated platform carrier for one Haskell fiber; JVM carrier tid helper |
| `WaitEdge` | Classified reachability descriptor on every wait structure |
| `StmCheck` (and companions) | Deterministic corpus covering STM/spark/timer/NIO/bound ACs |

`Capability.sparks` holds the shared `SparkPool` assigned by `Scheduler`.
`Scheduler.attachTimers` / `attachNio` are the I/O/timer completion ingress;
`step()` polls `TimerService.fireDue` and `NioWait.poll` before run-queue
dispatch. STM retry wake, timer fire, NIO ready, and bound-thread completion
all call `Scheduler.ready`. `Fiber.blockedOn` may name any of the wait
structures above; cancel must clear watches exactly once.

## 2a. Delivered vs deferred (adversarial M1 closure)

| Promise | Status |
|---|---|
| Capability spark deque | **Delivered** — `Capability.sparks` assigned; pool used via `Scheduler.sparks` |
| I/O/timer completion ingress | **Delivered** — `Scheduler.attachTimers` / `attachNio` + poll in `step` |
| Scheduler wake paths (STM/timer/NIO/bound) | **Delivered** — each path calls `Scheduler.ready` |
| `NioDevice` type name | **Delivered as alias** — `NioWait` is the sole device type; map uses that name |
| Production callers outside harness | **Bounded** — Goal 0010 substrate is exercised by `StmCheck` / corpus; compiler emission of STM/IO primops is Goals 0013+ |

## 3. Wait / reachability metadata

Every wait structure (TVar retry watch, timer wait, NIO wait, bound-thread park)
exposes a closed descriptor:

| Field | Meaning |
|---|---|
| `kind` | `STM_RETRY` / `TIMER` / `NIO` / `BOUND_PARK` / … |
| `edgeClass` | `RESOURCE_TO_WAITER` (admin for strong mark; traced under wait policy) |
| `resource` | the TVar / timer / channel / carrier identity |
| `waiter` | blocked `Fiber` |
| `cancelToken` | identity used by async cleanup and close races |
| `state` | `BLOCKED` / `AWAKE` / `CANCELLED` (CAS; no double wake) |

Goal 0012 owns the HRP fixed-point and `BlockedIndefinitelyOnSTM` delivery.
Goal 0010 only guarantees the descriptors are complete and cancel-safe.
`waitEdges()` returns live `BLOCKED` edges only (settled edges pruned).

## 4. Event vocabulary (extensions)

`stm-new`, `stm-read`, `stm-write`, `stm-commit`, `stm-abort`, `stm-retry`,
`stm-orelse`, `stm-wake`, `stm-cancel-watch`,
`spark-create`, `spark-convert`, `spark-fizzle`, `spark-steal`,
`timer-arm`, `timer-fire`, `timer-cancel`,
`nio-wait`, `nio-ready`, `nio-cancel`, `nio-close`,
`bound-enter`, `bound-exit`, `bound-tid`.

Goal 0009 events remain unchanged.

## 5. Ownership

Governor owns this map, the freeze, STM serializability pins, and the wait-edge
vocabulary. Writers may not treat Loom interruption as STM/NIO cancellation,
may not use `synchronized` for TVar publish, and may not omit cancel-safe
watch removal.
