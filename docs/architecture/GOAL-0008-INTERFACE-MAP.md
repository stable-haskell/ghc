<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0008 — interface and path map

Reconciliation gate step 5. Prerequisite Goal 0007 is complete at signing pin
`5d139ba4` (`oracle/0007/AC-STATUS.md`). This map changes no acceptance
criterion. `docs/testing/GOAL-0008-FREEZE.md` is the bar.

## 1. Protected (governor-owned; never silently edit)

| Surface | Path |
|---|---|
| Goal criteria | `goals/0008-asynchronous-exceptions-and-stack-observability.md` |
| This freeze | `docs/testing/GOAL-0008-FREEZE.md` |
| Goal 0007 freeze and corpus | `docs/testing/GOAL-0007-FREEZE.md`, `oracle/0007/**` |
| Goal 0006 freeze, ADR 0013, corpus | `docs/testing/GOAL-0006-FREEZE.md`, `docs/adr/0013-*.md`, `oracle/0006/**` |
| Goal 0005 freeze and corpus | `docs/testing/GOAL-0005-FREEZE.md`, `oracle/0005/**` |
| Dispatcher ABI | `docs/adr/0012-dispatcher-execution-abi.md` |
| Runtime-owned scheduler | `docs/adr/0004-runtime-owned-scheduler.md` |
| Explicit stack | `docs/adr/0002-explicit-semantic-stack.md` |
| Native noDuplicate oracle | `oracle/0001/src/NodupOnce.hs`, `oracle/0001/contract.json` STACK-006 |
| Profile poll fuel | `profiles/initial-profile.json` `poll_fuel` |
| Abi status/kind numbers | `jvm/rts/src/ghcjvm/rts/Abi.java` |

JSTG v2 is not amended. Async enqueue, mask transitions, and delivery are an
RTS protocol. Full concurrent `throwTo` sender scheduling is Goal 0009; this
goal freezes the handshake and implements a deterministic pre-scheduler
harness.

## 2. Surfaces this goal extends

| Path | Today (after Goal 0007) | This goal |
|---|---|---|
| `jvm/rts/.../Fiber.java` | `mask` 0/1; `raised`; fuel; no pending queue | Three-state mask; FIFO pending async queue; delivery flag / event counters |
| `jvm/rts/.../Dispatcher.java` | Safe point between blocks; YIELD resets fuel; RAISE unwinds sync | At each safe point (block boundary and YIELD), deliver at most one pending request when mask permits; never via Java interruption |
| `jvm/rts/.../MaskFrame.java` | Restores prior `int` mask | Same; prior value may be interruptible or uninterruptible |
| `jvm/rts/.../CatchFrame.java` | Restores mask; clears `raised` | Same under async unwind |
| `jvm/rts/.../ThunkUpdate.java` | Sync unwind reverts black hole | Async unwind packages frames above UPDATE into `ApStack` (raiseAsync); sync path unchanged |
| `jvm/rts/.../Thunk.java` | Claim / BLACKHOLE / publish / revert | `noDuplicate` claim flag; async interruption must not replay protected effects |
| `jvm/compiler/.../Codegen.java` | Fuel poll → YIELD | Unchanged for delivery (delivery is dispatcher-side); may expose mask helpers later |
| `spikes/stack/.../Machine.java` | Full async prototype | Design reference only; not production |

## 3. Async protocol inventory

| Name | Role |
|---|---|
| `AsyncReq` | Ordered request: sequence, `HsException`, source label, delivered bit |
| `Fiber.pending` | FIFO deque; enqueue is `throwTo` / harness inject; pop only on delivery |
| `Fiber.mask` | `0` unmasked, `1` masked interruptible, `2` masked uninterruptible |
| `deliverable(Fiber)` | Unmasked → yes if pending; interruptible → only when blocked interruptibly; uninterruptible → never |
| `Dispatcher` safe point | Accel quiescent (`YIELD` or between blocks); live-extent check; at most one delivery → `RAISE` |
| `ApStack` | Closure holding captured explicit frames from async UPDATE packaging |
| `AsyncHarness` | Deterministic sender/target without Goal 0009 scheduler; event log |
| Event record | enqueue, mask enter/exit, deliver, unwind site, ack, target-death |

## 4. Handshake frozen for Goal 0009

1. Sender enqueues `AsyncReq` on the target fiber (capability wake is 0009).
2. Target reaches a semantic safe point with accelerator frames quiescent.
3. If `deliverable`, pop one request, set `raised`, enter `RAISE`.
4. Async UPDATE packaging writes `ApStack` / indirection; sync UPDATE still
   reverts or raises as Goal 0007.
5. Catch installs handler and restores mask; competing requests stay queued.
6. Target death with pending requests: deterministic event record, no double
   delivery.

## 5. Forbidden

- `Thread.interrupt` / `interrupted` / `Thread.stop` / `suspend` / `resume` as
  Haskell async delivery.
- Catching `Throwable` in the dispatcher to invent async exceptions.
- Delivering while Java accelerator frames still hold unique live Haskell state.
- Editing `oracle/0001` STACK-006 expectations or Goal 0005–0007 expected outputs.

## 6. Paths this goal adds

- `jvm/rts/src/ghcjvm/rts/AsyncReq.java`
- `jvm/rts/src/ghcjvm/rts/ApStack.java` (or equivalent under existing Closure hierarchy)
- `jvm/rts/src/ghcjvm/rts/AsyncHarness.java` (test / deterministic driver)
- `jvm/rts/test/...` SelfCheck extensions and forbidden-API scanner
- `tests/goal0008/` state-machine and differential suites
- `oracle/0008/` corpus / expected / evidence (as required by the freeze)

## 7. Ownership

| Owner | Paths |
|---|---|
| Governor | freeze, this map, goal criteria, oracle expected, Abi numbers, handshake §4 |
| Writer A | Fiber queue/mask/delivery, Dispatcher safe-point delivery, AsyncHarness, events |
| Writer B | ApStack / raiseAsync UPDATE path, noDuplicate, corpus after interface freeze |
| Reviewer | read-only: forbidden Java APIs, safe-point quiescence, duplicate-effect, event order |
