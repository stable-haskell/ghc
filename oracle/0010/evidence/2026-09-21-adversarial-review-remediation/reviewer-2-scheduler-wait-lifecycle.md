# Reviewer 2 — Scheduler / wait lifecycle / NIO / timers / sparks / bound threads

Domain: Scheduler, Fiber, NioWait, TimerService, SparkPool, BoundThread, delivery paths (AsyncHarness, Dispatcher). Read-only; nothing was built or executed. All dynamic claims are INFERENCE per INV-TEST-002; code-path claims are FACT with citations.

## Scope

Commits `866932da..7f2b46c4` (`90c80b1b`, `c4c74eac`, `061265f0`, `7f2b46c4`). Files at HEAD read in full: `Scheduler,Fiber,NioWait,TimerService,SparkPool,BoundThread,Stm,StmTxn,TVar,WaitEdge,AsyncHarness,Dispatcher,Stop,AsyncReq,Capability.java`; tests `StmCheck,SchedCheck,AsyncCheck,LitmusCheck.java`, `tests/goal0008/test_async_cases.py`; docs `GOAL-0010-FREEZE.md`, `GOAL-0010-INTERFACE-MAP.md`, `AC-STATUS.md`, h10 evidence NOTES.md, remediation-gate log tail.

## Verdicts on prior findings

### C1 — PARTIALLY-FIXED (and the delivery itself is broken — see NEW-C1)

- FACT: `Fiber.clearBlockForAsync` (`Fiber.java:346-364`) dispatches on `blockedOn` type: Thunk → `dropWaiterForAsync`, TVar → `Stm.cancel`, `NioWait.Registration` → `reg.cancelSelf()`, `TimerService.Handle` → `h.cancelSelf()`, else → `Stm.cancel`; `AsyncHarness.tryDeliver` (`AsyncHarness.java:70`) and `Dispatcher.pollAsync` (`Dispatcher.java:126`) both call it. STM branch regression-tested (`StmCheck.java:72-90`).
- FACT (coverage gap): the NioWait.Registration and TimerService.Handle branches have zero test coverage. `SchedCheck.throwTos` (`SchedCheck.java:87-105`) sets `target.blockedOn = new Object()` — only the `else` fallback is exercised.
- INFERENCE: cancel-after-woken is safe (`WaitEdge.java:52-71` arbitrates `tryAwake`/`tryCancel`; both `cancelSelf` variants bail on settled edges). Cancel-before-registration is a lost-cancel window (delivery reads `blockedOn == null`, the arm then publishes a fresh block onto a fiber carrying an installed exception) — latent in concurrent wiring.
- The C1 crash tail is still reachable via two new routes (NEW-C1, NEW-H1).

### H1 (prior H5) — BoundThread `t.interrupt()`: PARTIALLY-FIXED / REGRESSED-in-intent

- FACT: no `.interrupt()` remains under `jvm/rts/src` (only `Thread.currentThread().interrupt()` status-restores in test files). ForbiddenApi scanner roots are `jvm/rts/src` and `jvm/compiler/src` (`tests/goal0008/test_async_cases.py:61-63`) — gate no longer reds. INV-RTS-001 respected.
- FACT: the replacement timeout path is broken. `BoundThread.java:72-77`: on `done.await(30s)` timeout the code does `t.setDaemon(true)` ("Detach as daemon so tests can end"). `Thread.setDaemon` throws `IllegalThreadStateException` when the thread is alive (JDK specification); in the timeout path the carrier is alive by definition. The detach can never succeed in the scenario it exists for; the non-daemon JVM-exit leak persists behind an unchecked exception. Path untested. The leak half of H5 is NOT-FIXED.

### Tid finding (prior H6) — PARTIALLY-FIXED (honest in code; canonical criterion unmet)

- FACT: relabeled honestly — `BoundThread.java:15-19` javadoc states "JVM carrier thread id ... not an OS `gettid`"; field renamed `carrierJvmTid`; deprecated `nativeThreadId()`/`nativeIdOfCurrent()` have zero consumers. `docs/testing/GOAL-0010-FREEZE.md:35,50` revised at `866932da` ("H6 revision 2026-09-21").
- FACT: the goal's AC text was never revised (`goals/0010-...md:96` still "stable native OS-thread identity"). AC-STATUS row 7 claims PASS against the reworded freeze, not the goal's canonical criterion. A freeze note cannot narrow a goal AC.

### H4 — throwTo to a blocked fiber: PARTIALLY-FIXED, with a new CRITICAL defect (NEW-C1)

- FACT: re-queue added — `Scheduler.java:164-175` readies the target after RAISE install; comment cites H4.
- FACT: `ackThrowers` (`Scheduler.java:183-188`) is still an empty loop. A sender that receives `"blocked"` (`Scheduler.java:177-179`) is stranded off-runq with `blockedOn = target`; nothing ever readies it. "H1–H11 closed" is false for H4's sender half.

### H10 — out of lane except one observation

- FACT: `StmTraceDump.java:44-49` filters out `stm-resume-armed`/`stm-resume` events "for model comparison; model has no resume" — the oracle is normalized around the H7 mechanism rather than validating it.

### M1 — PARTIALLY-FIXED with doc overstatement

- FACT: timer/NIO ingress is real: `Scheduler.attachTimers`/`attachNio` + `pollIngress()` at the top of `step()` (`Scheduler.java:40-48, 80-103`); wake paths call `Scheduler.ready` (`TVar.java:153-155`, `TimerService.java:113-115,138-140`, `NioWait.java:154-156`).
- FACT: ingress only runs while the scheduler has work. `runUntilIdle` (`Scheduler.java:144-151`) exits as soon as every runq is empty — an idle scheduler with a pending REAL timer never polls again; a system whose only work is a timer deadlocks. The retained tests drive `s.pollIngress()` in their own loops (`StmCheck.java:394-397, 446`).
- FACT: `Capability.sparks` is still read by no one (only assignment sites `Scheduler.java:34-36`). Interface map §2a marks it "Delivered" — assignment without any reader does not deliver spark ingress. No scheduler path converts sparks into runnable work.

### M3 — PARTIALLY-FIXED

- FACT: mechanism consistent across both commits (eager `removeIf(e -> state != BLOCKED)` under each structure's lock): TVar in `c4c74eac`, TimerService/NioWait in `061265f0`. No false-dead pruning path found.
- FACT (residues): (a) `NioWait.regs` is never pruned — registrations (strong refs to `Fiber`) accumulate for the NioWait lifetime (`NioWait.java:56-57, 86-89, 206-208`; no `regs.removeIf` anywhere); (b) `TimerService.cancel` leaves cancelled handles in the priority queue until due (`TimerService.java:105-117`); (c) `BOUND_PARK` edges are constructed but never registered (`BoundThread.java:46-64` local, cancelled in `finally`) — invisible to Goal 0012, and the AC8 evidence is the tautology `WaitEdge.Kind.BOUND_PARK != null` (`StmCheck.java:499`).

### M4 — PARTIALLY-FIXED

- FACT: `cancel` now readies the waiter (`TimerService.java:113-115`); `shutdown` cancels and clears but readies no one (`TimerService.java:151-158`) — a parked fiber gets `blockedOn = null` and is silently lost (no trace, no wake, pruned edge). Same for `NioWait.close()` (`NioWait.java:216-227`). REAL mode still has no driver beyond busy-only ingress.

### M5 — FIXED

- FACT: `close()` (`NioWait.java:210-266`) settles registrations under the regs lock, then cancels key/closes selector/sink/source with first-exception + `addSuppressed` — no early-exit leak. `poll()` guards `closed` and catches `ClosedSelectorException`/`CancelledKeyException`/`ClosedChannelException` (`NioWait.java:114-123, 162-164`). Minor: a `waitReadable` racing `close` can escape unchecked (unreachable single-threaded).

### M6 — NOT-FIXED — REGRESSED into a lost-wakeup defect (NEW-H3)

`NOTES.md:15` documents "one unsettled waiter per poll" as the closure; that is the defect, not the fix. See NEW-H3.

### H8 (spark deque) — sync half FIXED; accounting/semantics half NOT-FIXED

- FACT: `create`/`turn` synchronize on per-deque monitors (`SparkPool.java:48-50, 62-67`); owner-`pollFirst` vs thief-`pollLast` serialized — no duplicate delivery or ABA in extraction.
- FACT (residues): `pending()`/`pendingAll()` read `ArrayDeque.size()` unlocked (`SparkPool.java:90-100`); counters `created/converted/fizzled/stolen` incremented outside locks (`SparkPool.java:51, 70, 80, 85`) — lost updates under concurrency. `Spark.thunk` remains opaque `Object`, no blackhole claim; `spark-at-most-once` asserts only that an empty deque returns null (`StmCheck.java:325`). AC-STATUS row 4 PASS overstates.

### M10 — double-park clobber: NOT-FIXED, re-badged as bounded

- FACT: `TimerService.arm` (`TimerService.java:95`), `NioWait.waitReadable` (`NioWait.java:89`), `TVar.watch` (`TVar.java:96`) all set `fiber.blockedOn` unconditionally — no single-waiter discipline. A superseded wait's edge stays BLOCKED; when it settles, the wake path clears current `blockedOn` without identity check and readies the fiber — clobber + double-wake.
- FACT: AC-STATUS M10 row re-badges the unfixed P0 item ("single-waiter discipline") as a Goal 0012 concern.

## New findings

### NEW-C1 (CRITICAL) [FACT topology / INFERENCE behavior] — throwTo delivery installs the exception but never unwinds it; "delivered" ack is semantically false

`Scheduler.throwTo` (`Scheduler.java:164-175`) calls `async.tryDeliver(target, "throwto")` and captures the returned `Abi.RAISE` into a local used only for the ack/ready decision. `AsyncHarness.tryDeliver` (`AsyncHarness.java:59-75`) pops the request, sets `f.raised`/`f.deliveringAsync`, and returns RAISE — the return value is the only thing that drives unwinding (in `Dispatcher.pollAsync` it becomes `status`, `Dispatcher.java:29-35, 55-56`). `throwTo` discards it, readies the target, and the next `Dispatcher.run` enters CONTINUE, where `pollAsync` finds an empty pending queue — nothing re-enters the RAISE case for an already-installed exception, and no code checks `f.raised` at dispatch entry. The block's normal continuation runs to completion; the async exception is dropped (INV-RTS-002; foundation of AC6). Aggravator: the stale `deliveringAsync = true` misroutes later synchronous RAISEs into `AsyncUnwind.run` (`Dispatcher.java:88-91`). Falsification: park a fiber on STM/NIO/timer, `throwTo`, step, observe target reach DONE with no unwind and `raised != null`. Untested today.

### NEW-H1 (HIGH) [FACT topology / INFERENCE exception] — throwTo to a cleanly DONE target re-queues a dead fiber; `Stop.run` pops an empty stack

`targetDone` (`Scheduler.java:190-192`) tests only `faultMessage() != null`, which distinguishes FAULT/uncaught, not clean DONE. A throwTo to a cleanly DONE target: pending request enqueued → deliverable → RAISE → `ready(target)` → next `step()` runs `Dispatcher.run` → CONTINUE → no pending → `Stop.run` executes `f.popR()` (`Stop.java:21-24`) with `rsp == 0` → `ArrayIndexOutOfBoundsException` out of the scheduler. Also reachable via any stale M10 wake landing on a DONE fiber. GHC semantics require throwTo-to-dead-thread to ack promptly; "dead" detection misses half the dead states.

### NEW-H2 (HIGH) [FACT] — BoundThread timeout "daemon detach" cannot work

`BoundThread.java:72-77`. Covered under H1/H5 above; listed separately because the comment and remediation narrative are falsified by the JDK contract. Untested (30 s path).

### NEW-H3 (HIGH) [FACT] — NIO wakeup bytes drained en masse but wake exactly one waiter: lost wakeups (M6 regression)

`NioWait.poll` (`NioWait.java:128-160`): on a readable source key it calls `drainSource()` — which discards all pending bytes (`NioWait.java:168-173`, count ignored) — then wakes exactly one unsettled registration and returns. N queued `signal()` bytes produce exactly one wake, ever; subsequent `poll()` sees an empty pipe (`selectNow() == 0`). Two waiters with two signals → the second waiter permanently blocked (AC6 violated; liveness). Second surface: `signal()`'s full-pipe path (`NioWait.java:99-112`) calls `drainSource()` itself — a signaling thread under backpressure destroys other waiters' pending wakeup bytes. Correct token discipline requires counting drained bytes and waking one waiter per byte. No test registers two waiters or double-signals (`StmCheck.nio`, `StmCheck.java:410-449`, is strictly one fiber / one signal per case).

### NEW-M1 (MEDIUM) [FACT] — `NioWait.regs` never pruned: unbounded strong retention of fibers (INV-HEAP-002 duty)

Cancelled/settled registrations and their fibers retained until `close()`; `poll`'s waiter scan degrades over settled head entries.

### NEW-M2 (MEDIUM) [FACT] — shutdown/close strand parked waiters silently

`TimerService.shutdown` and `NioWait.close` clear `blockedOn` but do not `ready()`; contrast `cancel()`, which does. Silent loss with no trace and no live edge for Goal 0012.

### NEW-M3 (MEDIUM) [FACT] — `Fiber.stmWatchTokens` plain `ArrayList` copied/cleared cross-thread without synchronization

`StmTxn.clearWatchesOnWake` (`StmTxn.java:193-205`) invoked from committer path (under TVar commitLocks) and async-cancel path (`Stm.cancel` ← `clearBlockForAsync`, no lock) — torn copies / CME possible; per-edge monitors make the effect idempotent but the field access is an undocumented JMM surface (prior M2 residue, unfixed). Same class: `Fiber.blockedOn` plain cross-thread writes, `Registration.settled`/`Handle.cancelled` plain reads, `AsyncReq.markDelivered` non-atomic check-then-set (`AsyncReq.java:31-37`).

### NEW-M4 (MEDIUM) [FACT] — SparkPool accounting and size reads outside the deque locks

`pending`/`pendingAll` unsynchronized (`SparkPool.java:90-100`); counters outside locks (`SparkPool.java:51, 70, 80, 85`). The "spark deque sync" claim covers extraction only.

### LOW

- L-a [FACT]: `timer-cancel-ready` (`StmCheck.java:367`) passes on the disjunct `runq.contains(g) || g.blockedOn == null` — cannot fail on the stranding it names.
- L-b [FACT]: `edge-bound-park-kind-exists` (`StmCheck.java:499`) asserts an enum constant is non-null — tautology feeding AC8 evidence.
- L-c [FACT]: `NioWait.sourceKey` check-then-act registration (`NioWait.java:82-84`) unsynchronized; benign duplicate-register, concurrent-wire only.
- L-d [INFERENCE]: `Scheduler.step`'s YIELD/BLOCK re-queue paths (`Scheduler.java:126, 129`) lack the `contains` guard that `ready()` has — a `ready()` mid-dispatch duplicates the runq entry on YIELD. Unreachable single-threaded; footgun for multi-capability.

## Could not verify

No execution permitted: NEW-C1/H1/H2/H3 are static path/JCK-contract arguments needing failing-first reproducers. Retained gate-log provenance is the integrity lane's question. Multi-capability interleavings unexercised by design (freeze pins STM stress to one caller thread). Out-of-tree consumers of deprecated nativeThreadId helpers. H10 model-agreement adequacy is the integrity lane's mandate.

## Bottom line

The remediation's STM-side mechanics are real and internally consistent, and M5 is genuinely closed. But the async-delivery core is not fixed, it is re-broken in a quieter way: cancellation now happens (C1's letter) while the delivered exception itself is dropped for blocked targets (NEW-C1); a cleanly-dead target crashes the scheduler through the new re-queue path (NEW-H1); the NIO rewrite traded over-waking for permanent lost wakeups and documents the defect as the fix (NEW-H3 / M6); the bound-thread leak fix is a no-op that throws (NEW-H2); `ackThrowers` remains empty while AC-STATUS claims H4 closed; M10 is unfixed but re-badged; and the spark-ingress half of M1 was closed by editing the interface map rather than the code. AC2, AC4, AC5, AC6, AC7, and AC9 as recorded in AC-STATUS are not supported by the code at HEAD; the gate is green because none of the new defect paths has a test. No sign should proceed on this state.
