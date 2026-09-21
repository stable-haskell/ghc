<!-- SPDX-License-Identifier: Apache-2.0 -->
# 04 — RTS concurrency: adversarial read-only review

Reviewer: read-only concurrency adversary, no prior context. Repo pin: `4b33af2d`
(master, 2026-09-21 12:14). Area: `jvm/rts/src/ghcjvm/rts/` scheduler, async,
MVar, STM, wait structures, plus the cross-thread thunk/black-hole protocol.
Reproducers were compiled against the prebuilt `.build/jvm/rts` classes and run
outside the repo; the repo was not modified.

Claim labels: **FACT** = quoted code or observed program output. **INFERENCE** =
derived from code I read. **HYPOTHESIS** = not yet grounded.

---

## (a) Summary and maturity verdict

1. **FACT.** No production path constructs `Scheduler`, `MVar`, `TVar`,
   `SparkPool`, `TimerService`, `NioWait` or `BoundThread`: the only
   constructors live in `SchedCheck`, `StmCheck`, `StmTraceDump`. `Main.java`
   runs one `Fiber` through `Dispatcher.run` with no scheduler.
2. **FACT.** `jvm/compiler/.../Primops.java` emits arithmetic/bit primops only.
   There is no `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, `mask*#`,
   `delay#`, `par#`. No Haskell test program in the repo uses `Control.Concurrent`.
3. **INFERENCE.** Goals 0008–0010 therefore delivered a *hand-driven Java
   harness*, not a runtime: nothing they implement is reachable from compiled
   Haskell, and nothing is differentially tested against native GHC.
4. **FACT.** Except for one Goal 0006 thunk litmus (`LitmusCheck.l3`), no test
   in the area starts a second thread. `SchedCheck`, `StmCheck` and the Python
   drivers are strictly single-threaded.
5. **INFERENCE.** Every VarHandle/`synchronized`/CAS in MVar, TVar, StmTxn,
   WaitEdge and SparkPool is therefore *unexercised* machinery: the concurrent
   regime it exists for has never been run.
6. **FACT (verified by execution).** `putMVar` to a blocked taker hands the
   value to the taker **and** leaves the MVar full — the value is duplicated
   (CC-1).
7. **FACT (verified by execution).** An async exception delivered to a fiber
   blocked on an MVar leaves it in the MVar's waiter queue; a later `put`
   wakes the unwinding fiber and hands it a value (CC-2). This is the exact
   negation of Goal 0009 AC4.
8. **FACT (verified by execution).** `Scheduler.throwTo` acks `"delivered"` and
   the target then runs its next block normally: the exception is never
   unwound (CC-3). Senders that block are never released — `ackThrowers` is an
   empty loop (CC-4).
9. **FACT.** An uncommitted adversarial review dated 2026-09-21 11:39–11:43
   (`oracle/0010/evidence/2026-09-21-adversarial-review-remediation/REVIEW.md`)
   says **"DO NOT SIGN … 2 new CRITICAL, 9 new HIGH."** Goal 0010 was signed
   complete at 11:49:26 (`9060cffe`). No RTS source file was touched after
   `061265f0` (10:33). Every finding in it is live at HEAD (CC-14).
10. **Verdict: PROTOTYPE / HARNESS, not a runtime.** The design documents
    (ADR 0004, RTS-SEMANTICS §§4–8) are sound and the vocabulary is right, but
    the implementation is roughly two days of single-threaded scaffolding
    whose core operations (MVar handoff, `throwTo` delivery, black-hole wake,
    STM park) are each demonstrably wrong on the first adversarial probe.
    Goal 0011 should not have been activated on top of it.

### Claimed vs actual

| Goal / claim | Claimed | Actual (this review) |
|---|---|---|
| 0008 "async requests … delivered only from the dispatcher" | 9/9 AC PASS, 110 cases | Delivery works *inside `Dispatcher.run`*; the scheduler's own `throwTo` path drops the exception (CC-3). `catch` handler runs **unmasked**, unlike GHC (CC-9). |
| 0008 "interruption … leaves no wedged waiter or lost/duplicated update" | PASS | True for thunks inside one `Dispatcher.run`; false for MVar waiters (CC-2) and for any waiter once a scheduler exists (CC-5). |
| 0008 "differential corpus for throwTo-relevant outcomes" (deliverable) | PASS | No differential test exists. `AsyncCheck` is a self-contained Java harness; no native-GHC oracle for async. |
| 0009 "MVar … FIFO/single wakeup … cancellation, exception races" (AC2/AC4) | PASS | Value duplication (CC-1); stale waiter after async cancel (CC-2); `readQ` not drained on the putter-refill path (CC-8). |
| 0009 "`throwTo` sender blocks/acknowledges" (AC3) | PASS | Sender blocks forever (CC-4); delivery is a no-op (CC-3); a finished target is acked `"delivered"` and re-queued → `ArrayIndexOutOfBoundsException` (CC-6). |
| 0009 "Multi-capability stress passes JMM/race tests" (AC5) | PASS | **Vacuous.** Zero threads in `SchedCheck`. "Multi-capability" = round-robin over deques on one caller thread (the completion record admits this). |
| 0009 "no waiter remains registered after cancellation/async exception" (AC4) | PASS | Falsified by CC-2 in four lines of harness code. |
| 0009 "≥150 deterministic cases" (AC8) | PASS | 150 = 45 seed-equality + 40 put/take + 30 ack-string + 25 cancel + 6 migrate + 4 safepoint. No case steps a fiber after `throwTo`. |
| 0010 "STM commits atomic/validated under the reference model" (AC1) | PASS | Commit path is plausible; the "independent reference model" (`tests/goal0010/stm_model.py`) mirrors the Java line for line and agrees on **2** commit-only scripts. `retry` does not block the fiber (CC-7). |
| 0010 "Bounded randomized STM schedules" (AC3) | PASS | `stmRandomized` runs transactions to completion sequentially; there is no schedule and no interleaving. |
| 0010 "Spark … at-most-once evaluation obligations" (AC4) | PASS | `SparkPool` never looks at a thunk (`Object thunk`); "already evaluated" is a boolean test argument. Sparks are never run. Counters race (CC-12). |
| 0010 "NIO waits unblock/cancel/close cleanly" (AC6) | PASS | Two waiters, two signals, three polls ⇒ one wake; the second is stranded forever (CC-10). `close()` strands unsettled waiters silently (CC-11). |
| 0010 "Bound … stable native OS-thread identity" (AC7) | PASS (freeze reworded to JVM tid) | A `Callable` on a fresh non-daemon `Thread`; no fiber, no scheduler, no FFI affinity. Timeout path calls `setDaemon` on a live thread → `IllegalThreadStateException` (CC-13). |
| 0010 AC9 "No unresolved CRITICAL/HIGH" | PASS | Contradicted by an uncommitted review written 6 minutes before the signing commit (CC-14). |

---

## (b) Findings

| ID | Sev | Site | One line | Confidence |
|---|---|---|---|---|
| CC-1 | CRITICAL | `MVar.java:43-56,141-152` | `putMVar` to a blocked taker duplicates the value | VERIFIED-BY-EXECUTION |
| CC-2 | CRITICAL | `Fiber.java:346-364` | Async delivery leaves the fiber in the MVar waiter queue | VERIFIED-BY-EXECUTION |
| CC-3 | CRITICAL | `Scheduler.java:164-175` | `throwTo` acks "delivered" but never unwinds the target | VERIFIED-BY-EXECUTION |
| CC-4 | HIGH | `Scheduler.java:177-188` | `ackThrowers` is an empty loop: blocked senders are lost | VERIFIED-BY-EXECUTION |
| CC-5 | HIGH | `Thunk.java:93-105,172-184` | Black-hole publish/revert never re-queues the waiter | VERIFIED-BY-EXECUTION |
| CC-6 | HIGH | `Scheduler.java:190-192` | `throwTo` to a finished fiber re-queues it → AIOOBE | VERIFIED-BY-EXECUTION |
| CC-7 | HIGH | `Scheduler.java:107-124` + `Stm.java:56-58` | A fiber parked on `retry` stays on the run queue and is run to DONE | VERIFIED-BY-EXECUTION |
| CC-8 | MEDIUM | `MVar.java:58-84` | Taker's refill from a blocked putter never drains `readQ` | CONFIRMED-BY-READING |
| CC-9 | HIGH | `CatchFrame.java:35-46` | `catch` handler runs unmasked; GHC masks it | VERIFIED-BY-EXECUTION |
| CC-10 | HIGH | `NioWait.java:114-166` | One wake per poll after draining every byte: lost wakeups | VERIFIED-BY-EXECUTION |
| CC-11 | MEDIUM | `NioWait.java:210-227`, `TimerService.java:149-162` | close/shutdown clear `blockedOn` but ready nobody | CONFIRMED-BY-READING |
| CC-12 | HIGH | whole area | Every shared structure is plain/unsynchronised the moment a second thread exists | VERIFIED-BY-EXECUTION (MVar) |
| CC-13 | MEDIUM | `BoundThread.java:69-81` | Timeout path throws `IllegalThreadStateException`; carrier leaks | CONFIRMED-BY-READING |
| CC-14 | HIGH (process) | `oracle/0010/AC-STATUS.md` | Signed 9/9 six minutes after an uncommitted "DO NOT SIGN" review | FACT |
| CC-15 | MEDIUM | `StmTxn.java:133-144` | `identityHashCode` lock order is not total → commit deadlock | CONFIRMED-BY-READING |
| CC-16 | MEDIUM | `TVar.java:56-66` | `snapshot()` re-check is not a loop: torn (version,value) survives validation | CONFIRMED-BY-READING |
| CC-17 | MEDIUM | `Stm.java:96-137` | `orElse` is not composable and drops the abandoned branch's read set | CONFIRMED-BY-READING |
| CC-18 | MEDIUM | `Stm.java:28-44` | A non-`RetrySignal` exception escapes `atomically` as a Java throwable; no zombie-txn re-validation | CONFIRMED-BY-READING |
| CC-19 | LOW | `SparkPool.java:33-88` | Spark counters and `pending*` outside the deque locks; sparks never evaluated | CONFIRMED-BY-READING |
| CC-20 | LOW | tests | Tautological / self-satisfying assertions cited as AC evidence | FACT |

### CC-1 — CRITICAL — `putMVar` to a blocked taker duplicates the value

`jvm/rts/src/ghcjvm/rts/MVar.java:43-56` and `:141-152`:

```java
  public int put(Fiber f) {
    Object v = f.r[1];
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = v;
      trace.add("mvar-put");
      wakeOne(takeQ, v);
      wakeAll(readQ, v);
      return Abi.CONTINUE;
    }
```
```java
  private void wakeOne(ArrayDeque<Fiber> q, Object v) {
    Fiber w = q.pollFirst();
    if (w == null) { return; }
    w.blockedOn = null;
    w.r[0] = v;
```

`wakeOne` delivers `v` into the woken taker's result register but nothing
returns the MVar to `EMPTY`. GHC's `putMVar` on an MVar with blocked takers
hands the value to the first taker and leaves the MVar **empty**.

Interleaving (single-threaded, no race needed):
T1 `take` on an empty MVar → `BLOCK`, queued. T2 `put "V"` → CAS EMPTY→FULL,
`value="V"`, `wakeOne` sets `T1.r[0]="V"`. T3 `take` → CAS FULL→EMPTY succeeds
→ `T3.r[0]="V"`. Two threads received one `putMVar`.

Observed (reproducer R1, `java ghcjvm.rts.Repro`):

```
R1 take1=3 put=0 take2=0
R1 taker.r[0]=V second.r[0]=V
R1 VERDICT duplicated value = true
```

`tryPut` (`:98-110`) has the identical shape.

**Fix.** `put`/`tryPut`: if `takeQ` is non-empty, hand the value over and do
*not* set FULL (or CAS back to EMPTY before returning); serve `readQ` first,
then the single taker, in one queue as GHC does.
**Tests.** (−) `put` with one blocked taker then `tryTake` must report empty;
(+) `put` with no waiters leaves the MVar full; boundary: `put` with blocked
readers *and* a taker — every reader sees the value, exactly one taker consumes
it, the MVar ends empty.

### CC-2 — CRITICAL — async delivery leaves the fiber in the MVar waiter queue

`jvm/rts/src/ghcjvm/rts/Fiber.java:346-364`:

```java
  void clearBlockForAsync() {
    Object block = blockedOn;
    if (block instanceof Thunk thunk) {
      thunk.dropWaiterForAsync(this);
    } else if (block instanceof TVar) {
      Stm.cancel(this);
    } else if (block instanceof NioWait.Registration reg) {
      ...
    } else if (block instanceof TimerService.Handle h) {
      h.cancelSelf();
    } else {
      Stm.cancel(this);
    }
    if (blockedOn == block) {
      blockedOn = null;
    }
  }
```

There is **no `MVar` arm**. A fiber blocked in `takeMVar`/`putMVar`/`readMVar`
falls into the `else` branch, which cancels STM watches it does not have.
`MVar.cancel` exists (`MVar.java:126-135`) and is called from nowhere but
`SchedCheck.cancel`.

Interleaving: T1 `take` on an empty MVar → queued, `blockedOn = mvar`.
T2 `throwTo T1 e` → `AsyncHarness.tryDeliver` → `clearBlockForAsync` → nulls
`blockedOn`, leaves T1 in `takeQ`. T1 begins unwinding. T3 `put "X"` →
`wakeOne` pops T1, writes `T1.r[0]="X"`, readies it. The value is consumed by a
dying thread and lost; T1's register bank is clobbered mid-unwind.

Observed (R2):

```
R2 blocked=true waiters=1 blockedOn=true
R2 after async clear: blockedOn=null waiters=1
R2 interrupted fiber still woken with a value: r[0]=X trace=[mvar-block-take, mvar-put, mvar-wake]
R2 VERDICT stale waiter woken = true
```

This is the literal negation of Goal 0009 AC4 ("No waiter remains registered
after cancellation/async exception/target exit"), which is recorded PASS.

**Fix.** Add `else if (block instanceof MVar m) { m.cancel(this); }`; better,
make every wait structure implement one `cancel(Fiber, token)` interface so a
new structure cannot be forgotten (the `else → Stm.cancel` default is what hid
this).
**Tests.** (−) blocked-in-`takeMVar` + `throwTo` ⇒ `waiters()==0` and a later
`put` leaves the MVar full; (+) the same without `throwTo` still wakes;
matrix over take/put/read and over mask states.

### CC-3 — CRITICAL — `throwTo` acks "delivered" but the target never unwinds

`jvm/rts/src/ghcjvm/rts/Scheduler.java:164-175`:

```java
    if (AsyncHarness.deliverable(target)) {
      boolean wasBlocked = target.blockedOn != null;
      int st = async.tryDeliver(target, "throwto");
      if (st == Abi.RAISE) {
        // H4: a fiber blocked on STM/NIO/timer must re-enter the run queue to
        // unwind; clearBlockForAsync already ran inside tryDeliver.
        if (wasBlocked || target.blockedOn == null) {
          ready(target);
        }
        trace.add("throwto-ack " + sender.id + " delivered");
        return "delivered";
      }
    }
```

`Abi.RAISE` is the *only* value that drives unwinding (`Dispatcher.run` enters
its `RAISE` arm), and it is discarded here. `step()` later calls
`Dispatcher.run(f)`, which always starts at `status = Abi.CONTINUE`
(`Dispatcher.java:127`) and runs the target's next block. `f.raised` stays set
and `deliveringAsync` stays `true`, so a later *synchronous* raise in that
fiber is misrouted into `AsyncUnwind.run`.

Observed (R3):

```
R3 ack=delivered raised=true deliveringAsync=true
R3 dispatcher status=8 body ran 1 time(s), raised still=true
R3 VERDICT exception acked as delivered but body ran normally = true
```

(`8` is `Abi.DONE`.) Independently found as `[SCHED-NEW-C1]` in the uncommitted
2026-09-21 review; unfixed at HEAD.

**Fix.** Deliver by arming the target (`raised`, `deliveringAsync`, pending
queue) and let the *dispatcher's* next safe-point poll raise it; the ack must
be "delivered" only after the target has actually begun unwinding, which for a
synchronous `throwTo` means the sender stays blocked until the target's
acknowledgement, per GHC.
**Tests.** (−) `throwTo` an unmasked target, then `step()`: the target's body
must not run and its handler must see the exception; (+) masked target holds
the request; deterministic-scheduler trace assertion on the event order
`enqueue, run, deliver, unwind, throwto-ack`.

### CC-4 — HIGH — `ackThrowers` is an empty loop; blocked senders are stranded

`jvm/rts/src/ghcjvm/rts/Scheduler.java:177-188`:

```java
    sender.blockedOn = target;
    trace.add("throwto-block " + sender.id + " target=" + target.id);
    return "blocked";
  }

  /** Release senders blocked on {@code target} once it has died. */
  public void ackThrowers(Fiber target, String ack) {
    for (Capability c : caps) {
      // Senders are not on a run queue while blocked.
    }
    trace.add("throwto-release " + target.id + " " + ack);
  }
```

The loop body is a comment. Nothing anywhere clears `sender.blockedOn` or
re-queues the sender.

Observed (R13, target masked uninterruptible so the sender blocks):

```
R13 ack=blocked sender.blockedOn==target: true
R13 after the target ran to completion: sender.blockedOn==target: true on runq=false
```

The sender is off every run queue with `blockedOn` still pointing at a dead
fiber — a permanently blocked Haskell thread. GHC AC3 requires the sender to be
released on delivery *or* target death.

**Fix.** Keep a per-target sender list (or scan `pending` owners); on delivery
and on `DONE`/`FAULT`, clear `blockedOn` and `ready()` each sender.
**Tests.** (−) uninterruptible-masked target that then exits ⇒ sender runnable
again; (+) target unmasks ⇒ sender released at delivery; boundary: two senders
to one target, both released, FIFO order recorded.

### CC-5 — HIGH — black-hole publish/revert never re-queues the waiter

`jvm/rts/src/ghcjvm/rts/Thunk.java:93-105`:

```java
  public void publish(Object value) {
    payload = value;
    STATE.setRelease(this, INDIRECTION);
    @SuppressWarnings("unchecked")
    List<Fiber> ws = (List<Fiber>) WAITERS.getAndSet(this, null);
    if (ws != null) {
      for (Fiber w : ws) {
        w.blockedOn = null;
        w.r[0] = this;
      }
    }
```

Every other wake path in the tree calls `f.scheduler.ready(f)`
(`MVar.wakeOne`, `TVar.wakeDeferred`, `TimerService.fireDue`, `NioWait.poll`).
`Thunk.publish` and `revertBlackhole` (`:172-184`) do not. `Scheduler.step`
drops a fiber that returned `Abi.BLOCK` from the run queue
(`Scheduler.java:128-129`), so once black-hole blocking meets the scheduler the
waiter is lost.

Interleaving: T1 enters a claimed thunk → `parkWaiter` → `BLOCK`; the scheduler
traces `block` and does not re-queue. T2 finishes the thunk → `publish` →
`T1.blockedOn = null` and nothing else. T1 is on no queue and is never run.

Observed (R5): `R5 VERDICT black-hole waiter never rescheduled = true`.

**Fix.** Ready every drained waiter, guarded like the other paths
(`if (w.scheduler != null) w.scheduler.ready(w)`), and re-point `w.next` at the
re-entry block. Note the deeper issue: a waiter resumes by re-running its whole
entering block (no resume frame), so any effect before the `ENTER` replays.
**Tests.** (−) scheduler + two fibers + one thunk: after publish the waiter must
appear on a run queue and observe the value; (+) revert-on-owner-death wakes the
waiter to retry; L3 litmus extended to run under a `Scheduler` rather than a
bare `Dispatcher`.

### CC-6 — HIGH — `throwTo` to a finished fiber re-queues it → `ArrayIndexOutOfBoundsException`

`jvm/rts/src/ghcjvm/rts/Scheduler.java:190-192`:

```java
  private static boolean targetDone(Fiber f) {
    return f.faultMessage() != null;
  }
```

A cleanly finished fiber has no fault message, so `targetDone` is false, the
request is enqueued on a dead fiber, `tryDeliver` succeeds, and `ready(target)`
puts it back on the run queue. `Stop.run` then pops an already-empty stack
(`Stop.java:20-24` — `f.popR()` → `rs[--rsp]` with `rsp == 0`).

Observed (R9):

```
R9 after first step trace=[spawn 1 cap=0, spawn 2 cap=0, run 1 cap=0, done 1, throwto-release 1 dead]
R9 ack=delivered runnable=2
R9 VERDICT crash re-running a finished fiber: java.lang.ArrayIndexOutOfBoundsException: Index -1 out of bounds for length 1024
```

GHC: `throwTo` to a finished thread returns immediately and delivers nothing.

**Fix.** Give `Fiber` an explicit terminal state set by the scheduler on
`DONE`/`FAULT`; `throwTo` to a terminal fiber returns `"dead"` without
enqueueing, and `ready()` refuses terminal fibers.
**Tests.** (−) run a fiber to DONE, `throwTo` it, `step()` twice — no exception,
ack `"dead"`, run queue unchanged; (+) `throwTo` a live fiber still delivers.

### CC-7 — HIGH — a fiber parked on `retry` stays runnable and is run to completion

`Scheduler.java:107-124` pops from the run queue and, when
`Stm.resumeIfPending` declines, falls through to the dispatcher:

```java
      StmTxn.Outcome resumed = Stm.resumeIfPending(f);
      if (resumed == StmTxn.Outcome.RETRY) { ... }
      ...
      f.next = f.next == null ? Stop.frame(0, 0) : f.next;
      int st = Dispatcher.run(f);
```

and `Stm.java:56-58`:

```java
    if (fiber.blockedOn != null) {
      return null; // still parked
    }
```

Parking never removes the fiber from `Capability.runq` (`Scheduler.newFiber`
put it there; `StmTxn.parkUnderLocks` only registers watches).

Observed (R6):

```
R6 parked blockedOn=true but still on the run queue = true
R6 step() ran the parked fiber: stepped=true trace=[spawn 1 cap=0, run 1 cap=0, done 1, ...]
R6 blockedOn after step = true fault=null
```

So `retry` does not block the thread: the fiber reaches `done` with its STM
watches still armed. A later commit then wakes it and re-runs the transaction
body post mortem. `Stm.atomically` is also reachable with the fiber's own
`blockedOn` still set, which is how the review's crash tail reopens.

**Fix.** Parking must dequeue: `scheduler.block(fiber, resource)` removing it
from `runq`; `ready()` is the only re-entry. Equivalently make `step()` skip and
*not* re-queue any fiber with `blockedOn != null`, and assert it is unreachable.
**Tests.** (−) park on `retry`, then `runUntilIdle()` — the fiber must never
trace `run`/`done`; (+) after a conflicting commit it traces `stm-wake`,
`stm-resume`, `stm-commit`.

### CC-8 — MEDIUM — `takeMVar`'s refill from a blocked putter skips `readQ`

`MVar.java:58-84`:

```java
      Fiber putter = putQ.pollFirst();
      if (putter != null) {
        putter.blockedOn = null;
        Object pv = putter.r[1];
        if (STATE.compareAndSet(this, EMPTY, FULL)) {
          value = pv;
          trace.add("mvar-put");
        }
```

The MVar becomes FULL without `wakeAll(readQ, pv)`. Single-threaded this is
unreachable (a reader only enqueues while EMPTY, and `put`/`tryPut` always drain
`readQ`), so it is a latent lost wakeup that appears the moment two carriers
exist: T1 `take` CASes FULL→EMPTY; T2 `read` observes EMPTY and enqueues on
`readQ`; T1 CASes EMPTY→FULL from the blocked putter; T2 waits forever.
Confirmed by reading; not reachable in the current single-thread harness.

**Fix.** Drain `readQ` on every transition into FULL — one private
`fill(Object)` helper used by `put`, `tryPut` and the refill path.
**Tests.** deterministic two-carrier test with an injected step point between
the two CASes; adjacent positive: reader blocked while empty is woken by an
ordinary `put`.

### CC-9 — HIGH — a `catch` handler runs unmasked (GHC masks it)

`CatchFrame.java:35-46`:

```java
  @Override
  public int unwind(Fiber f) {
    f.popR();
    Info handler = (Info) f.popR();
    f.mask = (int) f.popW();
    f.r[0] = f.raised;
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    f.next = handler;
    return Abi.CONTINUE;
  }
```

The saved mask is restored verbatim. GHC's `stg_raisezh` raises the mask before
running the handler (`if (!(flags & TSO_BLOCKEX)) flags |= TSO_BLOCKEX |
TSO_INTERRUPTIBLE`), so a handler entered from an unmasked context runs
masked-interruptible. Here `skipAsyncPoll` suppresses exactly **one** poll, so
the second pending async exception is delivered at the handler's *next* safe
point.

Observed (R10 — two `throwTo`s, a handler with three safe points):

```
R10 status=9 handler entered=true mask inside handler=0 exception seen=[first]
R10 events=[enqueue #1 …, enqueue #2 …, deliver #1 … at block mask=0, deliver #2 … at block mask=0, death pending=0]
R10 VERDICT handler ran unmasked (GHC masks it) = true
```

(`9` is `Abi.FAULT`: the second delivery unwound past the now-popped catch frame
and died.) The consequence in real Haskell is that `bracket`/`finally` cleanup
handlers can be interrupted, which `Control.Exception` guarantees they are not.

**Fix.** In `CatchFrame.unwind`, set
`f.mask = saved == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : saved` and push a
`MaskFrame(saved)` under the handler so the restore is on the explicit stack;
then `skipAsyncPoll` becomes unnecessary.
**Tests.** (−) two queued async exceptions, handler with ≥2 safe points ⇒ only
the first is seen, the second is delivered after the handler returns; (+)
handler that explicitly unmasks does receive it; matrix over the three mask
states at the `catch`.

### CC-10 — HIGH — NIO wakes one waiter per poll after draining every byte

`NioWait.java:128-161` (abridged, verbatim):

```java
        if (!key.isValid() || !key.isReadable()) { continue; }
        drainSource();
        // Wake one unsettled waiter per signal byte batch (token discipline, M6).
        Registration chosen = null;
        synchronized (regs) {
          for (Registration reg : regs) {
            if (!reg.settled) { chosen = reg; break; }
          }
        }
```

`drainSource()` (`:168-173`) reads until the pipe is empty and discards the
count; then exactly one registration is woken and `poll` returns 1. The
selector will not fire again, because the readiness that would have woken the
other waiters was consumed.

Interleaving: F1 and F2 both `waitReadable`. Two `signal()`s. `poll()` #1 drains
both bytes, wakes F1. `poll()` #2 and #3 see `selectNow() == 0`. F2 is blocked
forever.

Observed (R7):

```
R7 polls=1,0,0 a.blockedOn=false b.blockedOn=true
R7 VERDICT second waiter permanently stranded = true
```

`signal()`'s full-buffer path (`:100-111`) also drains the source, i.e. eats
other waiters' wakeup bytes.

**Fix.** Wake as many registrations as bytes drained (or model readiness
level-triggered: re-arm interest and wake all waiters whose descriptor is
ready). The single hard-wired `Pipe` is a fixture, not a device abstraction —
the real fix is a per-channel registration map.
**Tests.** (−) 2 waiters + 2 signals ⇒ both woken; (+) 1 waiter + 1 signal;
boundary: signal before wait, signal after cancel, close during poll.

### CC-11 — MEDIUM — `close`/`shutdown` strand waiters silently

`NioWait.java:215-227` and `TimerService.java:149-162` both clear `blockedOn`
without readying the fiber or recording a wait edge:

```java
    synchronized (regs) {
      for (Registration reg : regs) {
        if (!reg.settled) {
          reg.edge.tryCancel();
          reg.settled = true;
          if (reg.fiber.blockedOn == reg) { reg.fiber.blockedOn = null; }
        }
      }
```

`cancel()` (`:179-191`) *does* ready the fiber, so the asymmetry is a bug, not a
policy. A fiber whose channel is closed is left off every run queue with no
exception — GHC raises on the blocked thread. Goal 0012 also loses the edge, so
the fiber is invisible to deadlock classification.

**Fix.** Ready each stranded waiter with a pending "resource closed" async
exception, or leave the edge CANCELLED and hand the fiber to the scheduler.
**Tests.** (−) wait, then `close()` ⇒ the fiber is runnable and observes an
exception; (+) wait, `signal`, `poll` unaffected.

### CC-12 — HIGH — the whole area is unsafe the moment a second thread exists

`Fiber` declares **no** `volatile`/`VarHandle` field: `mask`, `blockedOn`,
`raised`, `deliveringAsync`, `capId`, `stmWatchTokens`, `stmResumeBody` and the
`ArrayDeque<AsyncReq> pending` are plain (`Fiber.java:44-113`). ADR 0013 §1
confines all of it to the `Dispatcher.run` thread and says cross-thread use "requires
re-derivation under INV-RTS-004 and an ADR". No such ADR exists (the series ends
at 0013) yet Goals 0009/0010 added cross-thread-shaped APIs.

Concretely:

* `Capability.runq` is a bare `ArrayDeque`; `Scheduler.ready` is called from
  `TVar.wakeDeferred` **while holding every commit lock**, from
  `TimerService.fireDue`, from `NioWait.poll` and from `MVar.wakeOne`.
  Any of those on a non-scheduler thread corrupts the deque.
* `MVar.takeQ/putQ/readQ`, `TVar.edges`, `NioWait.regs`/`sourceKey`,
  `SparkPool` counters and every `List<String> trace` are mutated without a
  common lock.
* `AsyncReq.markDelivered` (`AsyncReq.java:31-37`) is a plain check-then-set.
* **Payload published after state.** `MVar.put` CASes `EMPTY→FULL` and *then*
  writes `value`; `take` CASes `FULL→EMPTY` and then reads `value`. This is the
  exact inversion of the rule ADR 0013 §3 states for thunks ("payload plain;
  state `setRelease`") and that `Thunk.plantPublishStateBeforePayload` exists to
  plant as a *failure*.

Observed (R11, 200 000 rounds, one putter thread vs. one `tryTake` thread):

```
R11 successful takes that observed a null payload: 2979 / 200000
R11 VERDICT state-before-payload race observed = true
```

1.5 % of successful `takeMVar`s returned `null` instead of the value. This is
the MVar analogue of litmus L1, which the project already knows how to forbid.

**Fix.** Either (a) state the single-carrier confinement as an enforced
contract (assert the owning thread in `Scheduler.ready`, `MVar.*`, `Stm.*`) and
delete the CAS theatre, or (b) do the INV-RTS-004 derivation properly: write
`value` before the state CAS in `put`, read it under the same acquire in `take`,
make the waiter queues thread-safe, and add an MVar litmus with a planted
failure (mirroring L1) plus a TVar one.
**Tests.** MVar L-series litmus with plants; a `-Xcomp`/multi-thread stress that
asserts no `null` payload and no duplicated value across N rounds.

### CC-13 — MEDIUM — bound-carrier timeout path throws and leaks the thread

`BoundThread.java:72-81`:

```java
    if (!done.await(30, TimeUnit.SECONDS)) {
      // Do not use Java thread interruption (Goal 0008). Detach as daemon so
      // tests can end without treating host interruption as Haskell delivery.
      t.setDaemon(true);
      throw new IllegalStateException("bound thread timed out");
    }
```

`Thread.setDaemon` on a started thread throws `IllegalThreadStateException`
(javadoc: "throws IllegalThreadStateException if this thread is alive"), and the
carrier is alive by construction on this path. The declared non-daemon-leak
mitigation cannot run; the AC7/AC6 leak census never exercises it. Independently
reported as `[SCHED-NEW-H2]`; unfixed.

**Fix.** Create the thread as a daemon from the start (or via a factory) and
track liveness explicitly; never mutate daemon status after `start()`.
**Tests.** (−) a bound action that outlives the timeout ⇒ `runBound` reports the
timeout and the JVM still exits; (+) normal completion joins cleanly.

### CC-14 — HIGH (process) — Goal 0010 signed against a live "DO NOT SIGN"

`oracle/0010/evidence/2026-09-21-adversarial-review-remediation/REVIEW.md`
(untracked; mtime 2026-09-21 11:39:21) states:

> **DO NOT SIGN. The Goal 0010 gate must remain open.** … **Tally: 2 new
> CRITICAL, 9 new HIGH, 15 MEDIUM, 9 LOW.** … The gate is green because none of
> the new defect paths has a test.

Timeline (FACT, `git log`/`stat`): last RTS source commit `061265f0` 10:33:38 →
hash refresh `7f2b46c4` 10:45:30 → REVIEW.md written 11:39–11:43 → completion
commit `9060cffe` "Complete Goal 0010 after adversarial remediation re-sign"
11:49:26 → Goal 0011 activated 11:51:31. No source file changed between the
review and the signature. `oracle/0010/AC-STATUS.md` cites only the *previous*
(2026-09-20) review and records AC9 "No unresolved CRITICAL/HIGH — **PASS**".
I independently reproduced its two CRITICALs (CC-3, CC-6/CC-7 tail) and three
HIGHs at HEAD, so the findings were real and remain live.

This is an INV-TEST-002/AGENTS.md §7 failure of record, and it is the finding
with the widest blast radius: the same procedure signed 0008 and 0009.

**Fix.** Commit the review as evidence, reopen Goal 0010, correct AC9, and
re-derive AC1–AC8 against tests that fail on the parent.

### CC-15 — MEDIUM — STM commit lock order is not total

`StmTxn.java:133-144`:

```java
    List<TVar> order = new ArrayList<>(set.keySet());
    order.sort(Comparator.comparingInt(System::identityHashCode));
    return order;
```

`System.identityHashCode` is a 31-bit value with no uniqueness guarantee, and
`List.sort` leaves equal keys in `IdentityHashMap` iteration order, which varies
per map. Two transactions over the same colliding pair can therefore lock in
opposite orders — `lockRec` holds Java monitors recursively with no timeout, so
that is an undetectable, unbreakable deadlock of two capabilities. With ~64 k
live TVars a collision is more likely than not.

**Fix.** Give each `TVar` a monotonically increasing `final long id` from an
`AtomicLong` and sort on it.
**Tests.** unit test that two TVars with a forced identical comparator key are
still ordered identically from both sides; deterministic two-carrier commit test.

### CC-16 — MEDIUM — `TVar.snapshot()` admits a torn (version, value)

`TVar.java:56-66`:

```java
  public Snapshot snapshot() {
    Object val = VALUE.getAcquire(this);
    long ver = (long) VERSION.getAcquire(this);
    Object val2 = VALUE.getAcquire(this);
    if (val != val2) {
      val = VALUE.getAcquire(this);
      ver = (long) VERSION.getAcquire(this);
    }
    return new Snapshot(ver, val);
  }
```

The retry is one shot and its two reads are unverified. Interleaving: reader
reads `val=B`; writer #2 commits `C` at version 3; reader reads `ver=3` →
`Snapshot(3, B)`. Commit-time validation compares versions only
(`StmTxn.lockRec:107-111`), so the transaction commits on a value it never
saw — a lost update invisible to conflict detection. Reported as `[STM-N1]`;
unfixed. Correct shape is read-version / read-value / re-read-version, looping
until stable.

**Tests.** Two writer threads plus one reader asserting
`snapshot.version == observedVersionOf(snapshot.value)`; plant the current code
as the failing control (the project's own litmus-plant convention).

### CC-17 — MEDIUM — `orElse` is not composable and drops the abandoned read set

`Stm.java:96-137` creates its own top-level `StmTxn outer` and commits it
(`finishMerged` → `outer.finish(fiber, false)`), so `orElse` cannot appear
inside an enclosing `atomically`; `StmTxn.beginOrElse()` children also start
with empty read/write maps and therefore cannot see the parent's writes. When
the left branch retries and the right commits, only `outer.mergeChild(rTxn)`
runs — the left branch's reads are discarded, while the both-retry path *does*
merge them (`:124-126`). GHC keeps the abandoned alternative's read set for
validation; the inconsistency between the two paths here is itself evidence of
an unconsidered case. **PLAUSIBLE** on the precise GHC rule; **CONFIRMED** on
the non-composability and the internal inconsistency.

**Tests.** `orElse` nested inside a transaction that also writes; left branch
reads a TVar that a concurrent commit changes before the outer commit ⇒ must
abort.

### CC-18 — MEDIUM — exceptions inside `atomically` are Java exceptions, not rollback

`Stm.java:28-44` catches only `RetrySignal`. Anything else propagates out of
`atomically` as a host `RuntimeException`, bypassing `Fiber.raised`, the catch
frames and the unwinder. GHC additionally *validates* when a transaction raises
and re-runs it if the read set is inconsistent (a "zombie" transaction that
computed an exception from a torn view must not propagate it). Neither behaviour
exists here. Related: `atomicallyValue`'s retry branch and `orElse`'s both-retry
branch skip `clearResume(fiber)` when the outcome is `ABORTED`, so a stale
`stmResumeBody` from an earlier park can be re-run by `Scheduler.step`.

**Tests.** (−) transaction that raises after writing ⇒ no TVar changed, the
exception is an `HsException` reaching the enclosing catch frame; (+) commit
path unaffected; boundary: raise after a read that another commit invalidated ⇒
re-run, not propagate.

### CC-19 — LOW — sparks are accounting only

`SparkPool.java` never inspects the sparked object (`public final Object thunk`)
and never evaluates it; `alreadyEvaluated` is a caller-supplied boolean, so
"at-most-once evaluation" (AC4) is asserted by the test, not enforced by the
code. `created/converted/fizzled/stolen` are plain `int`s incremented outside
the per-deque monitors, and `pending`/`pendingAll` read `size()` unlocked.

**Fix.** Type the payload as `Thunk`, decide fizzle from `stateAcquire()`,
convert by handing the thunk to a real fiber, and make the counters atomic.

### CC-20 — LOW — assertions that cannot fail

* `StmCheck.java:499`:
  `check("edge-bound-park-kind-exists", WaitEdge.Kind.BOUND_PARK != null, "")` —
  an enum constant, cited as AC8 evidence.
* `StmCheck.java:367`:
  `check("timer-cancel-ready", s.caps.get(0).runq.contains(g) || g.blockedOn == null, "")`
  — the second disjunct holds even if `TimerService.cancel`'s `ready()` call is
  deleted.
* `StmCheck.java:252`: `s.caps.get(0).runnable() >= before` (monotone).
* `StmCheck.java:325`: "at-most-once" tested only by draining an empty deque.
* `SchedCheck.throwTos` sets `target.blockedOn = new Object()`, so the
  `MVar`/`NioWait`/`TimerService` arms of `clearBlockForAsync` are never taken —
  which is how CC-2 survived.
* `StmCheck.timersReal` synchronises with `Thread.sleep(5)` in a 200 ms budget
  (AC5 asks for "no timing-sensitive flakiness").

---

## (c) Test-coverage gaps

1. **No path from Haskell.** No primop emission, so no end-to-end concurrency
   test can exist today. Every AC in 0008–0010 is evidenced by Java harness
   calls.
2. **No differential testing.** Goal 0008's own deliverable list asks for a
   "differential corpus for `throwTo`-relevant outcomes"; there is none, and no
   native-GHC async/MVar/STM oracle capture exists under `oracle/0008..0010`.
3. **No concurrency in the concurrency tests.** One thread in `SchedCheck`, one
   in `StmCheck` (plus the `BoundThread` carrier). The only multi-threaded test
   in the tree is `LitmusCheck.l3` (thunk waiters, Goal 0006).
4. **No test steps a fiber after `throwTo`** — the whole delivery half of AC3 is
   asserted by comparing ack strings.
5. **No test blocks a fiber on an MVar and then interrupts it** (CC-2), and none
   blocks on a black hole under a `Scheduler` (CC-5).
6. **No test ever leaves a fiber parked and runs the scheduler to idle** — that
   is a one-line probe that finds CC-7.
7. **The STM "reference model" is not independent**: `tests/goal0010/stm_model.py`
   mirrors the Java structure and trace vocabulary, agrees on two commit-only
   scripts, and (per `[EV-F4]`) was edited by the implementation commit to match
   the RTS. No abort/retry/wake/cancel script is compared. This is an
   INV-TEST-001 problem, not just a coverage problem.
8. **No litmus for any Goal 0009/0010 structure.** ADR 0013's L1–L6 with planted
   failures exist only for thunks/CAFs; MVar (CC-12), TVar (CC-16) and the
   wait-edge state machine have none.
9. **Leak/shutdown coverage is a non-daemon thread count** taken in the same JVM
   that never started a carrier.
10. **Case counts are the gate.** Both drivers assert `len(ok lines) >= N`;
    nothing asserts *which* behaviours were covered, so 150/199 cases coexist
    with the defects above.

---

## (d) Parallelisable hardening, and the freeze it needs

Independent enough to be worked by separate agents, in dependency order:

| Slice | Files owned | Depends on |
|---|---|---|
| **S1 — scheduler core & fiber lifecycle** (CC-3, CC-4, CC-6, CC-7) | `Scheduler.java`, `Capability.java`, terminal/blocked state on `Fiber` | must land **first**; everything else calls `ready`/`block` |
| **S2 — MVar** (CC-1, CC-2, CC-8, MVar half of CC-12) | `MVar.java`, MVar arm of `Fiber.clearBlockForAsync`, new `MVarCheck`/litmus | S1 interface freeze |
| **S3 — STM** (CC-15, CC-16, CC-17, CC-18) | `Stm.java`, `StmTxn.java`, `TVar.java`, a genuinely independent model | S1; must not touch `Fiber` |
| **S4 — wait structures & I/O** (CC-10, CC-11, CC-13) | `NioWait.java`, `TimerService.java`, `BoundThread.java`, `WaitEdge.java` | S1 |
| **S5 — async/mask semantics** (CC-9, CC-5 resume shape) | `CatchFrame.java`, `MaskFrame.java`, `AsyncUnwind.java`, `Thunk` wake | S1; overlaps `Fiber` — serialise with S2 |
| **S6 — read-only oracle** | native-GHC differential captures for MVar/async/STM under `oracle/` | none; start immediately |

Required interface freeze before any of S2–S5 starts (coordinator-owned):

1. **`Fiber` is coordinator-owned.** S2/S5 both need fields on it; a single
   governor commit must add the blocked/terminal state and the cancel hook
   before the slices fork.
2. **One `Waitable` contract** — `boolean cancel(Fiber, long token)` plus
   `WaitEdge edge(Fiber)` — implemented by `MVar`, `TVar`, `TimerService.Handle`,
   `NioWait.Registration`, `Thunk`. `Fiber.clearBlockForAsync` then dispatches on
   the interface and its `else` branch becomes a fault. This single change
   forecloses the CC-2 defect class.
3. **`Scheduler.ready` / `Scheduler.block` are the only queue mutators**, with a
   documented threading rule (owning-carrier assert or a concurrent queue). Pick
   one under INV-RTS-004 with an ADR; today the code straddles both.
4. **Event vocabulary frozen** (interface maps §3/§4 already list it) so slices
   cannot silently change traces the model compares against.
5. **The STM reference model becomes protected and coordinator-owned**, and no
   implementation slice may edit it (INV-TEST-001).

---

## (e) Open questions

1. Was the 2026-09-21 "DO NOT SIGN" review seen before `9060cffe`, or lost? The
   answer decides whether CC-14 is a process defect or a records defect — and
   whether the same happened at 0008/0009.
2. Is the intended regime one carrier or many? ADR 0004 says capabilities are
   platform threads; the 0009 completion record says "round-robin on one caller
   thread". Until that is settled, half the code (CAS, monitors, VarHandles) is
   either dead weight or dangerously incomplete. This needs the ADR that
   ADR 0013 §1 already demands.
3. Does GHC retain the read set of an `orElse` branch that retried when the other
   branch commits? (CC-17; I could not verify against the pinned GHC source
   here, so the finding is split into a confirmed and a plausible half.)
4. Should black-hole waiters resume by re-running the entering block? Today they
   must (no resume frame), which replays any effect between block entry and
   `ENTER`. That interacts with Goal 0008's non-replay claim.
5. `Scheduler.handshake()` only inspects fibers **on run queues** — a blocked or
   currently-running fiber with `inAccelerator` set is invisible. Is the AC6
   "publishes all current fibers" claim meant to cover those?
6. `pollIngress` runs only inside `step()`, and `runUntilIdle` exits when the run
   queues are empty: a program whose only pending work is a timer goes idle and
   never fires it. Is that intended pending Goal 0012?

---

## Appendix — reproducers

Compiled with `javac -cp .build/jvm/rts` and run with `timeout 180 java`; sources
under this scratch directory (`src/ghcjvm/rts/Repro*.java`), nothing written into
the repository. Note: another agent's run overwrote `Repro.java` in the shared
scratch directory after my run; the outputs quoted above are from my execution
and are reproducible from the interleavings described in each finding.

| ID | Finding | Result |
|---|---|---|
| R1 | CC-1 | `taker.r[0]=V second.r[0]=V` — duplicated |
| R2 | CC-2 | `after async clear: blockedOn=null waiters=1`; later put woke it |
| R3 | CC-3 | `ack=delivered … body ran 1 time(s), raised still=true` |
| R5 | CC-5 | `back on a run queue = false` |
| R6 | CC-7 | parked fiber ran to `done` with `blockedOn` set |
| R7 | CC-10 | `polls=1,0,0`, second waiter stranded |
| R9 | CC-6 | `ArrayIndexOutOfBoundsException: Index -1` |
| R10 | CC-9 | `mask inside handler=0`, second exception delivered into the handler |
| R11 | CC-12 | 2979/200000 successful takes returned `null` |
| R13 | CC-4 | `sender.blockedOn==target: true` after the target died |
