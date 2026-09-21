<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2-r2 independent adversarial review — `agent/grok/w1.2-ownership-r2` @ `c9bb75b3`

Reviewer: fresh read-only adversarial reviewer (PREFIX `O2R`). Tip reviewed:
`c9bb75b3da2f8375580eadc1f8948765a07c9da8` — the tip named in the task; it had not
moved when the review started or finished (`git rev-parse HEAD` = `c9bb75b3…`).
Base `70e78f5f`. One commit.

No repository tree or worktree was modified. All execution is from
`git archive c9bb75b3 | tar -x` into the scratch dir, built with
`javac --release 25 -Xlint:all -Werror` (JDK Temurin 25.0.3 from `nix develop`).
Build of `jvm/rts/src` and `jvm/rts/test` is clean: **zero warnings, zero errors**.

---

## VERDICT: DO-NOT-INTEGRATE

The branch is a large, real, and in several respects *correct* step forward: the wake
funnel exists and is used, the single lock now covers inbox **and** run queue, the
owner-only drain is real, and three mutations (drain in `step`, safe-point drain,
stale-token check) each turn the gate red — I reproduced all three. That is more than
the DNI tip had.

It is nevertheless not integrable, because it introduces two defects that did not
exist on `70e78f5f` and leaves the O2-2 blocker open:

| Blocker | Verdict item | State at `c9bb75b3` |
|---|---|---|
| **O2R-1** wake credit makes a blocking `MVar` op return `CONTINUE` with no value and no block | O2-5 "lost wakeups" | **new defect**, VERIFIED-BY-EXECUTION |
| **O2R-5** `NioWait.close()` / `TimerService.shutdown()` strand a fiber in `BLOCKED` forever | O2-1 "no non-owner `blockedOn` clear" | **regression vs base**, VERIFIED-BY-EXECUTION |
| **O2R-3** shared `trace` still not thread-safe; `MVar`'s own queues half-guarded | O2-2 (explicit: "trace list thread-safe or per-capability") | **not fixed**, VERIFIED-BY-EXECUTION (null entries) |
| **O2R-4** `ready()` still public and un-owned; readying a parked fiber kills it | O2-1 / O2-2 | **not fixed**, VERIFIED-BY-EXECUTION |
| **O2R-10** the "real thread" probe never runs a capability | O2-2 real-thread probe | **not met**, VERIFIED-BY-EXECUTION |

Must precede integration: **O2R-1, O2R-3, O2R-4, O2R-5, O2R-10** (and **O2R-2**, which is
the same class of hole the stale-token check was built to close). The rest are
follow-ups that may land with the next slice.

**W1.3..W1.8 may not start.** After a fix they may rely on: the `Message` hierarchy;
`Scheduler.postToOwner` appending to the owner's inbox under `RtsLock.LOCK`;
`Capability.drainInbox()` applying/forwarding owner-side only; `step()` draining only
the capability it is about to run; `ready()` refusing `DONE`; and `Fiber.park` binding
`blockedOn`/`waitToken`/`BLOCKED` under the caller's guard. They must **not** rely on
wake credits, on the stale-token check firing, on `park` ever returning without
blocking, on per-fiber message order across a forward, or on `trace` content.

---

## Findings

### O2R-1 — CRITICAL — a wake credit makes the next blocking MVar operation return `CONTINUE` with no value and no block

`jvm/rts/src/ghcjvm/rts/Fiber.java:379-385` and `jvm/rts/src/ghcjvm/rts/MVar.java:173-181`:

```java
    // O2-5: consume a prior wake credit — stay RUNNING; caller returns CONTINUE.
    if (fiber.wakeCredits > 0) {
      fiber.wakeCredits--;
      return edge;
    }
```
```java
      trace.add(traceLine);
      if (f.state != FiberState.BLOCKED) {
        // Wake credit consumed inside park — not blocked.
        return Abi.CONTINUE;
      }
```

`Scheduler.applyWake` (`Scheduler.java:198-203`) grants a credit for **any** message
applied to a fiber that is not `BLOCKED` — including the throwTo-sender shape the
branch's own `applyWakeNoOpWhenNotBlocked` check enshrines, and including a duplicate
or stale wake. Credits are **fiber-global**: they are not tied to the blocker, the
token, or the wait kind. The next `park` on a completely unrelated resource consumes
one and does not block.

Failure scenario (executed): a fiber earns one credit, then does `takeMVar` on an
**empty** MVar.

```
=== O2R-A: wake credit poisons an unrelated MVar take ===
credits=1 state=RUNNING
take(empty MVar) status=CONTINUE
state=RUNNING blockedOn=null waiters=0
r[0] delivered by take = STALE-REGISTER
trace says: mvar-block-take
Dispatcher.run after credited take -> FAULT: ENTER of non-closure: null
```

`take` returns `CONTINUE` — which means to its caller "the value is in `r[0]`" — while
`r[0]` still holds the caller's previous register content, the fiber is not queued on
the MVar (`waiters=0`), and the trace line claims `mvar-block-take`. Driven through the
real `Dispatcher`, the same sequence faults. This is silent data corruption on the
happy path and a fault on the dispatcher path; the branch's own O2-5 checks assert the
mechanism is present and never assert what the producer does with it.

Confidence: VERIFIED-BY-EXECUTION.
Fix: a credit must be scoped to a (blocker, token) pair and consumed only by a park on
that same wait — or the lost-wakeup window must be closed by the lock alone (it already
is, for `MVar`: `parkOn` holds `RtsLock.LOCK` across link + state + token, and
`postToOwner` takes the same lock, so no wake can interleave). The simplest correct
change is to delete `wakeCredits` and keep the non-`BLOCKED` wake a pure no-op.
Tests: park-with-credit on resource B after a credit earned from resource A must still
`BLOCK`; `take` must never return `CONTINUE` without writing `r[0]`.

### O2R-2 — HIGH — `applyWake` never unlinks the fiber from its blocker, and MVar reads the token off the fiber, so a later put wakes the fiber out of an unrelated wait with the wrong value

`jvm/rts/src/ghcjvm/rts/Scheduler.java:190-218` clears `blockedOn`/`waitToken` and
enqueues, but never calls `Blocker#cancel` / unlinks the waiter from the resource queue.
`jvm/rts/src/ghcjvm/rts/MVar.java:204-208`:

```java
  /** Foreign wake: write result under lock, post; owner clears blockedOn. */
  private void postHandOff(Fiber w, Object v) {
    Object token = w.waitToken;
    if (token == null) {
      token = this;
    }
```

The token is read **off the fiber at wake time**, not stored with the queued waiter. So
after a fiber is woken out of MVar A but left in `A.takeQ`, a later `put(A)` builds the
message with the fiber's *current* token — the one for MVar B — and the owner accepts it.

Executed:

```
=== O2R-C: stale MVar wake accepted (token read from the fiber) ===
park on A: st=BLOCK A.waiters=1
after wake: state=READY A.waiters=1  <-- still linked into A.takeQ
park on B: st=BLOCK token(B)=true
after put(A): f.state=READY f.r[0]=VALUE-OF-A f.blockedOn=null onRunq=true B.waiters=1
A is FULL after handing the value to a taker: true  (GHC: EMPTY)
```

The fiber was waiting on **B**, is woken with **A**'s value in `r[0]`, is put on the run
queue, and is *still* linked into `B.takeQ` so B will wake it again later. This is exactly
the ABA the `waitToken` protocol exists to reject (`MessageWakeup` javadoc: "so the owner
can reject ABA wakes after a later park"); the check cannot fire because the producer
derives the token from the victim. `TVar.java:158`, `TimerService.java:150` and
`NioWait.java:194` do the same (`f.waitToken != null ? f.waitToken : …`).

(The last line — A stays `FULL` after handing its value to a blocked taker, so the value
exists twice — is **pre-existing** on `70e78f5f`, not introduced here. It is noted because
W1.1-r2's manifest lists "put-to-blocked-taker EMPTY" as a required GHC rule.)

Confidence: VERIFIED-BY-EXECUTION.
Fix: store the `WaitEdge` with the queued waiter (queue `Watch`-like records, as `TVar`
already does) and build the message from *that* edge; have `applyWake` unlink the waiter
via `Blocker#cancel(fiber, token)` before it writes `READY`.

### O2R-3 — HIGH — the shared trace is still not thread-safe, and MVar's own queues are guarded on the park side only (O2-2 not met)

`Scheduler`'s own `trace.add` calls are now under `RtsLock.LOCK`, but the resource
classes' are not: `MVar.java:71,84,103,192,199` (`mvar-put`, `mvar-take`, `mvar-read`,
`mvar-wake`, `mvar-wake-read`), `TVar.java:157` (`stm-wake`),
`TimerService.java:138` (`timer-fire`), `NioWait.java:156` (`nio-ready`).
`Scheduler.trace` is a plain `ArrayList<String>` (`Scheduler.java:20`) shared with `SparkPool` and every resource. Two carriers doing
ordinary MVar traffic corrupt it:

```
=== O2R-D: two carriers on one MVar; shared trace list ===
attempt 1: throwable=none traceSize=47114 nullTraceEntries=0   mvarWaiters=109
attempt 2: throwable=none traceSize=45442 nullTraceEntries=0   mvarWaiters=868
attempt 3: throwable=none traceSize=41731 nullTraceEntries=0   mvarWaiters=4049
attempt 4: throwable=none traceSize=40204 nullTraceEntries=151 mvarWaiters=339
attempt 5: throwable=none traceSize=39247 nullTraceEntries=0   mvarWaiters=223
attempt 6: throwable=none traceSize=46012 nullTraceEntries=0   mvarWaiters=158
```

151 `null` elements appeared inside the trace on attempt 4, and the trace length for an
identical deterministic workload varies by thousands of entries across attempts — entries
are being lost. This is the same class the first review reported ("bare `postToOwner`
lost 555 of 2400 trace entries") and the verdict named explicitly. The branch's own
`O2-2: post trace conserved` check passes only because its poster thread never touches a
resource class, so every `trace.add` in that test happens to be `Scheduler`'s own.

`MVar`'s `takeQ`/`putQ`/`readQ` are `ArrayDeque`s appended under `RtsLock.LOCK` (via
`parkOn` → `link`) but polled **without** it (`wakeOne` at `MVar.java:186-193`, `wakeAll` at
`MVar.java:195-201`, both reached from `put`/`take` outside any lock). A lock that one side takes is not a lock.

Confidence: VERIFIED-BY-EXECUTION (trace); CONFIRMED-BY-READING (MVar queues).
Fix: make the trace per-capability, or a `Collections.synchronizedList`, or require
`RtsLock.LOCK` for every `trace.add` (and say so on the field). Put the MVar queues
under `RtsLock.LOCK` on every path, as `RtsLock`'s own javadoc already promises
("All shared wait resources (MVar, …) take this monitor").
Tests: the O2-2 probe must include resource traffic from two carriers and assert the
trace has no nulls and a conserved line count.

### O2R-4 — HIGH — `ready()` is still public, has no owner check, and enqueuing a parked fiber silently kills it

`jvm/rts/src/ghcjvm/rts/Scheduler.java:80-92`:

```java
  public void ready(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (f.state == FiberState.DONE) {
        trace.add("ready-refuse-done " + f.id);
        return;
      }
      if (enqueueLocked(f)) {
        trace.add("ready " + f.id);
      }
    }
  }
```

It refuses only `DONE`. Any producer on any carrier may still enqueue a fiber that is
parked. Executed:

```
=== O2R-B: ready() of a parked (BLOCKED) fiber ===
after step: state=BLOCKED onRunq=false
after ready(BLOCKED fiber): onRunq=true state=BLOCKED
after second step: state=DONE fault=ENTER of non-closure: null blockedOn=…Stub@… token!=null true
trace tail: [run 1 cap=0, block 1, ready 1, run 1 cap=0, fault 1, throwto-release 1 dead]
```

The owner picked up a fiber that is still parked (`blockedOn` and `waitToken` both set),
ran it, faulted it, and marked it `DONE`. The branch's only guard against this is the
check `wake-site: bare ready leaves BLOCKED`, which asserts the *state* field and not
the run queue — so it passes while the fiber is on the queue. `Scheduler.throwTo` itself
still calls `ready(target)` for a possibly foreign fiber (`Scheduler.java:398`).

Confidence: VERIFIED-BY-EXECUTION.
Fix: `ready()` must refuse a `BLOCKED` fiber (or assert the caller is the owner carrier),
and the `bare ready` check must assert `!runq.contains(f)`.

### O2R-5 — HIGH — `NioWait.close()` and `TimerService.shutdown()` strand a fiber in `BLOCKED` forever (regression vs `70e78f5f`)

`NioWait.java:228-234` and `TimerService.java:163-172` clear `blockedOn` from the calling
(possibly foreign) thread, post nothing, and leave `state`/`waitToken` untouched:

```java
      for (Registration reg : regs) {
        if (!reg.settled) {
          reg.edge.tryCancel();
          reg.settled = true;
          if (reg.fiber.blockedOn == reg) {
            reg.fiber.blockedOn = null;
          }
        }
      }
```

This was harmless on the base, where `waitReadable`/`arm` did not write `state`. This
branch added `state = FiberState.BLOCKED` to both (`NioWait.java:90-93`,
`TimerService.java:96-99`), so the same code now leaves a fiber that is `BLOCKED`, off
every run queue, with a live `waitToken`, and with nothing that can ever wake it
(`applyWake` requires a token match, and no message is posted). Same scenario on both
trees:

```
--- E on TIP c9bb75b3 ---
after NioWait.close():         state=BLOCKED blockedOn=null onRunq=false
after TimerService.shutdown(): state=BLOCKED blockedOn=null onRunq=false
--- E on BASE 70e78f5f ---
after NioWait.close():         state=RUNNING blockedOn=null onRunq=false
after TimerService.shutdown(): state=RUNNING blockedOn=null onRunq=false
```

Confidence: VERIFIED-BY-EXECUTION (both trees built and run from exports).
Fix: `close()`/`shutdown()` must `postToOwner` a wake (or `MessageShutdown`) for every
unsettled registration, exactly as `cancel()` now does.
Tests: arm/wait, close the service, assert the fiber is runnable or `DONE` — never left
`BLOCKED` with an empty inbox.

### O2R-6 — MEDIUM — forwarding inverts per-fiber message order (O2-7)

`jvm/rts/src/ghcjvm/rts/Scheduler.java:169-175`:

```java
      Capability dest = caps.get(target.capId);
      synchronized (RtsLock.LOCK) {
        dest.inbox.addFirst(msg);
```

Each forwarded message is prepended individually, so two messages forwarded in FIFO
order arrive reversed:

```
=== O2R-G: forward inverts per-fiber FIFO ===
cap1 inbox order after forwarding m1 then m2: [m2, m1]   (FIFO wants [m1, m2])
```

`migrate`'s own splice (`ArrayDequeDrain.moveFiberMessages`) is correct — it reverses the
moved batch back — so the defect is only on the `applyInboxMessage` forward path, which
is reached whenever `capId` moves without going through `migrate` (or while a drain is in
flight). Confidence: VERIFIED-BY-EXECUTION.
Fix: forward a whole run of same-target messages as a batch, or insert after the last
already-forwarded message.

### O2R-7 — MEDIUM — `throwTo` is not converted and is not declared a residual; four of the six `Message` kinds are never posted by production

`grep -rn "new Message" jvm/rts/src` at the tip yields exactly four sites: `MessageWakeup`
from `TimerService`, `NioWait`, `TVar`, and `MessageHandOffComplete` from `MVar`.
`MessageThrowTo`, `MessageBlackHoleWake`, `MessageBlockedIndefinitely` and
`MessageShutdown` are constructed only in `RtsIfaceCheck`. Their `applyX` handlers in
`Scheduler` (lines 220-275) are therefore dead production code exercised only by tests,
and `Scheduler.throwTo` still enqueues a foreign fiber directly (`ready(target)`,
`Scheduler.java:398`). The commit message names only the Thunk residual; the verdict
requires *every* unconverted site to be a **named** residual with its owning WP.

Confidence: CONFIRMED-BY-READING. Fix: name `throwTo` (W1.6) and black-hole (W1.7) as
residuals in a tracked file, not only in a commit message.

### O2R-8 — MEDIUM — the TVar wake still clears `blockedOn` from the waking carrier, two lines above the comment saying it must not

`jvm/rts/src/ghcjvm/rts/TVar.java:151-165`:

```java
      // Drop all STM watches for this fiber (H1): a wake settles the retry.
      StmTxn.clearWatchesOnWake(f);
      …
      Object token = f.waitToken != null ? f.waitToken : w.edge;
      if (f.scheduler != null) {
        // Do not clear blockedOn (foreign illegal); owner applyWake does.
```

`StmTxn.clearWatchesOnWake` ends with (`StmTxn.java:202-204`):

```java
    if (fiber.blockedOn instanceof TVar) {
      fiber.blockedOn = null;
    }
```

So the waker does clear `blockedOn` — an unsynchronized, non-owner write to a
non-volatile field of another carrier's fiber. Confidence: CONFIRMED-BY-READING.

### O2R-9 — MEDIUM — the stale-token check cannot fire in production, and reads a non-volatile field without the lock

Every producer derives the token from the victim at wake time (`MVar.java:205`,
`TVar.java:158`, `TimerService.java:150`, `NioWait.java:194`), and each of those reads
`f.waitToken` **outside** `RtsLock.LOCK` while the owner writes it under the lock
(`Fiber.waitToken` is a plain `public Object`). Consequences: (a) the check at
`Scheduler.java:204` is structurally unreachable from production — it is red under
mutation M5 only because `OwnershipCheck` hand-builds a stale token; (b) the read is a
JMM data race, so the token a producer posts may be a torn view of the fiber's wait state.

Confidence: CONFIRMED-BY-READING (unreachability), VERIFIED-BY-EXECUTION (M5 red only via
a hand-built token). Fix: as O2R-2 — carry the edge with the queued waiter.

### O2R-10 — MEDIUM — the "real thread" probe never runs a capability; several of its assertions are vacuous and 32 of its 64 lines are one repeated case

`OwnershipCheck.realThreadCrossCapWakes` (`OwnershipCheck.java:240-340`) starts three
threads: one poster and two that call `drainInbox()` — themselves foreign to the
capability they drain. **No fiber ever executes** and `Scheduler.step()` is never called
concurrently, so:

- "two capabilities on two threads" is not tested — only two drainers;
- "value conservation" counts `post MessageWakeup` trace lines, not handed-off values;
- `O2-2: not DONE resurrect` is vacuous (nothing becomes `DONE`) and is emitted once per
  fiber, so 32 of the 64 `ok` lines are the same assertion (33 distinct names in total).
  ALWAYS-CHECK (e): case counts must be distinct behaviours, not loop-padded;
- the first review's actual failure (a foreign `ready()` duplicating a run-queue entry
  and killing the stepping carrier with an AIOOBE at `Scheduler.java:397`) cannot be
  reproduced by this test, because nothing steps.

The underlying reason is structural and belongs in the next iteration's plan:
`Scheduler.step()` is a single round-robin over **all** capabilities with a shared `rr`
field, so there is no per-capability owner loop a second carrier could run. Until one
exists, "the owner applies" is a convention the tests cannot enforce. I ran two threads
calling `step()` concurrently; no exception occurred, but every fiber faulted to `DONE`
on its first resume (see O2R-11), so the run proves nothing either way.

Confidence: VERIFIED-BY-EXECUTION.

### O2R-11 — MEDIUM — the only production park site cannot resume through the dispatcher

`MVar.parkOn` installs `ReEnter.frame()` as the resume descriptor when the caller has not
installed one. `ReEnter`'s contract is "`f.r[0]` already holding the **wait target**", but
`postHandOff` writes the **handed-off value** into `r[0]`. Executed:

```
=== O2R-I: MVar park -> wake -> resume through Dispatcher (ReEnter fallback) ===
take -> BLOCK next=<re-enter>
after owner drain: state=READY r[0]=THE-VALUE next=<re-enter>
Dispatcher.run(resumed taker) -> FAULT: ENTER of non-closure: java.lang.String
```

No test in the branch drives an MVar waiter through `Dispatcher.run` after a wake;
`OwnershipCheck` and `HarnessSeamDriver` both rewrite `f.next` by hand between steps,
which is why they never hit it. Generated code that installs its own `RETURN_POINT`
before calling `take` would avoid the fault, but the fallback is wrong as written.

Confidence: VERIFIED-BY-EXECUTION. Fix: either make `ReEnter` the value-return frame and
say so, or have `parkOn` set `r[0]` to the blocker and deliver the value in another slot
(`MessageHandOffComplete.payloadSlot` exists and is passed `Integer.valueOf(0)` but never
read).

### O2R-12 — LOW — the Thunk residual is named only in the commit message and has no safety proof

`Thunk.publish` (`Thunk.java:98-102`) and `Thunk.revertBlackhole` (`Thunk.java:177-182`)
still do `w.blockedOn = null` for every waiter from whichever carrier published, post
nothing, and never re-queue the waiter; `Thunk.parkWaiter` returns `Abi.BLOCK` without
`Fiber.park` (`Thunk.java:262`). The verdict allows a residual only with "a named
residual with the WP that converts it, and the legacy path … proven safe (no double-ready,
no ready of DONE) by a real-thread test". The WP is named (W1.7, commit message); the
real-thread test does not exist, and the residual is not recorded in any tracked file.

### O2R-13 — LOW — `waitEpoch` is written and never read; its javadoc describes a mechanism that is not implemented

`Fiber.java:97-103`: "Messages carry the generation; owner refuse when mismatched." No
`Message` carries a generation and nothing reads `waitEpoch` (`grep -rn waitEpoch
jvm/rts` → the declaration and the single `fiber.waitEpoch++` in `park`). Either wire it
(it would fix O2R-2/O2R-9 cleanly) or delete it; a field whose javadoc claims a guarantee
it does not provide is the kind of thing a later slice will trust.

### O2R-14 — LOW — `MVar.cancel` ignores its token, and `MVar.link` depends on a transient field

`MVar.java:57-64`: `cancel(Fiber, Object token)` never looks at `token`, so a cancel with
a token that was never issued still unlinks the current waiter — executed:
`cancel(stale) -> REMOVED  waiters=0`. `MVar.link` (`MVar.java:51-54`) writes to the
instance field `linkingInto`, which is only non-null inside `parkOn`; any other caller
that parks on an `MVar` as a `Blocker` — which the W1.1-r2 harness is free to do —
gets an NPE.

### O2R-15 — LOW — `HarnessSeamDriver` is not a seam

Every member is `private static`; it exposes no API for W1.1-r2 to drive. It re-tests the
same F7D-1 shape `OwnershipCheck.parkTwiceViaStepDrain` already covers. This is *not*
blocking, because the seam W1.1-r2 actually needs **does** exist and is public: I checked
`agent/grok/w1.1-harness-r2` @ `fcf6c28f`, whose `ControlledScheduler` uses only
`Fiber.park`, `((Waker) (Object) scheduler).postToOwner(...)` behind an `instanceof`
guard, and `Capability.drainInbox()` for one `capId` — all public at this tip, and the
`Waker` cast is satisfied by `Scheduler implements Waker`. So the harness will bind. But
`HarnessSeamDriver` is not what binds it, and the joint contract's "minimal scaffold that
W1.1-r2 replaces" would be better as a public driver or deleted.

### O2R-16 — LOW — no case-count assertion

`OwnershipCheck.main` prints `ownership-ok 10` (the number of probe groups, which is
correct) and `HarnessSeamDriver` prints `harness-seam-ok`, but neither asserts a non-zero
or expected number of checks, so a future edit that silently drops probes still reports
green (H1-13 awareness). `SelfCheck`'s `EXPECTED_CHECKS` guard does not cover them.

---

## What is genuinely fixed (verified, not taken on trust)

- **O2-10 owner-only drain** — `step()` drains only the capability it is about to run
  (`Scheduler.java:315`). `OwnershipCheck.ownerOnlyDrainInStep` is a real test and a
  foreign `drainInbox` provably does not apply. VERIFIED.
- **Single lock over inbox *and* run queue** — every `runq` mutation is inside
  `synchronized (RtsLock.LOCK)` (`enqueueLocked`/`dequeueLocked`/`pollFirst`/`clear`), and
  `postToOwner` appends under the same monitor and never touches the run queue. VERIFIED
  BY READING + no duplicate run-queue entry in any concurrent run I made.
- **Lost-wakeup window for `MVar`** — `parkOn` holds `RtsLock.LOCK` across `link`,
  `blockedOn`, `waitToken`, `state = BLOCKED` and the `block(f)` dequeue; `postToOwner`
  takes the same monitor. No producer can interleave between "decide to block" and "state
  saved". The `wakeCredits` machinery is therefore not needed for `MVar` and is where the
  new defect (O2R-1) lives.
- **O2-3 ordering** — `Dispatcher.run` drains *before* `READY → RUNNING`; reverting that
  order alone turns the gate red (mutant M6 below).
- **O2-6 shutdown** — `shutdown()` performs a final drain, then settles every registered
  non-`DONE` fiber to `DONE` and does **not** clear the inboxes. Outcome is defined.
- **Lock ordering** — no inversion found. `RtsLock.LOCK → WaitEdge` occurs in `applyWake`
  (`edge.tryAwake()`); the reverse pairing in `TimerService.fireDue`/`NioWait.poll` releases
  the edge monitor before taking `RtsLock.LOCK`, and no `LOCK` holder calls a method that
  takes `q`/`regs`/`watchers`. CONFIRMED-BY-READING.
- **Behaviour preservation** — exact, see the test table.
- **`StmCheck`'s 9 lines are a strengthening, not a weakening**: eight added
  `drainInbox()` calls (the waker now posts instead of readying), and one assertion
  tightened from `runq.contains(g) || g.blockedOn == null` to
  `runq.contains(g) && g.blockedOn == null`. Case count and case names unchanged.
  INV-TEST-003 respected.

---

## Mutation matrix (run from the export, all six mutants built and executed)

| Mutant | Change | `OwnershipCheck` | Other RTS harnesses |
|---|---|---|---|
| **M1** | delete `drainOwnerInbox(c)` from `Scheduler.step` | **RED** rc=1, 3 FAILs (`mut-M1: step drain applies wake`, `mut-M1: wakeup applied traced`, `F7D-1r2: woke and ran`) | all green |
| **M2** | no-op `Dispatcher.drainAtSafePoint` | **RED** rc=1, crash: `IllegalStateException: park requires FiberState.RUNNING, got BLOCKED` at `Fiber.park` ← `mutationDrainAtSafePointPinned` | all green |
| **M5** | delete the stale-token check in `applyWake` | **RED** rc=1, 2 FAILs (`mut-M5: stale refused still BLOCKED`, `mut-M5: stale traced`) | all green |
| **M6** | restore the pre-fix order (`READY→RUNNING` before the drain) | **RED** rc=1, crash: `park requires FiberState.RUNNING, got READY` | all green |
| **M7** | make `ready()` write `READY`+clear wait state (the DNI behaviour) | **RED** rc=1, 1 FAIL (`wake-site: bare ready leaves BLOCKED`) | all green |
| **M8** | delete the non-`BLOCKED` credit guard in `applyWake` | **RED** rc=1, 3 FAILs (O2-3/O2-5 group) | all green |

The three mutations the verdict named (M1 drain-in-step, M2 safe-point drain, M5 stale
token) are all genuinely pinned — this is the clearest improvement over the DNI tip. Two
of the six go red by an uncaught exception rather than a `FAIL` line; the gate still fails
(non-zero exit under the `rts-iface-check` recipe), but a crash reports worse than an
assertion.

Not pinned: nothing in the suite goes red if you make `MVar`'s wake path bypass the lock,
if you remove the trace guard, or if you strand a fiber in `NioWait.close()` — see
O2R-3/O2R-5.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — single commit `c9bb75b3`, both identities exact; body has no `Co-authored-by`, `cursoragent`, or "generated by" |
| (b) | no `MANIFEST.json`/`SHA256SUMS`/`goals/`/`state/`/`docs/adr/`/FREEZE/AC-STATUS/`oracle/*/expected`/thresholds/allowlists/NORMATIVE_DOCS | **PASS** — 12 files, all under `jvm/rts/` plus `Makefile`; protected `oracle/0010/model/` untouched |
| (c) | SPDX on every new tracked source file | **PASS** — `OwnershipCheck.java` and `HarnessSeamDriver.java` both start with `// SPDX-License-Identifier: Apache-2.0`; no new `.md` |
| (d) | new test classes run by a target reachable from `check`; no silent skip | **PASS** — both added to the `rts-iface-check` recipe, which is in `CHECKS` and in the `check` goal list and in `gate-jvm`; both `System.exit(1)` on failure; no build-product guard that could skip green |
| (e) | no test hooks in production; case counts are distinct behaviours | **PARTIAL FAIL** — no production field or flag named `test`/`harness`/`hook` (`git diff 70e78f5f HEAD -- jvm/rts/src` contains none; the only new package-private accessor is `Scheduler.drainOwnerInbox`, which is production behaviour that `step` itself calls). But `OwnershipCheck` emits one assertion 32 times — see **O2R-10** |
| (f) | commits small, coherent, buildable, one concern | **PARTIAL** — one commit for nine production files and three test files. It is buildable and thematically one concern ("wire the ownership core"), and splitting the lock from the wake-site conversion would leave an intermediate commit that is *less* correct, so I do not treat the single commit as blocking. It would still read better as three: (1) `RtsLock` over inbox+runq and the trace discipline, (2) `park`/`postToOwner` wiring per producer, (3) `applyWake` state machine + shutdown |
| (g) | `Goal-0005-Category:` trailer on any `jvm/rts` commit | **PASS** — `Goal-0005-Category: none` present. `tests/goal0005/test_order.py` accepts `none` (freeze §7.4: "a `none` trailer on a lowering change is visible only to review"); no `P##`/`N##` id is named, so no ordering obligation arises |
| (h) | no absolute machine paths or secrets in committed evidence | **PASS** — no evidence files added; no absolute paths in the diff |
| (i) | stayed inside the WP allowlist; did not do another WP's work | **PASS** — `jvm/rts/src/ghcjvm/rts/**`, `jvm/rts/test/ghcjvm/rts/**`, `Makefile` (allowed "if `check-rts`/iface expectations require it"; the two new classes need the recipe). Denylist respected: `oracle/0010/model/**` untouched, `tests/rts_conc/**` untouched, no harness rewrite, no push, no ADR/goal/state edit. `tests/e2e/test_runtime.py` untouched and `EXPECTED_CHECKS` still `161`, matching `SelfCheck` exactly — the O2-14 blocker is cleared |

Two ALWAYS-CHECK notes that are not violations: the first-attempt review is already on
`master` at `70e78f5f` as
`oracle/0000/evidence/2026-09-23-w1.2-independent-review/REVIEW.md`, so the branch
correctly does not re-add it (the manifest's "also land on this branch if missing from
base" does not apply). The `Makefile` edit is two recipe lines inside the existing
`rts-iface-check` target and its `##` help text; it is not recorded in the W0.3 follow-up
ledger, which is a governor-side bookkeeping item, not a branch defect.

---

## Tests run

All from the `c9bb75b3` export, `javac --release 25 -Xlint:all -Werror`, JDK 25.0.3.

| Harness | Base `70e78f5f` | Tip `c9bb75b3` | Result |
|---|---|---|---|
| `SelfCheck` | 161 ok, 0 FAIL | 161 ok, 0 FAIL | identical case names (`diff` empty) |
| `SchedCheck` | 150 ok (`sched-cases 150`) | 150 ok (`sched-cases 150`) | identical |
| `AsyncCheck` | 110 ok (`async-cases 110`) | 110 ok (`async-cases 110`) | identical |
| `StmCheck` | 199 ok (`stm-cases 199`) | 199 ok (`stm-cases 199`) | identical names despite the 9-line edit |
| `LitmusCheck` | 12 ok | 12 ok | identical |
| `RtsIfaceCheck` | 89 ok | 89 ok | identical |
| `MemCheck` | 163 ok (`mem-cases 163`) | 163 ok (`mem-cases 163`) | identical |
| `OwnershipCheck` (new) | — | 64 ok lines / 33 distinct names, 0 FAIL, exit 0 | run **3 times**, byte-identical output each time, **no flake** |
| `HarnessSeamDriver` (new) | — | 9 ok, exit 0 | run 3 times, no flake |

Reviewer probes (scratch only, never in a repository tree): `O2R-A` … `O2R-I` as quoted
above. `O2R-D` and `O2R-H` were each run 6 and 4 times respectively; the trace-null result
appeared on 1 of 6 attempts, so it is intermittent but real (and the trace-length variance
of ~8000 entries across otherwise identical runs is present on every attempt).

Not run, per the hard rules: `make check`, `make ready`, `make check-report`, and every
Nix/GHC build.

---

## Required before the next attempt (in order)

1. **O2R-1** — delete or scope `wakeCredits`; prove a `take` never returns `CONTINUE`
   without a value.
2. **O2R-2 / O2R-9** — carry the `WaitEdge` with the queued waiter; unlink in `applyWake`;
   stop reading `f.waitToken` on the producer side.
3. **O2R-5** — `NioWait.close()` / `TimerService.shutdown()` must post, not clear.
4. **O2R-4** — `ready()` refuses `BLOCKED`; the negative check asserts the run queue.
5. **O2R-3** — thread-safe or per-capability trace; `MVar` queues under the lock on every
   path.
6. **O2R-10** — a real-thread probe in which at least one capability is actually **run**
   by a carrier thread while another posts, with value conservation over handed-off values
   rather than trace lines. This very likely requires a per-capability run loop; if that is
   a separate WP, say so and record it.
7. **O2R-6, O2R-7, O2R-11, O2R-12** — may follow, but O2R-7 and O2R-12 must at least be
   written down as named residuals in a tracked file before W1.6/W1.7 are planned.

Remaining uncertainty I did not resolve: whether the generated-code calling convention
always installs a `RETURN_POINT` before an `MVar` primop (which would make O2R-11 a
fallback-only defect rather than the main path) — no compiler-side caller exists at this
tip to check against; and whether the `MVar` `ArrayDeque` poll/append race can corrupt the
deque structurally rather than only losing order — I observed unstable waiter counts across
runs but no structural exception in 6 attempts, so I record that as HYPOTHESIS, not fact.
