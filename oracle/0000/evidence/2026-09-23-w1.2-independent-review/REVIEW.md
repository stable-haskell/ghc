<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2 "ownership core" — independent adversarial review (PREFIX O2)

- WP: W1.2 ownership core (Goal 0023), branch `agent/grok/w1.2-ownership`
- Reviewed tip: `b2883849285022cdde44adcea32ccb5d3b0c504a` (base `679d07c4`)
- **Current branch head: `d633ecf4ed4432eba6fe33275091cef0e1ebbbe6`** (base `7a012aa4` = master).
  FACT: the branch was rebased in place after the READY line; `git diff 679d07c4 b2883849`
  and `git diff 7a012aa4 d633ecf4` are **byte-identical patches**, so every finding below
  applies unchanged to both. See O2-13.
- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.2-ownership` — **never modified**.
- Method: `git archive` of the tip into the session scratchpad;
  `javac --release 25 -Xlint:all -Werror` (clean, both source sets); all RTS harnesses run
  from the export; base `679d07c4` built and run the same way for comparison; seven
  single-threaded probes and three real-thread probes compiled against the export's
  classes; seven source mutations built and run.

---

## VERDICT: **DO-NOT-INTEGRATE**

Blocking reasons, in order:

1. **O2-1 (CRITICAL)** — the deliverable is not wired. `Waker.postToOwner` and `Fiber.park`
   have **zero production callers** at this tip. Every real wake — MVar, STM/TVar, timers,
   NIO — still calls `Scheduler.ready(f)` and clears `blockedOn` itself, which the W0.7
   freeze names as illegal for a non-owner. The branch's own new negative control
   (`readyAloneLeavesBlocked`) asserts that such a wake leaves the fiber `BLOCKED` and that
   a later `park` refuses. So F7D-1 is closed **only on a route nothing in production uses**,
   and the residual is named nowhere in the commit, the ledger, or a follow-up WP.
2. **O2-2 (CRITICAL)** — the run queue and the scheduler trace are unguarded. A foreign
   thread calling the production wake path duplicated a run-queue entry in 14 rounds and
   killed the owner carrier with an uncaught `ArrayIndexOutOfBoundsException` in 94 rounds.
   Both VERIFIED-BY-EXECUTION.
3. **O2-3 (HIGH)** — a wake applied at a dispatcher safe point can leave a `RUNNING` fiber in
   `READY`; the next `Fiber.park` then throws an uncaught `IllegalStateException` out of
   `Dispatcher.run` and `Scheduler.step`. VERIFIED-BY-EXECUTION.
4. **O2-11 (MEDIUM, mechanical)** — no `Goal-0005-Category:` trailer on a commit that touches
   `jvm/rts`. `tests/goal0005/test_order.py` fails on the branch head; `make check` cannot
   pass. VERIFIED-BY-EXECUTION.

Secondary but material: lost wakeups (O2-5), shutdown leaving parked fibers with no outcome
(O2-6), per-fiber FIFO broken by the forward path (O2-7), both drain call sites unpinned
(O2-8), and no concurrency evidence anywhere in the slice (O2-9).

**What is genuinely good and should be kept on the next attempt:** the commit compiles clean
under `-Xlint:all -Werror`; it touches no protected path, no `MANIFEST.json`/`SHA256SUMS`, and
neither of W0.7's single-owner files (`Fiber.java`, `Dispatcher.java`); author and committer
are exact with no tool attribution; the check suites are purely additive with nothing renamed
or deleted; and four of my seven mutations (DONE refusal in `applyWake`, DONE refusal in
`ready`, the `waitToken` clear, the shutdown drain) do go red, so those four behaviours are
really pinned.

### What W1.3..W1.8 may rely on today

Almost nothing. Concretely:

- **May rely on:** the `Message` sealed hierarchy, `Capability.inbox` as a place to append
  under `RtsLock.LOCK`, `Scheduler.postToOwner`'s target/capId validation, and
  `ready(f)` refusing `DONE` (CC-6, pinned by mutation M7).
- **May NOT rely on:** that a `postToOwner` message reaches the owner (both drain call sites
  are deletable with every check still green, O2-8); FIFO per fiber (O2-7); the ABA token
  (deletable with every check still green, O2-4); that a wake will not be lost (O2-5); that a
  parked fiber gets an outcome at shutdown (O2-6); that the run queue is safe against any
  second thread (O2-2); or that `ready()` wakes anything at all (O2-1).
- **Must not start** W1.3 (MVar) on this: W1.3's whole hand-off rests on the funnel, and the
  funnel currently bypasses MVar rather than the other way round.

### Follow-ups that must precede any re-review

- **P1** Convert the six legacy producers (`MVar.java:75,150,161`, `TVar.java:154`,
  `TimerService.java:114,139`, `NioWait.java:155,188`) to `postToOwner`, or, if that is
  deliberately W1.3..W1.5 work, make `Scheduler.ready` package-private/owner-asserting and
  record the residual as named WPs. Either way the branch must stop claiming the funnel is in
  force while four subsystems bypass it.
- **P2** Guard `Capability.runq` and `Scheduler.trace` (or make the trace an owner-only
  structure and forbid `trace.add` outside the stepper).
- **P3** Fix `applyWake`'s RUNNING fall-through (O2-3) and make the token check two-sided with
  a monotonic per-fiber counter (O2-4).
- **P4** Give `shutdown()` a defined outcome for parked fibers and for messages posted after
  the final drain (O2-6).
- **P5** Add the missing `Goal-0005-Category:` trailer (O2-11).
- **P6** Pin both drain call sites and the token check with tests that go red under the M1,
  M2 and M5 mutations below, and add at least one two-thread, two-capability test (O2-8, O2-9).

---

## Findings

### O2-1 — CRITICAL — the `postToOwner` funnel has zero production producers; every real wake still writes the owner's run queue directly and clears `blockedOn`, which the W0.7 freeze forbids

**Confidence: VERIFIED-BY-EXECUTION** (grep over the export; the branch's own new test asserts
the broken half).

`jvm/rts/src/ghcjvm/rts/Scheduler.java:76-84` at the tip:

```java
  public void ready(Fiber f) {
    if (f.state == FiberState.DONE) {
      trace.add("ready-refuse-done " + f.id);
      return;
    }
    if (enqueue(f)) {
      trace.add("ready " + f.id);
    }
  }
```

`ready` no longer writes `READY` (that is the F7D-1 split). The owner-side writer is
`applyWake`, reached only from an inbox `Message`. FACT, from a grep of the whole export
(`jvm/`, `tests/`): the only callers of `Waker.postToOwner` are `RtsIfaceCheck.java`
(lines 370-375, 390, 842, 895, 919, 940) and `Scheduler` itself; the only callers of
`Fiber.park` are `RtsIfaceCheck.java`. **No production class calls either.**

Meanwhile the six production wake sites are unchanged, e.g. `jvm/rts/src/ghcjvm/rts/MVar.java:143-152`:

```java
  private void wakeOne(ArrayDeque<Fiber> q, Object v) {
    Fiber w = q.pollFirst();
    if (w == null) {
      return;
    }
    w.blockedOn = null;
    w.r[0] = v;
    trace.add("mvar-wake");
    if (w.scheduler != null) {
      w.scheduler.ready(w);
    }
  }
```

The same shape is at `MVar.java:75` (take's put-refill), `MVar.java:161` (`wakeAll`),
`TVar.java:145-155` (STM commit wake), `TimerService.java:114` (`cancel`),
`TimerService.java:132-140` (`fireDue`), `NioWait.java:155` (`poll`), `NioWait.java:188`
(`cancel`).

`docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md:176-180` (W0.7-r2, the freeze this WP
builds against) states the rule these violate verbatim:

> **Foreign carrier (WE-2):** may write result registers + resume `Info` under
> `RtsLock.LOCK`, then must `postToOwner`. Must not clear `blockedOn`, mutate `pending`, or
> enqueue the run queue directly.

and the ownership table at line 159 gives `blockedOn`'s legal writers as
"**park / Owner cancel / Owner wake**" with the annotation "Foreign clears illegal".

**Failure scenario.** A fiber parks through `Fiber.park` (as W1.3 will make MVar do) and is
then woken by any surviving legacy site: it is enqueued with `state == BLOCKED` and
`waitToken` still set. `Dispatcher.run`'s CONTINUE arm only converts `READY`→`RUNNING`
(`Dispatcher.java:32-34`), so the fiber runs while `BLOCKED`, and its next `Fiber.park`
throws `IllegalStateException: park requires FiberState.RUNNING, got BLOCKED`. The branch
encodes exactly this as a passing assertion —
`RtsIfaceCheck.java` `readyAloneLeavesBlocked`, check `"F7D-1ctl: park after bare ready refuses"`.
That is a correct description of the current code and a wrong thing to leave green without a
named residual: it locks in the defect F7D-1 was raised to close.

**Note on regression vs. base.** This is NOT a regression from `679d07c4` — base `ready()`
also did not write `READY`. It is an *unfulfilled deliverable*: `coord/tasks/W1.2-ownership.md`
item 4 and `oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md` row
`W1.2-F7D-1-scheduler-wake-ready` both say "**production** wake writes READY".

**Fix / tests.** Either convert the six sites to `postToOwner` in this WP, or make
`Scheduler.ready` non-public and assert the calling thread is the owner, and register the
six conversions as named rows in the follow-up ledger with their owning WPs. Add a test that
a fiber parked via `Fiber.park` and woken through `MVar.put` reparks successfully.

---

### O2-2 — CRITICAL — `Capability.runq` and `Scheduler.trace` are unguarded; a foreign wake duplicates run-queue entries and kills the owner carrier

**Confidence: VERIFIED-BY-EXECUTION.**

`Capability.runq` is a plain `ArrayDeque` (`Capability.java:9`) and `Scheduler.trace` a plain
`ArrayList` (`Scheduler.java:20`). Neither `ready`, `block`, `enqueue`, `dequeue`, `migrate`,
`step`, nor `applyWake` takes `RtsLock.LOCK`. `postToOwner` takes the lock for the inbox
append only, and then writes the trace **outside** it (`Scheduler.java:137-141`):

```java
    Capability c = caps.get(id);
    synchronized (RtsLock.LOCK) {
      c.inbox.addLast(message);
    }
    trace.add("post " + message.getClass().getSimpleName() + " " + fiber.id);
```

`Waker.java:15-18` explicitly sanctions a bare post ("this method takes the lock for the
inbox append so a bare post is still ordered", `Scheduler.java:120-123`).

Three probes, compiled against the export's classes (sources kept in the scratchpad, never in
a repository tree):

| Probe | Shape | Result |
|---|---|---|
| R3 | 64 fibers; foreign thread runs `s.ready(f)`; owner thread runs `cap.runq.pollFirst()` | **`run queue DUPLICATED a fiber: dequeued 64 entries, only 62 distinct` at round 13** |
| R1 | foreign thread runs `s.ready(f)`; owner thread runs `s.step()` | **uncaught `ArrayIndexOutOfBoundsException: Index 38 out of bounds for length 22` at `ghcjvm.rts.Scheduler.ackThrowers(Scheduler.java:397)` → `ArrayList.add`, at round 94** |
| R2 | 6 threads × 400 bare `postToOwner` | **`trace` held 1845 of 2400 `post` lines** (a second run: 2062 of 2400, 2 nulls); the lock-guarded inbox held all 2400 |

**Failure scenario.** A duplicated run-queue entry means the *same fiber is dispatched twice*,
which is W1.1's named safety invariant ("no fiber on a run queue twice") and, on a real
program, double-executes Haskell effects. The `ArrayIndexOutOfBoundsException` is a Java
exception escaping the scheduler carrier, which is neither a Haskell fault nor a bounded
incident (INV-STACK-005 in spirit).

**Exposure today, stated honestly.** FACT: the only production class in `jvm/rts/src` that
starts a thread is `BoundThread.java:40-68`, which runs an arbitrary `Callable` on a foreign
platform carrier and already writes the shared `trace` from it (`BoundThread.java:53-54`,
pre-existing). So the races are reachable today only through a bound carrier. INFERENCE: they
become certain the moment W1.5 adds a real timer thread, W1.8 adds a foreign carrier, or a
second capability gets its own stepper — which is precisely the world W1.2 exists to make safe.
Claiming "one lock guards shared objects" (D2) while the run queue and the trace are outside
it is the defect.

**Fix / tests.** Take `RtsLock.LOCK` for every `runq` mutation and read, or make `runq`
strictly owner-only and route all foreign enqueues through the inbox (which is the D2 design).
Make `trace` owner-only, or use a concurrent structure. Add a two-thread test that fails when
the guard is removed (wave-plan §4 evidence rule 3).

---

### O2-3 — HIGH — an inbox wake applied to a `RUNNING` fiber writes `READY`; the next `park` throws an uncaught `IllegalStateException` that kills the carrier

**Confidence: VERIFIED-BY-EXECUTION.**

`Scheduler.java:175-199`:

```java
  private void applyWake(Fiber fiber, Object token, String kind) {
    if (fiber.state == FiberState.DONE) { ... return; }
    if (fiber.waitToken != null && fiber.waitToken != token) { ... return; }
    if (fiber.state != FiberState.BLOCKED && fiber.state != FiberState.READY) {
      // RUNNING with no wait: ignore (duplicate / late).
      if (fiber.waitToken == null && fiber.blockedOn == null) {
        trace.add(kind + "-ignore " + fiber.id + " state=" + fiber.state);
        return;
      }
    }
    ...
    fiber.state = FiberState.READY;
    ready(fiber);
```

The RUNNING guard returns only when **both** `waitToken` and `blockedOn` are null. A
`throwTo` sender is exactly the counter-case: `Scheduler.java:387` sets
`sender.blockedOn = target` while the sender's `state` stays `RUNNING`. Such a fiber falls
through and is written `READY` while it is mid-dispatch.

`Dispatcher.java:29-35` (not modified by this branch) performs the `READY`→`RUNNING`
conversion **before** the drain:

```java
        case Abi.CONTINUE -> {
          // READY → RUNNING at dispatch entry (owner-only; F7R-1). Leaves
          // BLOCKED alone so a LOST-deferred fiber can still run its body.
          if (f.state == FiberState.READY) {
            f.state = FiberState.RUNNING;
          }
          drainAtSafePoint(f);
```

so the `READY` written by the drain survives for the rest of that dispatch iteration.

Probe P4 output, verbatim:

```
P4 wake applied at a safe point to a RUNNING fiber that then parks -> UNCAUGHT
IllegalStateException: park requires FiberState.RUNNING, got READY
(escapes Dispatcher.run and Scheduler.step; kills the carrier)
```

**Failure scenario.** Fiber A calls `throwTo B` and stays RUNNING with `blockedOn = B`
(this is W1.6's path, and `applyThrowToMessage` at `Scheduler.java:201-210` already feeds it).
Any `MessageWakeup` / `MessageHandOffComplete` / `MessageBlackHoleWake` for A — a black-hole
wake, an MVar hand-off — is applied at A's next safe point, writes `READY`, and A's next
`takeMVar` throws out of the scheduler. Neither `Dispatcher.run` nor `Scheduler.step` has a
`try`/`catch`.

**Fix / tests.** Return early for any `state == RUNNING` (a running fiber needs no enqueue;
record the wake as a credit — see O2-5). Order `drainAtSafePoint` before the
`READY`→`RUNNING` conversion, or re-assert `RUNNING` after the drain. Test: post a wake to a
fiber that is RUNNING with `blockedOn` set, then dispatch and park.

---

### O2-4 — HIGH — the ABA token check is one-sided, is object identity rather than a monotonic counter, and is untested (mutation M5 stays green)

**Confidence: VERIFIED-BY-EXECUTION (mutation) + CONFIRMED-BY-READING.**

`Scheduler.java:180-183`:

```java
    if (fiber.waitToken != null && fiber.waitToken != token) {
      trace.add(kind + "-stale " + fiber.id);
      return;
    }
```

Two problems.

1. **One-sided.** When `fiber.waitToken == null` (the fiber has already been woken, or never
   parked) an arbitrary token is accepted and the message applies. Probe P3, verbatim:
   `P3 stale wake on RUNNING throwTo-sender: state=READY blockedOn=CLEARED enqueued=true ->
   STALE MESSAGE APPLIED (token check is one-sided)`. Applying it silently cleared the
   `throwTo` sender's `blockedOn`, which is the record W1.6 needs for the ack.
2. **Not monotonic.** The token is `WaitEdge` object identity — `WaitEdge.java:40-45` says so
   explicitly ("Not the W0.7 / WE-9 protocol token; the token is `WaitEdge` object identity on
   `Fiber#waitToken`"). The task requires "a monotonic per-fiber token (ABA)". Object identity
   carries no ordering, gives no way to say "this message is older than the current wait", and
   is ABA-exposed if an edge object is ever pooled or reused.

**Mutation M5** (delete the whole stale-token block): rebuilt clean, `RtsIfaceCheck`
**rc=0, 115 ok, 0 FAIL**. The check is decorative.

**Fix / tests.** Add a `long waitEpoch` on `Fiber`, incremented under the guard on every
park; carry it in every `Message`; refuse any message whose epoch is not the current one,
including when the fiber is not parked. Test: park, wake, repark, then deliver the first
wake's message — it must be a no-op, and the test must go red when the epoch check is removed.

---

### O2-5 — HIGH — lost wakeup: a message that arrives before the fiber parks is dropped, with no wake credit

**Confidence: VERIFIED-BY-EXECUTION.**

`Scheduler.java:184-190` (quoted in O2-3): a wake for a fiber that is RUNNING with no wait is
traced `"<kind>-ignore"` and discarded. There is no permit, credit, or pending-wake slot.

Probe P2, verbatim:

```
P2 pre-park wake: status=BLOCK state=BLOCKED onRunq=false dropped=true
   -> LOST WAKEUP (fiber parked forever, no wake credit)
```

The sequence is: waker posts; the owner's `drainAtSafePoint` in the `CONTINUE` arm runs
**before** the block body (`Dispatcher.java:35`) and discards the message; the block body then
calls `Fiber.park`; nothing will ever wake the fiber again.

**Failure scenario.** The design's protection is the convention that a producer holds
`RtsLock.LOCK` across "decide the waiter is parked" and "post". Nothing enforces it —
`postToOwner` is public, takes the lock itself, and its javadoc blesses a bare post. Any
W1.3..W1.8 producer that posts a hand-off completion a moment before the consumer parks
deadlocks that fiber, and the only trace of it is one `"handoff-ignore"` line.

**Fix / tests.** Either make `applyWake` record a credit that the next `park` consumes
immediately, or make `postToOwner` assert `Thread.holdsLock(RtsLock.LOCK)` so the
decide-and-post critical section is structurally enforced. Test the interleaving explicitly.

---

### O2-6 — HIGH — shutdown gives no outcome to a parked fiber, and drops inbox messages the method's own javadoc says must not be dropped

**Confidence: VERIFIED-BY-EXECUTION.**

`Scheduler.java:421-450`:

```java
  /**
   * Stop the scheduler. Applies every undrained inbox message (WE-3), then
   * clears run queues. Dropping the inbox is not defined.
   */
  public void shutdown() {
    stopped = true;
    ...
    drainAllInboxes();
    for (Capability c : caps) {
      for (Fiber f : List.copyOf(c.runq)) {
        if (f.state != FiberState.DONE) {
          f.state = FiberState.DONE;
        }
      }
      c.runq.clear();
      synchronized (RtsLock.LOCK) {
        c.inbox.clear();
      }
    }
```

The loop that assigns an outcome iterates **`c.runq` only**. By CC-7 (and by the branch's own
`step()` comment at `Scheduler.java:323`, "Already dequeued by this step; leave off the run
queue (CC-7)") a parked fiber is *not* on a run queue. So a parked fiber gets nothing.

Probe P5, verbatim:

```
P5 shutdown with a parked fiber and an empty inbox: state=BLOCKED
   -> NO DEFINED OUTCOME (fiber left BLOCKED forever)
```

The branch's own `shutdownDrainsInbox` test passes only because it arranges a pending
`MessageWakeup` first, which readies the fiber onto the run queue before the loop runs. Remove
that one post and the test's `"shutdown: fiber DONE"` assertion fails. (Mutation M6 —
deleting `drainAllInboxes()` from `shutdown` — confirms this: `114 ok, 2 FAIL`, the failure
being exactly `shutdown: fiber DONE: got BLOCKED`.)

Second half: `c.inbox.clear()` **is** dropping the inbox, four lines below a javadoc that says
"Dropping the inbox is not defined", and against the freeze
(`GOAL-0023-RTS-INTERFACE-FREEZE.md:89-90`: "shutdown applies or fails every undrained
message"). Any message posted between `drainAllInboxes()` and the `clear()` — the exact window
a concurrent shutdown has — vanishes silently.

**Fix / tests.** Walk the fiber registry (not the run queues) and give every non-DONE fiber a
defined outcome. Make the post-drain inbox non-empty case an explicit failure or an applied
message, not a `clear()`. Test: park a fiber with an empty inbox, shut down, assert the
outcome.

---

### O2-7 — HIGH — per-fiber message FIFO (R2-5) is violated by the forward-on-migrate path

**Confidence: VERIFIED-BY-EXECUTION.**

`Scheduler.java:147-160`:

```java
  void applyInboxMessage(Capability self, Message msg) {
    Fiber target = msg.target();
    if (target.capId != self.id) {
      ...
      Capability dest = caps.get(target.capId);
      synchronized (RtsLock.LOCK) {
        dest.inbox.addLast(msg);
      }
```

A forwarded message is appended to the **tail** of the destination inbox, behind messages that
were posted to that destination later. `drainAllInboxes` (`Scheduler.java:269-284`) walks the
capabilities in index order, so a message forwarded from cap 0 to cap 1 lands behind
everything already queued at cap 1 and is applied after it.

Probe P1, verbatim:

```
P1 posted order = [wakeup, blocked-indef]; applied order = [blocked-indef, wakeup]
   -> FIFO VIOLATED
```

(The `MessageWakeup` was posted first, to cap 0; the fiber's `capId` then moved to 1; the
`MessageBlockedIndefinitely` was posted second, to cap 1.)

**Failure scenario.** For W1.6 the order of a `MessageThrowTo` against a `MessageWakeup`
decides whether the target unwinds with the exception or resumes its wait first. For W1.3 the
order of two `MessageHandOffComplete` values decides which taker gets which value. Reordering
them is a semantic divergence, not a scheduling nicety.

**Fix / tests.** Either forward to the *head* with a per-fiber sequence number and merge on
drain, or freeze the fiber's `capId` under the guard for the duration of a migrate and drain
the old inbox to completion before publishing the new `capId`. Test the exact P1 interleaving.

---

### O2-8 — HIGH — both drain call sites are deletable with every check still green

**Confidence: VERIFIED-BY-EXECUTION (mutation).**

Built and ran from the export, `RtsIfaceCheck` each time:

| Mutation | Result |
|---|---|
| baseline | rc=0, **115 ok**, 0 FAIL |
| **M1** delete `drainAllInboxes();` from `Scheduler.step()` (`Scheduler.java:297`) | rc=0, **115 ok, 0 FAIL** |
| **M2** make `Dispatcher.drainAtSafePoint` return immediately (`Dispatcher.java:128`) | rc=0, **115 ok, 0 FAIL** |
| M3 `applyWake` stops clearing `waitToken` | rc=1, 114 ok, 2 FAIL |
| M4 `applyWake` drops the DONE refusal | rc=1, 111 ok, 5 FAIL |
| **M5** `applyWake` drops the stale-token check | rc=0, **115 ok, 0 FAIL** |
| M6 `shutdown()` drops `drainAllInboxes()` | rc=1, 114 ok, 2 FAIL |
| M7 `ready()` drops the DONE refusal | rc=1, 113 ok, 3 FAIL |

Cause: all five new test methods call `s.drainAllInboxes()` or `cap.drainInbox()` **explicitly**.
None posts a message and then lets `s.step()` or `Dispatcher.run` deliver it. The pre-existing
`drainCapabilityInbox` only checks that `drainInbox` is reachable, not that anything is applied.

This is precisely the obligation "a message posted to a parked fiber is applied by the next
dispatch", and it is unmet. The whole ownership model can be silently removed from the
dispatcher and the gate stays green.

**Fix / tests.** Park a fiber, post a wake, call `s.step()` (nothing else), assert the fiber
ran. Separately: post a wake, call `Dispatcher.run` on the same fiber, assert it was applied.
Both must go red under M1 and M2 respectively.

---

### O2-9 — HIGH — no concurrency evidence: every check in the slice is single-threaded, and the W1.1 harness cannot reach these classes

**Confidence: VERIFIED-BY-EXECUTION.**

FACT: `grep -n "Thread\|Executor\|CountDownLatch\|CyclicBarrier" jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java`
returns **nothing**. All 115 checks, including the 26 this branch adds, run on one thread.

FACT: `agent/grok/w1.1-harness` (tip `8f887eeb`) adds `tests/rts_conc/*.py` and
`oracle/0010/model/wait_wake_ref.py`. Every one of those eleven files contains **zero**
occurrences of `java` or `subprocess`; `tests/rts_conc/scheduler.py` is a Python
`ControlledScheduler` driving a Python `WaitWakeRef`. So the answer to "run the W1.1 harness
against this tip's classes" is: **not possible** — the harness never invokes the Java RTS. It
validates a model of the protocol, not this implementation of it. That is a structural gap
between W1.1 and W1.2 that the governor should decide on explicitly, because as things stand
neither WP tests the other.

Wave-plan §4 evidence rule (3) — "a concurrency property needs a test that starts real threads
or a controlled-interleaving harness, and it must fail when the ordering primitive is
weakened" — is therefore unmet for the entire ownership core. Goal 0023's own prohibition
("No single-threaded test as the sole evidence of a concurrency property") says the same.

**Fix / tests.** At minimum: two capabilities on two platform threads, a cross-capability wake
through `postToOwner`, and a test that goes red when `RtsLock.LOCK` is removed from the inbox
append. My R1/R2/R3 probes are a starting shape.

---

### O2-10 — MEDIUM — `step()` drains **every** capability's inbox from one thread, which is not a freeze-named drain point and is the opposite of owner-applies

**Confidence: CONFIRMED-BY-READING.**

`Scheduler.java:268-284, 296-297`:

```java
  /** Drain every capability inbox (step ingress and shutdown). */
  void drainAllInboxes() {
    boolean progress;
    do {
      progress = false;
      for (Capability c : caps) {
        ...
        if (pending) { progress = true; c.drainInbox(); }
      }
    } while (progress);
  }
```

`GOAL-0023-RTS-INTERFACE-FREEZE.md:87-89` names the drain points as "CONTINUE before block,
YIELD, BLOCK before return" — dispatcher safe points, per fiber, per owner. `drainAllInboxes`
is a new, fourth, cross-capability drain point. Today one thread steps, so it is harmless.
The moment a second carrier exists it is a non-owner applying messages to another
capability's fibers — the exact thing D2 forbids — and it also mutates the other capability's
`runq` through `ready`. It further makes `Capability.drainInbox`'s forward branch reachable
from a non-owner.

The `do { } while (progress)` loop is also unbounded: with concurrent migration, two
capabilities can forward the same message back and forth and `step()` never returns. LOW
likelihood today, but it is inside the scheduler's hot path.

**Fix.** Drain only `caps.get(self)` from the stepping capability, and record the extra drain
point in the freeze (or drop it) rather than adding it silently.

---

### O2-11 — MEDIUM — missing `Goal-0005-Category:` trailer; `tests/goal0005/test_order.py` fails on the branch head

**Confidence: VERIFIED-BY-EXECUTION.**

`git cat-file commit d633ecf4` shows the full message; there is no trailer:

```
W1.2 ownership core: inbox, postToOwner, and F7D-1 scheduler wake.

Capabilities own an inbox; Scheduler implements Waker so owner wake apply
writes READY (bare ready still only enqueues). Drain at step/safe points,
forward on migrate, refuse DONE, and settle on shutdown.
```

Running the project's own rule against the branch worktree:

```
>>> test_order.order_report(Path('/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.2-ownership'))
FAILURES:
  d633ecf4: changes jvm/rts/src/ghcjvm/rts/Capability.java without a Goal-0005-Category trailer
n_failures 1
```

`tests/goal0005/test_order.py:32` puts `"jvm/"` in `LOWERING`, so any `jvm/rts` change needs
the trailer (`none` is acceptable when not corpus). `goal0005-tests` is in `check`
(`Makefile:146`), so `make check` cannot pass on this tip. AGENTS.md rule (g) and wave-plan §4.

**Fix.** Amend with `Goal-0005-Category: none`.

---

### O2-12 — MEDIUM — `ackThrowers` is still an empty loop, now called on every DONE/FAULT with `state` already set to `DONE`

**Confidence: CONFIRMED-BY-READING.**

`Scheduler.java:392-398`:

```java
  /** Release senders blocked on {@code target} once it has died. */
  public void ackThrowers(Fiber target, String ack) {
    for (Capability c : caps) {
      // Senders are not on a run queue while blocked.
    }
    trace.add("throwto-release " + target.id + " " + ack);
  }
```

The loop body is empty; the method releases nobody. This is pre-existing (goal 0023's ledger
records CC-4 as "Master `ackThrowers` is an empty loop"), and `throwTo` is W1.6's WP, so I do
not hold it against W1.2 as a defect of its own. But the commit message claims "DONE handling",
and `step()` now sets `f.state = FiberState.DONE` (`Scheduler.java:326, 331`) immediately
before calling it, so the branch has touched this path without closing it. The only correct
DONE release in the tip is `releaseThrowToSender` (`Scheduler.java:241-252`), reachable only
from `applyThrowToMessage`, i.e. only from the message route that nothing uses (O2-1).

It is also the line that crashed in probe R1 (`Scheduler.java:397` → `ArrayList.add`), so this
dead loop's surviving `trace.add` is the concrete race site.

**Fix.** Either implement it in W1.6 with a named ledger row, or delete the empty loop and the
misleading javadoc now so the next reader does not believe senders are released.

---

### O2-13 — LOW — the reviewed tip is no longer the branch head; the branch was rebased in place instead of recreated under `-r2`

**Confidence: VERIFIED-BY-EXECUTION.**

```
$ git reflog show agent/grok/w1.2-ownership
d633ecf4 ...@{0}: rebase (finish): refs/heads/agent/grok/w1.2-ownership onto 7a012aa4...
b2883849 ...@{1}: commit: W1.2 ownership core: inbox, postToOwner, and F7D-1 scheduler wake.
```

`b2883849` (base `679d07c4`) and `d633ecf4` (base `7a012aa4` = master) carry **byte-identical
patches** — I diffed `git diff 679d07c4 b2883849` against `git diff 7a012aa4 d633ecf4` and
they match exactly — so this review is valid for both. Wave-plan §6 item 2 asks for a new
branch name (`...-r2`) when master has moved, with attempts retained; moving the ref in place
means a verdict written for `b2883849` names a tip that is no longer reachable by branch name.
Not a code defect; name `d633ecf4` in the verdict file.

---

### O2-14 — LOW — `tests/e2e/test_runtime.py` is outside the WP allowlist, and `EXPECTED_CHECKS` stays a hand-kept count pin

**Confidence: CONFIRMED-BY-READING.**

`coord/tasks/W1.2-ownership.md` allows `jvm/rts/src/ghcjvm/rts/**`, matching unit tests under
the `jvm/rts` test tree or `tests/rts_conc`, and the `Makefile` if `check-rts`/SelfCheck
expectations require it. `tests/e2e/test_runtime.py` is none of those. The edit itself is
forced and correct (`EXPECTED_CHECKS` moved from 161 to 187, a rise of 26, matching the 26 new
`RtsIfaceCheck` checks that `SelfCheck` re-emits), but it is a scope excursion that should be
declared rather than slipped in.

Separately: `EXPECTED_CHECKS = 187` remains a hand-maintained integer, not a count derived
from an emitted manifest. A bare count cannot distinguish an added check from a renamed one,
and it forces every WP that adds a check to touch this file — a guaranteed conflict between
parallel WPs, which is the thing ADR 0014 exists to avoid. Recommend deriving it from a
manifest the harness emits.

---

### O2-15 — LOW — one commit for at least three architectural concerns

**Confidence: CONFIRMED-BY-READING.**

The single commit contains: (a) a queue-mutator refactor (`ready`/`block`/`enqueue`/`dequeue`/
`migrate` rewritten, DONE refusals added, `step()` now writing `FiberState.DONE`);
(b) the inbox, the `Waker` implementation, and six message applies; (c) shutdown semantics; plus
26 tests and the e2e pin. AGENTS.md rule 2 and wave-plan §6 ask for one architectural concern
per commit. The practical cost is that the F7D-1 claim cannot be bisected away from the
DONE/shutdown changes.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no `Co-authored-by`, `cursoragent`, "generated by", tool attribution | **PASS** — `git cat-file commit d633ecf4`: both identities exact; message body is four lines, no trailers of any kind |
| (b) | does not touch `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** — the diff is exactly five files: `Capability.java`, `Scheduler.java`, `Waker.java`, `RtsIfaceCheck.java`, `tests/e2e/test_runtime.py` |
| (c) | every new tracked `.java/.py/.hs/.sh` carries SPDX; new `.md` likewise | **PASS (vacuous)** — no new files; all five modified files carry `SPDX-License-Identifier: Apache-2.0` on line 1 |
| (d) | every new test module/class run by a Makefile target reachable from `check`; no silent skip on a missing build product | **PASS** — the 26 new checks live in `RtsIfaceCheck`, run by `rts-iface-check` which is in `check` (`Makefile:146`) and re-emitted by `SelfCheck` (`SelfCheck.java:61`) which `e2e` runs. `tests/e2e/test_runtime.py:37` asserts the class dirs exist rather than skipping |
| (e) | no test hooks in production classes; case counts are distinct behaviours, not loop-padded | **PASS with a note** — `Capability.inbox` and `Capability.scheduler` are package-private and written by production (`Scheduler.java:37`, `:138`); `drainAllInboxes` is package-private and called by `step`/`shutdown`. No `beforeX`/`duringX`. Note: the 26 checks are 5 scenarios' worth of assertions (11 of them on one scenario), so the count pin overstates behavioural coverage — see O2-8 |
| (f) | commits small, coherent, buildable, one concern each | **PARTIAL** — one commit, builds clean, but at least three concerns (O2-15) |
| (g) | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **FAIL** — O2-11, verified by running `tests/goal0005/test_order.py`'s `order_report` against the worktree |
| (h) | no absolute machine paths or secrets in committed evidence | **PASS** — no evidence files added; no absolute paths in the five diffs |
| (i) | stayed inside the wave-plan/task allowlist; did not do another WP's work | **PARTIAL** — `tests/e2e/test_runtime.py` is outside the task allowlist (O2-14). Positively: W0.7's single-owner files `Fiber.java`, `Dispatcher.java`, `Abi.java`, `Info.java` are untouched, and no MVar/STM/timer/throwTo feature work was attempted (denylist respected) |

---

## Tests run, with counts

All from the `git archive` export of the tip in the session scratchpad. Compile line for both
source sets: `javac --release 25 -Xlint:all -Werror` — **clean, no warnings, no errors**, for
`jvm/rts/src` and `jvm/rts/test`. The worktree was never modified and no `make` target,
Nix build or GHC build was run.

### Harnesses, tip vs base `679d07c4`

| Harness | base `679d07c4` | tip | delta |
|---|---|---|---|
| `SelfCheck` | rc=0, **161 ok**, 0 FAIL | rc=0, **187 ok**, 0 FAIL | +26, purely additive |
| `RtsIfaceCheck` | rc=0, **89 ok**, 0 FAIL | rc=0, **115 ok**, 0 FAIL | +26, purely additive |
| `SchedCheck` | rc=0, **150 ok** | rc=0, **150 ok** | unchanged |
| `AsyncCheck` | rc=0, **110 ok** | rc=0, **110 ok** | unchanged |
| `StmCheck` | rc=0, **199 ok** | rc=0, **199 ok** | unchanged |
| `LitmusCheck` | rc=0, **12 ok** | rc=0, **12 ok** | unchanged |
| `MemCheck` | rc=0, **163 ok** | rc=0, **163 ok** | unchanged |

A line-by-line diff of the `ok` names between base and tip shows **only additions**: no check
was deleted, renamed, or reworded. Behaviour preservation on `SchedCheck` / `AsyncCheck` /
`StmCheck` / `LitmusCheck` / `MemCheck` is therefore VERIFIED-BY-EXECUTION. The
`EXPECTED_CHECKS` change in `tests/e2e/test_runtime.py` matches the observed `SelfCheck`
output exactly.

The 26 new check names, all green:

```
F7D-1: park1 returns BLOCK / park1 state BLOCKED / park1 has token / wake writes READY /
wake clears blockedOn / wake clears waitToken / wake enqueues / park2 does not throw /
park2 returns BLOCK / park2 state BLOCKED / parked twice via scheduler wake
F7D-1ctl: before ready state BLOCKED / ready alone leaves BLOCKED / ready alone enqueues /
park after bare ready refuses
wake: DONE stays DONE / wake: DONE not enqueued / ready: DONE refused / ready: refuse traced
forward: cap0 inbox empty / cap1 received / wake applied on owner / enqueued on cap1
shutdown: inbox empty / shutdown: fiber DONE / shutdown: traced
```

### Mutation runs (`RtsIfaceCheck` on a mutated copy of the export)

| Mutation | rc | ok | FAIL | verdict |
|---|---|---|---|---|
| baseline | 0 | 115 | 0 | — |
| M1 `step()` drops `drainAllInboxes()` | 0 | 115 | 0 | **blind** (O2-8) |
| M2 `Dispatcher.drainAtSafePoint` → no-op | 0 | 115 | 0 | **blind** (O2-8) |
| M3 `applyWake` stops clearing `waitToken` | 1 | 114 | 2 | caught |
| M4 `applyWake` drops the DONE refusal | 1 | 111 | 5 | caught |
| M5 `applyWake` drops the stale-token check | 0 | 115 | 0 | **blind** (O2-4) |
| M6 `shutdown()` drops `drainAllInboxes()` | 1 | 114 | 2 | caught |
| M7 `ready()` drops the DONE refusal | 1 | 113 | 3 | caught |

### Probes (scratchpad sources, compiled against the export's classes)

| Probe | Outcome |
|---|---|
| P1 FIFO across the forward path | posted `[wakeup, blocked-indef]`, applied `[blocked-indef, wakeup]` — **FIFO VIOLATED** (O2-7) |
| P2 wake posted before `park` | `dropped=true`, fiber ends `BLOCKED` — **LOST WAKEUP** (O2-5) |
| P3 stale wake on a RUNNING `throwTo` sender | `state=READY blockedOn=CLEARED enqueued=true` — **STALE MESSAGE APPLIED** (O2-4) |
| P4 wake at a safe point, fiber then parks | **UNCAUGHT `IllegalStateException: park requires FiberState.RUNNING, got READY`** (O2-3) |
| P5 shutdown with a parked fiber, empty inbox | `state=BLOCKED` — **NO DEFINED OUTCOME** (O2-6) |
| R1 foreign `ready()` vs owner `step()`, 2 threads | **`ArrayIndexOutOfBoundsException` at `Scheduler.ackThrowers(Scheduler.java:397)` in the owner carrier**, round 94 (O2-2) |
| R2 6 threads × 400 bare `postToOwner` | `trace` held **1845 of 2400** `post` lines (second run 2062, with 2 nulls); the lock-guarded inbox held all 2400 (O2-2) |
| R3 foreign `ready()` vs owner `pollFirst`, 2 threads | **run queue duplicated a fiber: 64 dequeued, 62 distinct**, round 13 (O2-2) |

### Project rule check

`tests/goal0005/test_order.py` `order_report` against the branch worktree: **1 failure** —
`d633ecf4: changes jvm/rts/src/ghcjvm/rts/Capability.java without a Goal-0005-Category trailer`.

### Not run, and why

`make check`, `make ready`, `make check-report`, any Nix or GHC build — forbidden by the
review preamble. `check-rts-conc` / `tests/rts_conc` — those files exist only on
`agent/grok/w1.1-harness`, not on this tip, and they never invoke the Java RTS (O2-9), so
there is nothing to run against this tip's classes.

---

## Labelling summary

- **FACT / VERIFIED-BY-EXECUTION:** O2-2, O2-3, O2-5, O2-6, O2-7, O2-8, O2-9, O2-11, O2-13;
  the O2-1 grep result and the O2-4 mutation result; every count in the tables above.
- **CONFIRMED-BY-READING:** O2-1's consequence chain, O2-4's non-monotonic-token half,
  O2-10, O2-12, O2-14, O2-15.
- **HYPOTHESIS, and retracted:** I initially suspected `ready()` had *regressed* the legacy
  wake path relative to `679d07c4`. It has not — base `ready()` also only enqueued. The defect
  is an unfulfilled deliverable, not a regression, and O2-1 says so.
- **HYPOTHESIS, and retracted:** I initially suspected `applyInboxMessage`'s forward branch
  could loop forever between two capabilities. I could not construct a terminating-free
  interleaving without concurrent migration, which does not exist at this tip; it is recorded
  as a secondary note under O2-10, not as a finding.
- The branch is not clean; I have not invented findings. Four of the seven behaviours I tried
  to mutate away are genuinely pinned, and I have said so.
