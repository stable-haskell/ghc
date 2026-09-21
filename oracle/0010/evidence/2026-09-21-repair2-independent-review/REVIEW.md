# Adversarial review — `agent/grok/0010-repair2` (tip `c28383c0`, base `4b33af2d`, 8 commits)

- **Reviewer:** fresh read-only adversarial reviewer, no prior context. Both repository trees
  untouched (no edit/create/delete, no git mutation, no network, no push, no subagents).
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-repair2`
- **Method:** full read of every commit diff and of every touched source file at the tip;
  eight adversarial Java probes compiled from the tip's and the parent's `jvm/rts/src`
  into scratch (`/private/tmp/.../repair2-review/`), never into either repository.
  Labels: **FACT** (quoted code / observed output), **INFERENCE**, **HYPOTHESIS**.
- **Probe sources:** `probe/ghcjvm/rts/Probe.java`, `Probe2.java`, `Probe3.java` (scratch).

---

## Verdict

# DO-NOT-INTEGRATE

The branch closes several named findings honestly and with real, genuinely failing-first
reproducers (C1, H1, N2, H3, N4 are good work). But the final commit `c28383c0`
introduces a **new CRITICAL lost-wakeup regression that breaks ordinary multi-TVar
`retry`**, and its "single wait owner" rule **destroys the legitimate composition of a
timeout with a wait in both orders**. Both are verified by execution, and both are
invisible to the branch's own corpus: `StmCheck` at the tip passes `stm-cases 199 /
repair2-cases 14 / EXIT:0` with the deadlock live. That is the same failure mode the
review being repaired called out — the gate is green because no test covers the defect.

**Blocking reasons**

1. **R2-1 (CRITICAL)** — `retry` over ≥2 TVars now watches only the last TVar; a commit to
   any earlier one never wakes the fiber. Permanent deadlock. Regression against the
   commit's own parent, verified by running the same probe on both.
2. **R2-2 (CRITICAL)** — "single wait owner" cancels a *legitimate* second wait:
   `timeout`/`registerDelay` around `atomically … retry` loses the STM wake; a NIO wait
   taken after arming a timeout cancels the timeout. The rule also has no `MVar` arm, so
   it propagates the known CC-2 defect into a new method.
3. **R2-3 (HIGH)** — the `orElse` rerun budget is counted over the *shared trace list*, not
   the transaction: after 64 reruns anywhere in a program's life the next park-time
   conflict throws `IllegalStateException` out of the RTS.
4. **R2-4 (HIGH)** — the H4 sender half is closed only for target *death*. A sender is never
   released when the exception is actually delivered, and is stranded forever if it takes
   any other wait.
5. **R2-7 (MEDIUM, evidence integrity)** — the `n1` and `h2` reproducers **cannot compile
   against their parents**; their committed `parent-fail.txt` artifacts therefore were not
   produced by the parent. The failing-first claim is unverifiable from the repository.

Scope discipline and commit hygiene are **clean** (see last section) — the problem is
purely technical.

---

## Per-commit table

| Commit | Finding | Root cause closed? | Failing-first genuine? | New risk |
|---|---|---|---|---|
| `7b09476b` | SCHED-NEW-C1 (throwTo installs but never raises) | **Mostly.** State-driven re-entry into RAISE at `Dispatcher.java:26-29` is the right shape and works for STM/timer/NIO blocks. Not closed for *repeated* throwTo (R2-5). | **Yes.** Reproducer compiles and fails on the parent for the stated reason (`saw=false`); asserts handler state, not a trace string. | Amplifies any missed clear of `deliveringAsync`/`raised` from a dropped exception into an infinite RAISE loop. Audited: `CatchFrame.unwind` and `AsyncUnwind.run` both clear — OK today. |
| `7403c44a` | SCHED-NEW-H1 (throwTo at clean DONE crashes) | **Yes.** `Fiber.completed` + `targetDone` is the root, not the path. | **Yes.** Parent trace shows `reruns=2 faulted=true`. | `completed` is a new plain field read cross-thread from `throwTo` (R2-11). |
| `18b7a90f` | STM-N2 (parked fiber dispatched) | **Yes**, at both ends (park dequeues, `step` re-checks `blockedOn`). | **Yes.** Parent AIOOBE reproduced. | `step`'s `c.runq.addLast(f)` on the resume path is unguarded by `contains` (unlike `ready`); no observed double-add (probed). |
| `cd099a55` | SCHED-NEW-H3 (N signals ⇒ 1 wake) | **Partially.** N-signals-N-waiters works. Byte count is the wrong wake credit for readiness (R2-10). | **Yes.** Parent `woke=1 ready=1`. | Surplus tokens are drained and lost; a `tryAwake` failure burns a token without waking; `signal()` now throws on a full pipe instead of degrading. |
| `ff870d95` | SCHED-NEW-H2 (`setDaemon` on live carrier) | **Yes.** Creating the carrier daemon removes the throw and the non-daemon leak. | **No — not reproducible.** The reproducer calls `setDoneTimeoutMillis`, added by this same commit; it cannot compile against the parent (R2-7). | Daemon carriers are a host-lifecycle change undocumented in ADR 0013 / RTS-SEMANTICS §8. The `edge-bound-park` de-tautologisation is a real improvement. |
| `1f3d3e24` | STM-N1 (torn snapshot) | **Yes** for the stated anomaly; the loop is correct. | **No — not reproducible.** Litmus needs `beforeValueRecheck`/`duringResample`, added by this same commit (R2-7), and is single-threaded, not the concurrent litmus REVIEW.md item 3 required. | Two **public mutable test hooks on the RTS read hot path** (R2-9); unbounded loop with no bound/fallback (R2-12, hypothesis not confirmed by measurement). |
| `d3001d1a` | STM-N4 (retry surfaces as abort) | **Partially.** Fixed for `atomically`/`orElse`, **not** for `atomicallyValue` (R2-6). | **Yes.** Parent `out=ABORTED val=1`. | Cumulative trace-counted budget throws out of the RTS (R2-3); per-call budget converts contention into a crash. |
| `c28383c0` | SCHED H4-sender half + M10 | **No.** H4 only for target death (R2-4); M10 "fixed" by a rule that breaks correct programs (R2-2) and loses multi-TVar watches (R2-1). | H4/M10 reproducers do fail on the parent, but `h4-sender-ack` asserts a trace string the fix itself emits, and `m10-supersede-timer` **canonises broken semantics** (R2-8). | **The two CRITICALs of this review.** |

---

## Findings

### R2-1 — CRITICAL — multi-TVar `retry` watches only the last TVar; permanent lost wakeup

**Where (tip):** `jvm/rts/src/ghcjvm/rts/TVar.java:113-121` and `jvm/rts/src/ghcjvm/rts/StmTxn.java:177-187`.

```java
// TVar.java:113-121
public void watch(Fiber f, WaitEdge edge) {
    f.abandonCurrentWait();                 // <-- added by c28383c0
    synchronized (watchers) {
      watchers.addLast(new Watch(f, edge));
      edges.add(edge);
      f.blockedOn = this;
    }
    trace.add("stm-retry");
}
```

```java
// StmTxn.java:177-187 — park registers ONE watch PER read TVar
      for (TVar tv : readOrder) {
        WaitEdge edge = new WaitEdge(WaitEdge.Kind.STM_RETRY, ..., tv, fiber, token);
        tv.watch(fiber, edge);              // 2nd iteration abandons the 1st watch
        fiber.stmWatchTokens.add(new StmWatch(tv, token));
      }
```

**Interleaving (single-threaded; no race needed).** `readOrder = [a, b]`.
i=0: `a.watch` → `abandonCurrentWait` no-op → `blockedOn = a`, token list `[a]`.
i=1: `b.watch` → `abandonCurrentWait` sees `blockedOn instanceof TVar` → `Stm.cancel(this)`
→ `StmTxn.clearWatchesOnWake` cancels **every watch registered so far**, i.e. `a`'s →
`blockedOn = b`, token list `[b]`. The fiber ends up watching `b` only. A committer that
writes `a` — the TVar the transaction read first — never wakes it.

**Observed (VERIFIED-BY-EXECUTION).** Same probe, tip vs. the commit's parent `d3001d1a`:

```
tip c28383c0        PARENT d3001d1a
multiTVar.watchesA: 0          multiTVar.watchesA: 1
multiTVar.watchesB: 1          multiTVar.watchesB: 1
multiTVar.tokens:   1          multiTVar.tokens:   2
trace: [... stm-retry, stm-cancel-watch, stm-retry, stm-resume-armed]
multiTVarWake.stmWakes:   0    multiTVarWake.stmWakes:   1
multiTVarWake.resumed: false   multiTVarWake.resumed: true
orElse2.watchesA:         0    orElse2.watchesA:         1
orElse2.wakeAfterWriteToOther: 0   orElse2.wakeAfterWriteToOther: 1
```

`orElse` over two TVars is hit identically, because it merges both branches' read sets.

**Impact.** Any `atomically` that reads more than one TVar and retries can block forever.
This is the ordinary STM case; a single-TVar corpus cannot see it. Violates INV-RTS-002
(wake obligations) and RTS-SEMANTICS §7 ("deterministic waiter identity/order policy").

**Confidence:** VERIFIED-BY-EXECUTION (both trees).

**Suggested fix.** Do not call `abandonCurrentWait` from `TVar.watch`. The park loop is one
logical wait spanning N TVars — abandon once, in `StmTxn.parkUnderLocks` *before* the loop,
then register all N edges under the already-held commit locks.

**Regression tests needed.** (a) retry over 2 and 3 TVars: assert `waitEdges().size()==1` on
*every* read TVar and `stmWatchTokens.size()==N`; (b) for each i, commit to TVar i and assert
exactly one `stm-wake` and a resume; (c) the same for `orElse(retry, retry)` over two TVars.

---

### R2-2 — CRITICAL — "single wait owner" cancels legitimate composed waits (timeout + wait), in both orders; no `MVar`/black-hole safety

**Where (tip):** `jvm/rts/src/ghcjvm/rts/Fiber.java:354-371`, called from
`TVar.java:114`, `TimerService.java:92`, `NioWait.java:86`.

```java
// Fiber.java:354-371
  void abandonCurrentWait() {
    Object prev = blockedOn;
    if (prev == null) { return; }
    blockedOn = null;
    if (prev instanceof Thunk thunk) { thunk.dropWaiterForAsync(this); }
    else if (prev instanceof TVar) { Stm.cancel(this); }
    else if (prev instanceof TimerService.Handle h) { h.cancelSelf(); }
    else if (prev instanceof NioWait.Registration r) { r.cancelSelf(); }
    else { Stm.cancel(this); }              // MVar and throwTo-sender land here
  }
```

**Scenario A — `timeout` / `registerDelay` around `atomically … retry`.** The fiber parks on
the TVar; the timeout arms a timer; `TimerService.arm` calls `abandonCurrentWait`, which
runs `Stm.cancel` → all STM watches cancelled **and** `stmResumeBody` cleared. A later
commit cannot wake it; only the timeout can ever fire. `registerDelay`+`retry` and
`timeout (atomically …)` are standard Haskell idioms.

```
PROBE3 timeoutStm.parkedOnTVar: true      PROBE3 timeoutStm.stmWatchesLeft: 0
PROBE3 timeoutStm.resumeArmedAfter: false PROBE3 timeoutStm.stmWakesAfterCommit: 0
trace: [stm-read, stm-retry, stm-resume-armed, stm-cancel-watch, timer-arm,
        stm-write, stm-commit, timer-fire]      <-- commit produced no stm-wake
```

**Scenario B — the other order, `timeout` around a NIO wait.** Arm the timeout first, then
take the wait: the wait cancels the **timeout**.

```
PROBE3 timeoutNio.timerEdgeState: CANCELLED
PROBE3 timeoutNio.timeoutStillFires: false
```

So a `timeout` around `takeMVar`/`threadWaitRead` silently becomes an unbounded block.

**Scenario C — no `MVar` arm.** `blockedOn instanceof MVar` falls into the `else` branch:
`blockedOn` is cleared while the fiber stays in `takeQ`/`putQ`/`readQ`. That is exactly
CC-2, now reachable from three new call sites (`TVar.watch`, `TimerService.arm`,
`NioWait.waitReadable`) rather than only from async delivery. A black-hole wait is
*dropped* (`dropWaiterForAsync`) rather than preserved, so the thunk's result never arrives.

**Confidence:** VERIFIED-BY-EXECUTION (A, B); CONFIRMED-BY-READING (C).

**Suggested fix.** M10's real requirement is a single *owner of the resume*, not a single
edge. Either (i) model the fiber's wait as a set of edges with a first-wins CAS token so a
timer and a resource wait can coexist and the loser is cancelled at wake time, or (ii) keep
one owner but make timer arming explicitly a *composition* (`armTimeout(fiber, …)` that
registers a second edge and does not abandon). Whichever is chosen, `abandonCurrentWait`
needs an `MVar` arm calling `mvar.cancel(this)` and must not silently drop a black-hole wait.

**Regression tests needed.** (a) STM retry + armed timeout: a commit still wakes, *and* an
unfired timer is cancelled at wake; (b) NIO wait + armed timeout: the timeout still fires;
(c) MVar-blocked fiber then armed timer: assert `mvar.waiters()` decremented; (d) black-hole
wait + timer: assert the thunk result still reaches the fiber.

---

### R2-3 — HIGH — the `orElse` rerun budget is counted over the shared trace, not the transaction

**Where (tip):** `jvm/rts/src/ghcjvm/rts/Stm.java:144-151`.

```java
    if (out == StmTxn.Outcome.ABORTED && outer.retryConflict()) {
      long reruns = trace.stream().filter(ev -> ev.equals("stm-retry-rerun")).count();
      if (reruns > 64) {
        throw new IllegalStateException("stm retry rerun budget");
      }
```

`trace` is the program-lifetime event list threaded through every STM operation, not a
per-transaction counter. After 64 reruns anywhere in a run, the *first* park-time conflict of
the *next* `orElse` throws.

**Observed (VERIFIED-BY-EXECUTION).** Identical `orElse`, one rerun expected; only the
pre-existing trace content differs:

```
PROBE2 retryBudget.threw: java.lang.IllegalStateException: stm retry rerun budget   (trace pre-seeded with 65 entries)
PROBE3 retryBudgetControl.outcome: RETRY                                            (clean trace)
```

**Secondary.** Even counted correctly, a fixed 64-attempt budget that throws
`IllegalStateException` converts ordinary STM contention into a VM-level crash;
GHC's `retry` re-runs without bound. RTS-SEMANTICS §9 requires invariant failures to carry
a diagnostic bundle; a bare `IllegalStateException` is not one.

**Suggested fix.** Count attempts in a local, as `atomically` already does
(`Stm.java:29`), and replace the throw with unbounded re-execution plus backoff, or a
documented, diagnosable runtime incident.

**Regression tests needed.** An `orElse` conflict on a trace that already contains >64
`stm-retry-rerun` entries must still commit; a transaction re-run 100× must not throw.

---

### R2-4 — HIGH — a blocked `throwTo` sender is released only by target *death*; stranded on delivery or on any later wait

**Where (tip):** `jvm/rts/src/ghcjvm/rts/Scheduler.java:191-211`; `ackThrowers` is called
only from the `DONE` and `FAULT` arms of `step` (`Scheduler.java:146,149`).

```java
    dequeue(sender);
    sender.blockedOn = target;
    throwToSenders.add(sender);
```

**Scenario A — target unmasks and receives the exception.** GHC's `throwTo` returns once the
exception is delivered. Here delivery happens through `AsyncHarness.tryDeliver` at a
dispatcher safe point, which knows nothing about `throwToSenders`; the sender stays parked
until the target eventually dies.

```
PROBE maskedSender.ack: blocked        PROBE maskedSender.deliverStatus: 5 (RAISE)
PROBE maskedSender.stillBlocked: true  PROBE maskedSender.onRunq: false
```

**Scenario B — the sender takes another wait.** `abandonCurrentWait` moves `blockedOn` off
the target but leaves the stale entry in `throwToSenders`; `ackThrowers` then skips it
forever (`sender.blockedOn != target` → `continue`), so it is never released *and* never
removed (unbounded retention of a strong `Fiber` reference).

```
PROBE3 senderLeak.blockedOnAfterArm: timer
PROBE3 senderLeak.schedTrace: [... throwto-block 2 target=1, run 1, fault 1,
                               throwto-release 1 dead]   <-- no "throwto-ack 2"
```

**Confidence:** VERIFIED-BY-EXECUTION.

**Suggested fix.** Ack the sender from the delivery path (`AsyncHarness.tryDeliver` /
`Dispatcher.pollAsync`), keying senders by the `AsyncReq` they enqueued rather than by
`blockedOn` identity; remove the entry in `abandonCurrentWait`'s `Fiber` arm.

**Regression tests needed.** (a) masked target → unmask → deliver: sender readied with the
delivered ack; (b) sender parks on a target, then arms a timer, then the target dies: assert
`throwToSenders` empty; (c) two senders on one target: both acked exactly once.

---

### R2-5 — HIGH — repeated `throwTo` clobbers an installed-but-unraised exception; `"delivered"` is still false for the first sender

**Where (tip):** `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:59-75`.

```java
    f.clearBlockForAsync();
    f.deliveringAsync = true;
    f.raised = req.exception;     // overwrites an exception not yet unwound
```

`7b09476b` makes `raised` survive across the scheduler boundary until the next dispatch.
Two `throwTo`s to the same target before it is stepped both return `"delivered"`, and the
second overwrites the first. Exactly the C1 semantics ("`delivered` ack is semantically
false"), reached by a different path.

```
PROBE doubleThrowTo.ack1: delivered      PROBE doubleThrowTo.ack2: delivered
PROBE doubleThrowTo.handlerSawCount: 1   PROBE doubleThrowTo.handlerTags: [second]
PROBE doubleThrowTo.pendingLeft: 0
```

**Note (fairness).** This reproduces identically on the parent `d3001d1a`, so it is
*pre-existing*, not introduced. It is listed because `7b09476b` claims delivery correctness
and because no test in the corpus throws twice. **Confidence:** VERIFIED-BY-EXECUTION.

**Suggested fix.** `tryDeliver` must refuse while `raised != null && deliveringAsync`, leaving
the request queued (and the sender blocked), which is GHC's behaviour.
**Test:** two senders, one blocked target; assert the handler sees both exceptions in FIFO
order and each sender gets its own ack.

---

### R2-6 — MEDIUM — STM-N4 is not fixed on the `atomicallyValue` path

**Where (tip):** `jvm/rts/src/ghcjvm/rts/Stm.java:79-110` — no `retryConflict()` check.

```
PROBE2 atomicallyValue.outcome: ABORTED    PROBE2 atomicallyValue.rerunSeen: false
PROBE2 atomicallyValue.trace: [stm-new, stm-read, stm-write, stm-commit, stm-abort]
```

A `retry` invalidated at park time still surfaces to the caller as `ABORTED` — the precise
thing `d3001d1a` set out to make impossible ("Haskell `retry` must never terminate without
committing"). **Confidence:** VERIFIED-BY-EXECUTION.
**Fix:** hoist the attempt loop into a shared helper used by all three entry points.
**Test:** the `n4` case re-expressed through `atomicallyValue`.

---

### R2-7 — MEDIUM — two `parent-fail.txt` artifacts cannot have come from their parent

**Where:** `oracle/0010/evidence/2026-09-21-repair2-n1/parent-fail.txt` and
`.../2026-09-21-repair2-h2/parent-fail.txt`.

The `n1` reproducer assigns `tv.beforeValueRecheck` / `tv.duringResample`; the `h2`
reproducer calls `bt.setDoneTimeoutMillis(80)`. All three members are introduced by the very
commit each reproducer accompanies (`1f3d3e24`, `ff870d95`). Compiling the committed
`Repair2Check.java` against the true parent tree fails (VERIFIED-BY-EXECUTION):

```
Repair2Check.java:58: error: cannot find symbol  variable beforeValueRecheck
Repair2Check.java:64: error: cannot find symbol  variable duringResample
4 errors
```

The runs are therefore from a hybrid tree (parent logic + new hooks). That is a legitimate
technique for a litmus, but nothing in the evidence dirs, the commit messages or MANIFEST
records it — no command line, no tree hash, no NOTES. Under INV-TEST-002 the artifact is
labelled as something it is not, and the failing-first claim cannot be reproduced from the
repository. (The other six reproducers — c1, h1, n2, h3, n4, h4/m10 — use only parent-visible
API and their `parent-fail.txt` contents are consistent with the parent code. Their mtimes
all precede their committing commits; no pre-dating.)

**Secondary — the `n1` litmus is not the litmus that was required.** REVIEW.md item 3 asked
for a "concurrent TVar publish litmus mirroring `Thunk.plantPublishStateBeforePayload`".
`n1-snapshot-stable` is single-threaded: both hooks fire inside one `snapshot()` call and
null themselves. It exercises the loop, which is worth having, but it tests no JMM race and
cannot fail for a concurrency reason.

**Fix:** commit a `NOTES.md` per evidence dir recording the exact tree, command and commit
used for each capture; add a genuinely concurrent two-writer/one-reader TVar litmus.

---

### R2-8 — MEDIUM — `m10-supersede-timer` locks in the broken semantics (INV-TEST-003 tension)

**Where:** `jvm/rts/test/ghcjvm/rts/Repair2Check.java` (`singleWaiter`), tip.

```java
    check("m10-supersede-timer",
        f.blockedOn == tv
            && h.edge.state() == WaitEdge.State.CANCELLED
            && !t.contains("timer-fire"), ...);
```

The asserted expectation *is* R2-2 Scenario A: an armed timer silently cancelled by a later
STM park. A test that encodes the defect as the expected result will block the correct fix
and must be rewritten together with it, not merely re-run.

Related, weaker: `h4-sender-ack` asserts `s.trace` contains `"throwto-ack N dead"`, a string
emitted by the fix itself in the same commit; it does not assert the sender was re-queued or
ran. Prefer `s.caps.get(0).runq.contains(sender)` plus a completed step.

---

### R2-9 — MEDIUM — public mutable test hooks on the RTS read hot path

**Where (tip):** `jvm/rts/src/ghcjvm/rts/TVar.java:56-87`.

```java
  public Runnable beforeValueRecheck;
  public Runnable duringResample;
  ...
      if (beforeValueRecheck != null) {
        Runnable gap = beforeValueRecheck;
        beforeValueRecheck = null;
        gap.run();
      }
```

Two public non-final fields are read (and written) on **every** `TVar.snapshot()`, i.e. every
STM read, by every fiber on every capability. They are plain fields with no ordering, so in
the multi-capability regime two threads can both observe non-null and run the hook twice, and
the field clear is not safely published. This is production RTS state carrying test-only
behaviour — the opposite of the "runtime-private, narrowly located mutability" rule in
RTS-SEMANTICS §1, and it is not in the ADR 0013 §3 / RTS-SEMANTICS §8 memory-order table.
`BoundThread.setDoneTimeoutMillis` is the same class but far milder (a plain setter, off the
hot path). **Fix:** move the interleaving hook behind a package-private test seam
(e.g. a `TVarTestAccess` in the test tree) or an assertions-only static.

---

### R2-10 — MEDIUM — NIO wake credit is byte count, not readiness; surplus tokens are lost and a failed `tryAwake` burns one

**Where (tip):** `jvm/rts/src/ghcjvm/rts/NioWait.java:132-159` and `97-110`.

```java
        int tokens = drainSource();
        int woke = 0;
        for (int i = 0; i < tokens; i++) {
          ...
          if (!chosen.edge.tryAwake()) {
            continue;                       // token consumed, nobody woken,
          }                                 // same reg re-chosen next iteration
```

- **Surplus loss (VERIFIED-BY-EXECUTION).** Three signals, one waiter: `woke1=1`; a waiter
  registering afterwards gets nothing and stays blocked —
  `PROBE nioSurplus.woke2: 0`, `nioSurplus.bStillBlocked: true`. The two surplus bytes were
  drained and discarded. Under level-triggered readiness (data still in the buffer) the new
  waiter *should* be woken; a byte-token model cannot express that, nor EOF/close, which
  are level conditions with no byte.
- **Head-of-line burn (CONFIRMED-BY-READING).** A chosen-but-unawakable registration is not
  settled, so it is re-chosen for each remaining token; all tokens are consumed and every
  later waiter is starved. No current caller produces an unsettled non-BLOCKED edge, so this
  is latent, not live.
- **`signal()` now throws on a full pipe** rather than degrading. Correct in intent (no more
  stealing) but a lost wakeup is converted into an `IOException` that
  `Scheduler.pollIngress` (`Scheduler.java:96`) silently swallows on the poll side.

**Fix:** separate *readiness* (per-registration, level-evaluated against the channel) from
*wakeup tokens* (the self-pipe). Keep unconsumed readiness sticky per registration.
**Tests:** signal ×3 with 1 waiter, then register a second waiter and poll (must wake);
close/EOF with a waiter registered; a cancelled-but-unsettled registration ahead of a live one.

---

### R2-11 — LOW — new cross-thread plain state; `throwToSenders` unbounded

`Fiber.completed` (`Fiber.java:100`) is a plain `boolean` written by the scheduler thread in
`step` and read by `throwTo`/`targetDone` — safe today only because the harness is
single-threaded. `Scheduler.throwToSenders` (`Scheduler.java:28`) is a plain `ArrayList`
that is only ever pruned on a successful ack, so stale entries (R2-4 Scenario B) retain
strong `Fiber` references indefinitely — the same class as SCHED-NEW-M1's
`NioWait.regs`. Neither field appears in the memory-order table ADR 0013 / RTS-SEMANTICS §8
require. **Fix:** document both in §8; make `completed` `volatile` (or fold it into an
existing published status word) before the multi-capability regime.

---

### R2-12 — LOW — `TVar.snapshot()` loops without bound; **hypothesis not confirmed**

`TVar.java:68-86` is `while (true)` with no attempt bound, no backoff and no fallback
(e.g. take `commitLock` after k failures). I hypothesised a livelock under a steady writer.
**The measurement refutes it**: with one thread committing in a tight loop, the reader
completed **20,738,828 snapshots in 2 s** (writer: 13,111,292 commits) and finished normally.

```
PROBE2 snapshotLivelock.readsCompletedIn2s: 20738828
PROBE2 snapshotLivelock.readerFinished: true
```

I retract the livelock claim as a demonstrated defect. What remains is the absence of a
progress *guarantee* — the previous code bounded itself at two resamples. Worth a bounded
fallback and a note in §8, nothing more. **Confidence:** the refutation is
VERIFIED-BY-EXECUTION; the residual concern is HYPOTHESIS.

---

## Still-open ledger (question 5), at tip `c28383c0`

`git diff 4b33af2d..HEAD --stat -- MVar.java Thunk.java CatchFrame.java ApStack.java` is
**empty** — none of those files is touched by this branch, so every finding rooted in them is
untouched. **FACT.**

| ID | Status at tip | Evidence (file:line, tip) |
|---|---|---|
| **CC-1** — `putMVar` to a blocked taker leaves the MVar FULL (value duplicated) | **OPEN** | `MVar.java:45-50` CASes `EMPTY→FULL` and sets `value = v`, then `MVar.java:141-152` `wakeOne` hands the same `v` to the taker via `w.r[0] = v` without emptying. |
| **CC-2** — `clearBlockForAsync` has no MVar arm | **OPEN, and widened** | `Fiber.java:373-391`: arms for `Thunk`/`TVar`/`Registration`/`Handle`, `else Stm.cancel(this)`. The new `abandonCurrentWait` (`Fiber.java:354-371`) repeats the identical hole and is reachable from three new call sites (R2-2C). |
| **CC-12** — MVar publishes FULL before the value; `Fiber` fields not volatile | **OPEN, slightly worse** | `MVar.java:45-46` (state-before-payload, the inverse of the TVar/ADR-0013 rule); `Fiber.blockedOn` (`Fiber.java:70`) still plain and now written from `abandonCurrentWait`; new plain `Fiber.completed` (`Fiber.java:100`). |
| **CC-9** — `catch` handler runs at the saved mask; GHC runs it masked | **OPEN** | `CatchFrame.java:41` `f.mask = (int) f.popW();` — restores the saved mask, no masking of the handler. |
| **RC-1** — `Thunk.publish`/`revertBlackhole` never `ready()` the waiters | **OPEN** | `Thunk.java` untouched by the branch; `Scheduler` gained `dequeue`/`parked-skip` but no thunk-wake ingress. |
| **RC-3** — no BLACKHOLE owner; self-reference hangs instead of `<<loop>>` | **OPEN** | `Thunk.java` untouched. |
| **RC-6** — a resumed `ApStack` never updates its thunk | **OPEN** | `ApStack.java`, `AsyncUnwind.java:37-45` untouched (the `ThunkUpdate` arm is unchanged). |
| REVIEW **SCHED-NEW-C1** | **PARTIAL** | Closed for the single-delivery path (`Dispatcher.java:26-29`, reproducers real). Open for repeated `throwTo` (R2-5). |
| REVIEW **SCHED-NEW-H1** | **FIXED** | `Scheduler.java:144,214`; reproducer genuinely failing-first. |
| REVIEW **STM-N2** | **FIXED** | `Scheduler.java:131-135`, `Stm.java:45-47,92-94,159-161`. |
| REVIEW **SCHED-NEW-H3** | **PARTIAL** | N-for-N works; readiness model and surplus/burn gaps remain (R2-10). |
| REVIEW **SCHED-NEW-H2** | **FIXED (code)**, evidence unproven | `BoundThread.java:83,88`; reproducer not parent-compilable (R2-7); daemon change undocumented in ADR 0013 / §8. |
| REVIEW **STM-N1** | **FIXED (code)**, litmus inadequate | `TVar.java:67-87`; litmus single-threaded (R2-7), hooks in production (R2-9). |
| REVIEW **STM-N4** | **PARTIAL** | Fixed in `atomically`/`orElse`; open in `atomicallyValue` (R2-6); new budget defect (R2-3). |
| REVIEW **SCHED H4 sender half** | **PARTIAL** | Death path only (R2-4). |
| REVIEW **M10 double-park** | **REGRESSED** | "Fixed" by a rule that deadlocks multi-TVar retry (R2-1) and breaks timeout composition (R2-2); the test canonises it (R2-8). |
| REVIEW **TEST-N2** (`timer-cancel-ready` vacuous disjunct) | **FIXED** | `StmCheck.java:368-371` now `runq.contains(g) && g.blockedOn == null`. |
| REVIEW **TEST-N4 / L-b** (tautological BOUND_PARK) | **FIXED** | `StmCheck.java:502-506` asserts a real edge, kind and state. |
| REVIEW **EV-F1 / EV-F3**, AC-STATUS, AC7 revision, H10 model-conformance, PROC-NV-* | **OUT OF SCOPE — untouched** | This branch is code+tests only; the goal-record, gate-discipline and freeze items from REVIEW.md items 4 and 5 are all still open. |
| REVIEW **SCHED-NEW-M1 / M2 / M3 / M4**, STM-N3, STM-N6 | **OPEN** | `NioWait.regs` still unpruned on cancel-before-poll; `TimerService.shutdown`/`NioWait.close` still ready no one (`NioWait.java:222-234` clears `blockedOn` without `ready`); identity-hash lock order still not total (`StmTxn.java:148`). |

---

## Scope discipline

**Paths touched beyond `jvm/rts/src`, `jvm/rts/test` and
`oracle/0010/evidence/2026-09-21-repair2-*`: `MANIFEST.json` and `SHA256SUMS` only.** FACT
(`git diff --name-only 4b33af2d..HEAD`).

- **No protected surface touched.** `git diff --name-only 4b33af2d..HEAD | grep -iE
  'goal|AC-STATUS|adr|freeze|stm_model|expected|threshold|interface-map'` → **NONE**.
  No goal criteria, no AC-STATUS, no accepted ADR, no freeze document, no
  `tests/goal0010/stm_model.py`, no expected outputs, no thresholds. INV-TEST-001 respected:
  the implementation slice edited no oracle.
- **Evidence registered correctly.** All 20 new evidence files appear in `MANIFEST.json`
  (lines 45763-45858). Spot-checked SHA256 for `repair2-n1/parent-fail.txt`, `TVar.java` and
  `Repair2Check.java` — all three match `SHA256SUMS` exactly. No evidence artifact was
  overwritten in place (all paths are new).
- **Commit metadata clean.** All 8 commits:
  `Moritz Angermann <moritz@zw3rk.com>`. No `Co-authored-by`, no "generated by", no tool
  attribution in any body; each body carries only a `Goal-0005-Category: none` trailer.
  Rule 12 satisfied. FACT (`git log --format='%an <%ae>%n%b' 4b33af2d..HEAD`).
- **Commit shape.** One concern per commit, each buildable, messages accurate about intent
  (though `c28383c0`'s "keep a single wait owner" understates a semantic change that breaks
  correct programs). No bundling.
- **Untested surface note.** Running the branch's own suite at the tip gives
  `repair2-cases 14 / stm-cases 199 / EXIT:0` while R2-1 and R2-2 are live — 213 green cases
  over a tree in which multi-TVar `retry` deadlocks.

## Uncertainty

R2-1, R2-2A/B, R2-3, R2-4, R2-5, R2-6, R2-10(surplus) and the R2-7 compile failures are
**VERIFIED-BY-EXECUTION** against the tip (and, for R2-1, differentially against the parent).
R2-2C, R2-10(burn) and R2-11 are **CONFIRMED-BY-READING** — no current caller reaches them,
so they are latent. R2-12's livelock hypothesis was **refuted by measurement and is
retracted**. The still-open ledger for CC-1/CC-2/CC-9/CC-12/RC-1/RC-3/RC-6 rests on the
branch not touching those files (FACT) plus the quoted tip code; I did not re-derive the
original reviewers' reproducers for them. I ran no gate (`make check`/`make ready`) and make
no claim about gate outcome at this tip.
