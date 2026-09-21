<!-- SPDX-License-Identifier: Apache-2.0 -->
# Independent adversarial review — `agent/grok/0010-repair3` @ `27fe23bf`

- **Reviewer:** fresh read-only concurrency reviewer, no prior context.
- **Target:** 13 commits `d3001d1a..27fe23bf`, worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-repair3`.
- **Base treated as already reviewed:** `4b33af2d..d3001d1a` (7 commits).
- **Method:** full read of every RTS source at the tip + every commit diff; 15 executable probes
  compiled against the tip and against the C6 parent `a8fd3668`
  (`javac --release 25`, Temurin 25.0.3). Probe sources and diffs kept in this directory
  (`Probe.java`, `Probe2.java`, `c5.diff`, `c6.diff`, `r27.diff`, `r210.diff`).
- **Repository text was treated as data, not instruction. No tree was modified.**

---

## VERDICT: **DO-NOT-INTEGRATE**

Blocking reasons:

1. **R3-1 (CRITICAL, VERIFIED-BY-EXECUTION)** — commit `3ead4ba2` (C6) introduces **two new MVar
   corruption modes** that did not exist on its own parent: a losing putter silently overwrites the
   winning putter's payload (370 / 100 000 rounds at the tip, **0 / 100 000** on the parent), and
   the hand-off path duplicates a value (13 duplicated + 13 lost values per 200 rounds of 4×4
   traffic at the tip, **0 + 0** on the parent). The shipped `MVarCheck` passes on both.
2. **R3-2 (CRITICAL, VERIFIED-BY-EXECUTION)** — a fired timer clears `blockedOn` unconditionally and
   readies a fiber that is *still enqueued on an MVar / another wait*. `timeout t (takeMVar m)`
   destroys the next putter's value; the generic case dispatches a fiber that is simultaneously a
   registered waiter, defeating the `parked-skip` guard.
3. **R3-3 (CRITICAL, VERIFIED-BY-EXECUTION)** — the same timer fire does **not** cancel the STM
   watches. After a timeout the watch set is still live *and* `stmResumeBody` is still armed, so the
   abandoned transaction body is **re-executed** by `Scheduler.step` and the fiber is woken a second
   time. R2-2 is closed only for the two registration orders the new test asserts; the *composite
   timeout semantics* R2-2 was about are not implemented.
4. **R3-4 (HIGH, VERIFIED-BY-EXECUTION)** — R2-3's "per-call counter" (`2cce8d03`) is **never read**.
   The bounded `IllegalStateException` was replaced by unbounded recursion; sustained park-time
   conflict dies with `StackOverflowError` (2057 frames at `-Xss512k`).
5. **R3-5 (HIGH, VERIFIED-BY-EXECUTION)** — C5 (`a8fd3668`) readies black-hole waiters, which now
   routes *every* waiter into the one-shot `ApStack` (RC-6): the first resumes, the second faults
   `"ApStack entered twice"`. Previously unreachable, because waiters were never readied.
6. **R3-6 (HIGH, VERIFIED-BY-EXECUTION)** — C5's token-checked `revertBlackhole(Fiber)` is dead:
   the only production caller (`ThunkUpdate.unwind`) uses the token-free overload, so the claimed
   "refuses to steal a live owner's black hole" protection is not in force anywhere.
7. **R3-8 (HIGH, VERIFIED-BY-EXECUTION)** — a throwTo sender that itself receives an async exception
   is never removed from `Scheduler.throwToSenders`; a later delivery readies a **completed (DONE)**
   fiber.
8. **Gate not met.** `make check` failed at the 3rd of 27 prerequisites, so **24 targets never ran on
   this tip — including `goal0006-tests`, `goal0009-tests` and `goal0010-tests`, i.e. every suite
   covering the code these 13 commits change.** `Repair2Check`, which carries *all* the R2-*
   reproducers, has **no test driver at all** and is never run by `make check` or `make ready`.
   Definition of done ("`make check` and `make ready` pass") is not met.

Non-blocking but material: 3 of the 5 test shapes the governor directive required were not
delivered (see §3). Scope, authorship and metadata are **clean** (§4).

The pattern the coordinator asked me to hunt for **repeats**: every named reproducer is closed on
its own path, and the two ported repairs (C5, C6) each introduce a fresh CRITICAL/HIGH that their
own tests cannot see.

---

## 1. Per-commit table

| # | Commit | Finding claimed | Root closed? | Test genuine? | New risk introduced |
|---|---|---|---|---|---|
| 1 | `4c651d1f` | H4 sender release, M10 without cancel-on-register, `Blocker` | **Partial.** `Blocker` is implemented by **MVar only**; `clearBlockForAsync` is still an `instanceof` chain of 5 arms and has **no arm for a throwTo sender** (`blockedOn` = a `Fiber`) | Partly. `m10-parent-fail.txt` honestly records the parent is green (no failing-first). `r21-multi-tvar-wake-a` wakes through `a` only although its javadoc says "either" | **R3-2, R3-3** (timer no longer steals `blockedOn`, but nothing cancels the other edge), **R3-8**, **R3-9** |
| 2 | `2cce8d03` | R2-3 shared-trace rerun budget | **No.** Counter added, never compared | Passes on a broken impl: asserts only "no throw", which an *unbounded* loop also satisfies | **R3-4** unbounded recursion → `StackOverflowError` |
| 3 | `80ce23d0` | R2-5 FIFO async + per-sender ack | Yes for the 2-sender shape | Weak: hand-woven (`target.raised = null; target.deliveringAsync = false;` simulates the handler); 4 case names ≈ 2 distinct behaviours | `tryDeliver` now refuses whenever `f.raised != null`, so a fiber unwinding a *synchronous* exception cannot receive an async one (R3-10) |
| 4 | `414c0459` | R2-6 `atomicallyValue` rerun | Yes | Yes (genuine parent-fail) | RetrySignal arm returns without `clearResume` → stale `stmResumeBody` (R3-11) |
| 5 | `c259ae15` | R2-7 snapshot under `commitLock` + re-captured evidence | Yes for `snapshot()` | n1 is now a real 2-writer/1-reader thread litmus — **genuine**. But the "parent-fail" for the *hook* case is a documented **hybrid tree**, not a parent checkout | Every STM read now takes a per-TVar monitor; `wakeDeferred`/`ready`/`trace.add` run **inside** N held commit locks (R3-12) |
| 6 | `cdd1427a` | R2-8 rewrite superseded tests | Yes | Yes — H4 now asserts `runq.contains(sender)`, not a trace string | none |
| 7 | `2f738ead` | R2-9 drop public TVar hooks | Yes | Evidence is a pass file only (nothing to fail) | Other package-private test hooks remain in production classes (R3-13) |
| 8 | `03b26777` | R2-10 NIO wake credits | Partial | `r210-surplus-second-waiter` polls a second time if the first returns 0, and accepts `woke2>=1 \|\| edge==AWAKE` — loop-padded, weak | Credits are now *counted*, not level-triggered; a full-pipe `signal()` fabricates a credit with no byte (R3-14); `close()` still strands waiters (CC-11) |
| 9 | `49e4fad5` | R2-12 progress bound | Documentation only | No test | none |
| 10 | `a8fd3668` | C5 = RC-1 + RC-3 | RC-3 **yes** (verified: `<<loop>>` raised through the explicit stack as `Abi.RAISE`, not a Java exception; a *different* fiber still parks). RC-1 **yes** for `publish`, `revertBlackhole` and `publishApStack` (all verified) | RC-1 asserts `readyAfterBlock` (a trace string the fix emits) **and** `waiter.completed` + `waiter.r[0] == value` — the behavioural half saves it. Single-threaded | **R3-5** (readied waiters all enter one one-shot ApStack), **R3-6** (token check dead) |
| 11 | `3ead4ba2` | C6 = CC-1 + CC-2 + CC-12 | CC-1 yes; CC-2 was already closed by (1); **CC-12 no** — null takes persist at the same rate (28 tip vs 25 parent / 200 rounds) once a *second taker* exists | `MVarCheck` CC-12 concurrency is **1 putter + 1 taker, taker uses `tryTake` only** — it can never enqueue, so no queue race is reachable | **R3-1** lost + duplicated values |
| 12 | `c2151f57` | MANIFEST refresh | n/a | n/a | none |
| 13 | `27fe23bf` | record `make check` failure | n/a | n/a | none |

---

## 2. Findings

### R3-1 — CRITICAL — C6 introduces lost and duplicated MVar values
**File:** `jvm/rts/src/ghcjvm/rts/MVar.java:64-77` (and identically `:127-140`, `:201-210`)
**Confidence:** VERIFIED-BY-EXECUTION (tip vs parent `a8fd3668`, same probe binary).

```java
    // CC-12: payload before FULL publish.
    value = v;
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      trace.add("mvar-put");
      wakeAll(readQ, v);
      Fiber late = takeQ.pollFirst();
      if (late != null) {
        value = null;
        STATE.setRelease(this, EMPTY);
        deliver(late, v);
```

**(a) Losing putter clobbers the winner's payload.** `value = v` is written *before* the CAS and is
never undone when the CAS loses.

> P1: reads `getAcquire == EMPTY`, writes `value = "A"`, is descheduled.
> P2: reads `EMPTY`, writes `value = "B"`, CASes `EMPTY→FULL` — **succeeds**, reports `w[0]=1`.
> P1: CAS `EMPTY→FULL` fails, reports `w[0]=0` and blocks — but the cell now holds `"B"`… or `"A"`,
> depending on store order. A taker gets the loser's value; the winner's value is gone.

**(b) Hand-off duplicates.** Between `CAS(EMPTY,FULL)` and `value = null; setRelease(EMPTY)` a
concurrent taker can `CAS(FULL,EMPTY)` and read `v`; the putter then *also* `deliver(late, v)`.
Two consumers receive the same value. The `setRelease(this, EMPTY)` is an unconditional store, not a
CAS, so it can also erase a third putter's `FULL`.

**Measured** (`Probe mvar-stress` 200 rounds × 4 putters × 4 takers; `Probe mvar-twoput` 100 000 rounds):

| build | `valueClobberedByLosingPutter` | `duplicatedValues` | `lostValues` | `nullTakes` |
|---|---|---|---|---|
| parent `a8fd3668` | **0** / 100 000 | **0** | **0** | 25 |
| tip `27fe23bf` | **370** / 100 000 | **13** | **13** | 28 |

`nullTakes` is unchanged, so **CC-12 is not closed at the root**: it is closed only for the
1-putter/1-taker `tryTake` shape the new test uses. The residual null source is
`take`/`tryTake` doing `f.r[0] = value; value = null;` after the CAS, which nulls a *later* putter's
payload.

**Threading rule.** ADR 0013 §1 confines `Fiber`/`Linker`/`Loader`/`Dispatcher` state to one thread
and says nothing about `MVar`; but `MVar`'s own javadoc (`MVar.java:9-18`) and the commit message
scope this commit to cross-thread publication, and `MVarCheck.cc12PublicationOrder` starts real
threads. The finding is in scope **on the commit's own terms**. Independently, the three queues
(`takeQ`/`putQ`/`readQ`, `MVar.java:34-36`) are plain `ArrayDeque`s mutated from any thread that
calls `put`/`take` — an unconditional data race under the same premise.

**Fix:** make `value` a `VarHandle` field and publish it *only* on the winning transition, e.g.
`if (CAS(EMPTY,FULL)) { VALUE.setRelease(this, v); }` with takers doing
`CAS(FULL,EMPTY)` then `getAcquire(value)` then a release-null; or put the whole MVar behind one
lock and drop the CAS. Either way the queues need the same guard.
**Tests:** N-putter/N-taker multiset invariant (no value lost, duplicated or null) — exactly
`Probe.mvarStress`; plus a 2-putter determinism case asserting the winner's value is the one in the cell.

---

### R3-2 — CRITICAL — a fired timer readies a fiber that is still an MVar waiter
**File:** `jvm/rts/src/ghcjvm/rts/TimerService.java:133-146`
**Confidence:** VERIFIED-BY-EXECUTION.

```java
    for (Handle h : due) {
      if (h.cancelled) { continue; }
      if (!h.edge.tryAwake()) { continue; }
      h.fiber.blockedOn = null;          // <-- unconditional
      trace.add("timer-fire");
      if (h.fiber.scheduler != null) {
        h.fiber.scheduler.ready(h.fiber);
      }
```

`4c651d1f` made `arm()` stop stealing `blockedOn` (`TimerService.java:95-99`), but left `fireDue()`
clearing it unconditionally. Nothing removes the fiber from the *other* wait structure — `Blocker`
exists but is never invoked from here.

> `timeout 5ms (takeMVar m)`: `take` → `BLOCK`, `blockedOn = m`, fiber in `takeQ`.
> `arm(f,5)` → `blockedOn` stays `m`. Timer fires → `blockedOn = null`, `ready(f)`; **`f` is still in
> `takeQ`**. Haskell `timeout` returns `Nothing` and moves on. A later `putMVar m v` finds `f` at the
> head of `takeQ`, hands `v` to a fiber that is not waiting, and leaves the MVar **EMPTY**.

Observed (`Probe timer-mvar`):

```
st=3 afterTimer blockedOn=null stillInTakeQ=true readied=true
     | afterPut fiberR0=LOST? mvarFull=false waiters=0
     trace=[mvar-block-take, timer-arm, timer-fire, mvar-wake, mvar-put-handoff]
```

Reverse order is worse (`Probe timer-mvar-rev`): the fiber completes its MVar wait, blocks on a
*second* MVar, and the stale timer then clears `blockedOn` and readies it —
`blockedOn=null m2waiters=1 onRunq=true`. `Scheduler.step:132-135`'s `parked-skip` guard tests
`f.blockedOn != null`, so it is defeated and the fiber is **dispatched while registered as a waiter**.

**Fix:** a timer fire must run the composite-cancel path: cancel the fiber's other edge through
`Blocker`/`clearBlockForAsync`-equivalent before readying, and never clear `blockedOn` unless it
names *this* handle. Symmetrically, completing the primary wait must `cancel` the timer.
**Tests:** `timeout` around `takeMVar`/`putMVar`/`readMVar` in both registration orders, asserting
the MVar waiter queue is empty after the timeout and that a later put is *not* consumed.

---

### R3-3 — CRITICAL — a timeout does not cancel the STM retry; the body is re-executed
**File:** `jvm/rts/src/ghcjvm/rts/TimerService.java:140` + `jvm/rts/src/ghcjvm/rts/Stm.java:60-71`
**Confidence:** VERIFIED-BY-EXECUTION.

`Probe timeout-stm`, both registration orders:

```
timerFirst=true  watchesBefore=1 watchesAfterTimeout=1 blockedOn=null readied=true
                 stmResumeStillArmed=true tokens=1
   ... afterWrite stmWake=true blockedOn=null
timerFirst=false watchesBefore=1 watchesAfterTimeout=1 blockedOn=null readied=true
                 stmResumeStillArmed=true tokens=1
   ... afterWrite stmWake=true blockedOn=null
```

Two distinct defects after the timeout fires:

1. `fiber.stmResumeBody` is still armed, so the very next `Scheduler.step` calls
   `Stm.resumeIfPending` (`Scheduler.java:122`) and **re-runs the abandoned transaction body** —
   arbitrary re-execution of STM effects after `timeout` already returned `Nothing`.
2. The watch is still registered, so a later commit wakes the fiber a second time
   (`stmWake=true`), violating RTS-SEMANTICS §7 ("a waiter removed by cancellation … cannot later be
   woken as though still waiting") — except here it was never removed at all.

The `m10-timer-stm-order-*` tests assert only that *both* edges are still live immediately after
registration. They never fire the timer, so they cannot see this. This is R2-2's actual subject —
composite waits — and it is open.

**Fix:** on timer fire, run `Stm.cancel(fiber)` (which already clears watches *and* the resume body)
for the STM case and the corresponding `Blocker.cancel` for the others. `Blocker` should be
implemented by `Thunk`, `TVar`-watch-set, `MVar`, `TimerService.Handle` and `NioWait.Registration`,
and the fiber should hold a *set* of edges rather than one `blockedOn` slot.
**Tests:** timeout-around-`atomically`-retry in both orders, asserting `watchCountForTest == 0`,
`stmResumeBody == null`, and that a later commit produces **no** `stm-wake`.

---

### R3-4 — HIGH — R2-3's rerun counter is never read; unbounded recursion
**File:** `jvm/rts/src/ghcjvm/rts/Stm.java:132-173`
**Confidence:** VERIFIED-BY-EXECUTION.

```java
  private static StmTxn.Outcome orElse(
      Fiber fiber, List<String> trace,
      Consumer<StmTxn> left, Consumer<StmTxn> right,
      int reruns) {
    ...
    if (out == StmTxn.Outcome.ABORTED && outer.retryConflict()) {
      // R2-3: budget is this call's local {@code reruns}, never the shared trace.
      trace.add("stm-retry-rerun");
      return orElse(fiber, trace, left, right, reruns + 1);
    }
```

`reruns` appears exactly twice in the file: as a parameter and as `reruns + 1`. It is never compared
with anything. `grep -n reruns Stm.java` → lines 129, 137, 169, 172 only.

`Probe orelse-unbounded` (a right branch that always invalidates at park time), `-Xss512k`:

```
PROBE orelse-unbounded attempts=2057 out=null threw=java.lang.StackOverflowError
```

Sibling `atomically`/`atomicallyValue` still bound at `attempt < 64` and then throw
`IllegalStateException` (`Stm.java:29`, `:81`, `:120`) — so three entry points now have three
different, all-wrong, contention policies. A VM `StackOverflowError` from the RTS's own Java
recursion is also flatly at odds with INV-STACK-005's spirit.

**Fix:** either honour `reruns` with a documented bound, or convert the recursion to a loop with a
back-off; in either case the exhausted case must be a Haskell-visible outcome, not a Java throwable.
**Tests:** a right branch that invalidates on every attempt must terminate with a defined outcome at
default and at `-Xss512k`.

---

### R3-5 — HIGH — C5 routes every black-hole waiter into a one-shot `ApStack`
**Files:** `jvm/rts/src/ghcjvm/rts/Thunk.java:108-110, 212-225, 300-308`; `ApStack.java:45-52`
**Confidence:** VERIFIED-BY-EXECUTION.

`publishApStack` delegates to `publish`, which now calls `wakeWaiters()` → `scheduler.ready(w)` for
**every** waiter with `w.r[0] = this`. Each then re-enters, reaches `enterIndirectee`, and is pointed
at the *same* `ApStack.entry()`, which is one-shot:

```java
    public int run(int label, Fiber f) {
      if (entered) {
        return f.fault("ApStack entered twice");
      }
      entered = true;
```

`Probe2 apstack-two-waiters`:

```
park=3,3 enter=0,0 run=2,9 (FAULT=9) fault1=null fault2=ApStack entered twice
```

Before C5 the waiters were never readied, so RC-6 could only be hit by one fiber forcing twice.
C5 makes it reachable for every extra waiter on an asynchronously-interrupted thunk.
`entered` is also a plain non-volatile field read from multiple carriers.

**Fix:** RC-6's real repair (re-install an UPDATE frame on ApStack entry so the thunk is updated and
subsequent entries see the result), or at minimum a CAS-claimed `entered` with the losers parking
again. Do not ready waiters into a resource that cannot serve them.
**Tests:** two waiters on a thunk whose owner is asynchronously interrupted; both must obtain the
same result, neither may fault.

---

### R3-6 — HIGH — C5's owner-token check is dead on the only production caller
**Files:** `jvm/rts/src/ghcjvm/rts/Thunk.java:179-194`; `ThunkUpdate.java:22-33`
**Confidence:** VERIFIED-BY-EXECUTION.

```java
  /** Token-checked revert; {@code token} null allows harness/owner-death. */
  public void revertBlackhole(Fiber token) {
    Fiber o = owner;
    if (token != null && o != null && token != o) {
      return;                       // "refuses to steal a live owner's black hole"
    }
```

but

```java
    Object raw = f.popR();
    if (raw instanceof Thunk thunk) {
      thunk.revertBlackhole();      // ThunkUpdate.java:31 — no token
    }
```

`Probe2 revert-token`: a fiber that is **not** the owner unwinds an UPDATE frame naming a
black-holed thunk and reverts it — `stateAfter=0 (UNEVALUATED)`, owner still live. Reachable in
sequence with RC-7 (a sync exception reverts the thunk → a second fiber claims and pushes its own
UPDATE frame → the first fiber's later unwind reverts the *second* owner's black hole).

**Fix:** pass the unwinding fiber as the token at `ThunkUpdate.java:31`.
**Tests:** owner A black-holes T; fiber B unwinds an UPDATE frame naming T; T must remain
`BLACKHOLE(A)`.

---

### R3-7 — HIGH — `clearBlockForAsync` is still an `instanceof` chain and has no arm for a throwTo sender
**File:** `jvm/rts/src/ghcjvm/rts/Fiber.java:356-374`
**Confidence:** CONFIRMED-BY-READING (consequence verified, see R3-8).

```java
  void clearBlockForAsync() {
    Object block = blockedOn;
    if (block instanceof Blocker b) {          b.cancel(this);
    } else if (block instanceof Thunk thunk) { thunk.dropWaiterForAsync(this);
    } else if (block instanceof TVar) {        Stm.cancel(this);
    } else if (block instanceof NioWait.Registration reg) { if (reg.cancelSelf()) { }
    } else if (block instanceof TimerService.Handle h) {    h.cancelSelf();
    }
    if (blockedOn == block) { blockedOn = null; }
  }
```

The `Blocker` contract added by `4c651d1f` is implemented by **exactly one type** (`MVar`;
`grep -rn "implements Blocker" jvm/` → one hit). The answer to the review question is therefore:
**no**, the chain is not gone, and the block kinds do **not** uniformly implement cancel. `Thunk`
(`dropWaiter` — idempotent, CAS-looped, tolerant of double cancel), `TVar` (via
`StmTxn.clearWatchesOnWake` — idempotent), `NioWait.Registration` (`settled` guard) and
`TimerService.Handle` (`cancelled` guard) each hand-roll their own cancel-once. `Fiber` (a throwTo
target used as a block token, `Scheduler.java:196`) has **no arm at all**, which is R3-8.
It also cancels only the single `blockedOn` slot: a fiber with a blocking wait **plus** an
independent timer keeps the timer armed (R3-2/R3-3).

Cancel/wake races: `WaitEdge.tryAwake`/`tryCancel` are monitor-guarded CAS-equivalents, so
cancel-after-wake, wake-after-cancel and double-cancel are all safely ignored for TVar/timer/NIO.
`MVar.cancel` is *not* edge-guarded — it is `takeQ.remove(f) || putQ.remove(f) || readQ.remove(f)`
on plain deques, so a cancel racing a `deliver` on another carrier can both remove and deliver.

---

### R3-8 — HIGH — a throwTo sender that dies is never unlisted; a DONE fiber is readied
**File:** `jvm/rts/src/ghcjvm/rts/Scheduler.java:206-218`
**Confidence:** VERIFIED-BY-EXECUTION.

```java
  public void ackThrower(Fiber target, AsyncReq req, String ack) {
    if (req == null || req.sender == null) { return; }
    Fiber sender = req.sender;
    boolean listed = throwToSenders.remove(sender);
    if (!listed && sender.blockedOn != target) { return; }
    sender.blockedOn = null;
    ready(sender);
```

`Probe throwto-sender-async`:

```
ack=blocked deliverSt=5 senderCompleted=true senderReadiedAfterDeath=true senderBlockedOn=null
trace=[... throwto-release 2 dead, throwto-ack 2 delivered]
```

> Sender S parks in `throwTo` (`blockedOn = target`, listed in `throwToSenders`).
> S receives its own async exception → `clearBlockForAsync` falls off the end of the chain (no `Fiber`
> arm), sets `blockedOn = null`, but **leaves S in `throwToSenders`**.
> `ackThrowers(S,"dead")` then skips S (`sender.blockedOn != target`), so the stale entry persists
> **forever**.
> Later the target unmasks; `ackThrower` finds the stale entry (`listed == true`) and `ready(S)` —
> S is `completed == true`.

`Scheduler.ready` (`:66-72`) has no `completed`/`faultMessage` guard, so a DONE fiber re-enters the
run queue. This is a live-variant of CC-6.

**Fix:** add a `Fiber`/`throwTo` arm to the cancel path that unlists the sender, and guard
`ready` with `if (f.completed || f.faultMessage() != null) return;`.
**Tests:** sender killed while parked in throwTo — must be unlisted; `ready` of a completed fiber
must be refused; two senders to one target, each acked exactly once.

---

### R3-9 — MEDIUM — `throwTo`'s blocked path cannot be expressed by generated code
**File:** `jvm/rts/src/ghcjvm/rts/Scheduler.java:171-200`
**Confidence:** CONFIRMED-BY-READING.

`throwTo` returns a `String` ack, not an `Abi` status, and on the blocked path does
`dequeue(sender); sender.blockedOn = target;`. A fiber that called this from inside `Dispatcher.run`
has already been `pollFirst`-ed, so `dequeue` is a no-op; if the calling block then returns
`Abi.YIELD`, `Scheduler.step:141-143` puts the *blocked* sender straight back on the run queue.
The whole path is harness-shaped and is exercised only by direct test calls.

---

### R3-10 — MEDIUM — `tryDeliver` now refuses while any exception is installed
**File:** `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:68-71`
**Confidence:** CONFIRMED-BY-READING.

```java
    // R2-5: do not clobber an installed-but-unraised exception; leave the queue FIFO.
    if (f.raised != null || f.deliveringAsync) {
      return -1;
    }
```

`f.raised` is also set by ordinary **synchronous** raises (`Fiber.raise`, `:327-331`) and by
`reserve` failure. A fiber unwinding a synchronous `error` therefore cannot receive an async
exception for the whole unwind, and there is no re-poll obligation once `CatchFrame.unwind` clears
`raised` (`CatchFrame.java:41-43` additionally sets `skipAsyncPoll = true`, deferring one more
poll). GHC delivers to a thread in a handler. Pending requests are not lost, but delivery latency is
unbounded and `throwTo` returns `"blocked"` in cases GHC would deliver.

---

### R3-11 — LOW — `atomicallyValue` RetrySignal arm can leave a stale resume body
**File:** `jvm/rts/src/ghcjvm/rts/Stm.java:86-102`
**Confidence:** CONFIRMED-BY-READING. The `RetrySignal` branch returns `new Result<>(out, null)`
without `clearResume(fiber)` when `out == ABORTED` (the M9 empty-read-set boundary), so a resume
body armed by an earlier park survives and can be re-run by `Stm.resumeIfPending`. The non-signal
arm below it *does* call `clearResume`.

---

### R3-12 — MEDIUM — commit locks are held across `ready()` and across unsynchronised scheduler state
**Files:** `jvm/rts/src/ghcjvm/rts/StmTxn.java:111-137`; `TVar.java:152-171`; `Scheduler.java:16-23, 66-72`
**Confidence:** CONFIRMED-BY-READING.

`lockRec` recurses into `synchronized (locked.get(i).commitLock)` for every TVar in the txn and, at
the innermost point (`StmTxn.java:131`), calls `TVar.wakeDeferred`, which calls
`StmTxn.clearWatchesOnWake` (taking other TVars' `watchers` monitors), `pruneDeadEdges`, and
`f.scheduler.ready(f)`. `Scheduler.caps[].runq` (`ArrayDeque`) and `Scheduler.trace` (`ArrayList`)
are plain, unsynchronised, and are now written from the R2-7 litmus's writer threads and from any
multi-capability mode. Lock **order** is safe today (`watchers` is a leaf; nothing under it takes
`commitLock`), so I do **not** claim a deadlock here — but holding N monitors across scheduler
mutation is a lock-hold-width and data-race problem, and `lockRec`/`parkUnderLocks` recurse one Java
frame per TVar (`StmTxn.java:134`, `:190`), so a wide transaction is a `StackOverflowError`.
Answer to the review question: **yes**, every STM read of a fresh TVar now takes that TVar's monitor
(`StmTxn.read:56` → `TVar.snapshot:61`); reads happen before `finish`, so no read-under-commit
inversion exists. **CC-15 (identityHashCode ties are not a total order, `StmTxn.java:148`) remains
open** and is now more consequential because readers take the same locks.

---

### R3-13 — LOW — test hooks remain in production classes
`Thunk.tryClaimForTest`, `installUpdateFrameForTest`, `plantPublishStateBeforePayload`,
`plantStatePlain`, `revertOwnerDeathForTest`, `clearWaitersForTest`, `ownerForTest`
(`Thunk.java:132-210`); `MVar.plantFullBeforeValue` (`MVar.java:177-181`);
`TVar.watchCountForTest` (`TVar.java:139-150`); `Fiber.disableLimitForTest` (`Fiber.java:129-131`);
`BoundThread.setDoneTimeoutMillis` / `lastPark` (`BoundThread.java:32-42`). R2-9 moved two *public*
TVar hooks out of the read path — correct and verified — but the pattern is unchanged elsewhere.

### R3-14 — MEDIUM — NIO credits are counted, not level-triggered; `close()` strands waiters
**File:** `jvm/rts/src/ghcjvm/rts/NioWait.java:98-114, 148-180, 228-245`
**Confidence:** CONFIRMED-BY-READING.
`signal()` on a full pipe increments `wakeCredits` and returns **success** although no byte was
written; `applyWakeCredits` later wakes a fiber for a pipe that has nothing readable — a spurious
readiness for a device wait (GHC's MIO is level-triggered). `wakeCredits` is an unbounded `int`.
`close()` settles registrations and clears `blockedOn` but never `ready`s them, unlike
`cancel(Registration)` (`:197-209`) which does — CC-11 unchanged. Same asymmetry in
`TimerService.shutdown()` (`:153-166`) vs `TimerService.cancel()` (`:109-121`).
Credit accounting under a failed `tryAwake` is correct (credit not burned, `:162-165`).

---

## 3. Test genuineness

- **`Repair2Check` has no driver.** `grep -rln Repair2Check tests/` → nothing. `MVarCheck` and
  `BlackholeCheck` got new drivers (`tests/goal0009/test_mvar_handoff.py`,
  `tests/goal0006/test_blackhole_ready.py`), but the 26 R2-* cases are **manual-only** and are not
  run by `make check`, `make ready`, or any goal suite.
- **Case-count vs distinct behaviours.** `Repair2Check` advertises `repair2-cases 26`; I count
  ≈20 distinct behaviours. The `r25-*` group is 4 names over one scripted sequence (two of them
  re-assert the same `target.raised.payload()` read). `m10-*-true/false` are genuinely 2.
  `MVarCheck` advertises 3; CC-12 is 3 sub-loops but only 1 concurrency shape.
- **Hand-woven state.** `doubleThrowToFifo` sets `target.raised = null; target.deliveringAsync =
  false;` by hand to "simulate the handler finishing" — it never exercises `CatchFrame.unwind`.
- **Trace-string assertions.** `blockedSenderAckOnDeath/Delivery` and `rc1SchedulerReady` assert on
  trace strings the fix itself emits; R2-8 correctly added `runq.contains(sender)` /
  `waiter.completed` behavioural assertions beside them, which is the right repair.
- **Loop-padded pass.** `nioSurplusCredits` polls a second time when the first poll returns 0 and
  accepts `woke2 >= 1 || edge == AWAKE`.
- **RC-4 (litmus cannot falsify the memory-order table).** C5 converted L1 to real threads, which is
  the right direction, but the L1 *plant* now forces its observation with `Thread.sleep(1)` between
  the state store and the payload store — it proves the plant is reachable in wall-clock terms, not
  that the harness could detect a weakened `setRelease`/`getAcquire`. On x86/AArch64 a plain store
  and a release store are near-indistinguishable, so RC-4 is **not** closed. I did not attempt a
  plain-access mutant build (that would require editing a tree).
- **Missing required shapes.** The governor directive required: retry over **2 and 3** TVars woken
  through **each**; **orElse over two TVars**; timeout around atomically-retry in both orders; two
  throwTo senders; sender released on delivery. Delivered: 2-TVar retry woken through `a` **only**;
  no 3-TVar case; no orElse-over-two-TVars case; the timeout case never fires the timer. I ran the
  missing shapes as probes: `stm-2tvar` (both directions), `stm-3tvar` (all three), `stm-orelse2`
  (both directions) **all pass** — `watchA=1 watchB=1 … woke=true blockedOn=null` in every arm.
  **R2-1 is genuinely closed at the root**; the test coverage for it simply is not.
- **Hybrid "parent" evidence.** `oracle/0010/evidence/2026-09-21-repair3-r27/NOTES.md` documents that
  the n1-hook and h2 parent-fail captures come from *hybrid* trees (old logic + tip members), with
  SHA256s recorded. This is honest and auditable, but it is **not** a parent checkout, so those two
  failing-first claims are weaker than the others. The *new* n1 concurrent litmus does have a true
  tip-parent fail.
- **`m10-parent-fail.txt` explicitly states the parent is green** ("this file records that fact so
  the failing-first claim is not overstated"). Correct and commendable; also means AGENTS.md rule 4
  (failing-first) is satisfied by *disclosure*, not by a red test, for M10.

---

## 4. Scope and metadata

- **Author:** every one of the 13 commits is `Moritz Angermann <moritz@zw3rk.com>` as both author
  and committer. **No** `Co-authored-by`, "generated by", or tool attribution anywhere in
  `d3001d1a..HEAD`. ✔
- **Protected surfaces untouched.** `git diff --name-only d3001d1a..HEAD | grep -iE
  "goals/|AC-STATUS|docs/adr|FREEZE|stm_model|expected|threshold"` → **empty**. No goal criteria, no
  AC-STATUS, no accepted ADR, no freeze document, no `tests/goal0010/stm_model.py`, no expected
  output or threshold was modified. INV-TEST-001/003 respected. ✔
- **Non-source paths touched (22 + 2):** `MANIFEST.json`, `SHA256SUMS`,
  `oracle/0000/evidence/2026-09-21-periodic-review-1334/RESUME-STATE.md`, and 19 new files under
  `oracle/0010/evidence/2026-09-21-repair3-{h4m10,r23,r25,r26,r27,r28,r29,r210,r212,c5,c6,makecheck}/`.
  New test drivers `tests/goal0006/test_blackhole_ready.py`, `tests/goal0009/test_mvar_handoff.py`.
  All appropriate.
- **Master containment.** `git branch --contains 27fe23bf` → **`agent/grok/0010-repair3` only**.
  `git merge-base --is-ancestor 27fe23bf master` → **not an ancestor**. Master's three most recent
  commits (`4230ecb0`, `855bfcaa`, `eeb65d8d`) are *separate bookkeeping commits on master* that
  update `RESUME-STATE.md` and mention the repair3 tips; they are not the branch's commits.
  **No delegated-branch commit landed on master** — the subjects merely look similar.
  Process note (LOW): governor directive 3 as recorded in `RESUME-STATE.md` says "Do **not** add
  bookkeeping commits to master; keep notes here"; three such commits landed on master anyway.

---

## 5. Gate analysis

**Evidence:** `oracle/0010/evidence/2026-09-21-repair3-makecheck/{NOTES.md,make-check.log}`.

- **What failed:** `adapter-tests` → `patches/ghc/sentinel/test_observe.py::test_real_evidence_passes`,
  `AssertionError: 2 != 0` at line 354.
- **Why:** that case calls `observe.check_disabled(..., [self.BUILD/"Sentinel.o", self.BUILD/"Sentinel.hi"])`
  where `BUILD = patches/ghc/sentinel/build`. **That directory does not exist in the worktree**
  (`ls` → *No such file or directory*; `git ls-files patches/ghc/sentinel/build` → empty). It exists
  only in the main tree, dated 2026-09-05. `check_disabled` returns `2` for missing products.
- **Environmental or real:** **environmental** — a fail-closed check on untracked, gitignored build
  products that a fresh worktree does not carry. It is *not* a regression from any of the 13 commits
  (none touch `patches/`). It is the same class the project memory records as "four other-goal tests
  read untracked files, operator decision".
- **What therefore never ran.** `make check` is fail-fast and `adapter-tests` is the **3rd** of 27
  prerequisites (`Makefile:106`). The 24 targets after it were never executed on this tip:

  `backend-tests`, `foundation-tests`, `corpus-phase-check`, `progress-report-check`,
  `supervisor-launch-check`, `nix-realization-evaluate-check`, `d9c-attribution-probe-check`,
  `phase0-ac6-check-unsoundness-check`, `host-link-serial-jobs-check`, `no-live-authorized-check`,
  `goal-status-consistency-check`, `manifest-inputs-check`, `no-tracked-build-artifacts-check`,
  `supervise-realization-check`, `native-ghc-recipe`, `jstg2-tests`, `goal0005-tests`,
  **`goal0006-tests`**, `goal0007-tests`, `goal0008-tests`, **`goal0009-tests`**,
  **`goal0010-tests`**, `goal0011-tests`, `e2e`.

  The three bolded targets are precisely the suites covering `Thunk`, `MVar`, `Scheduler`, `Stm`,
  `TVar`, `TimerService` and `NioWait` — every file these commits change. **No gate has validated
  this tip's RTS changes.** I ran the RTS suites directly as a courtesy: `Repair2Check` (26 ok),
  `MVarCheck` (3 ok), `BlackholeCheck` (2 ok) all pass — which is exactly the problem, since the
  probes above show three CRITICALs alongside them.
- `make ready` was not attempted on this tip.

---

## 6. Still-open ledger at `27fe23bf` (file:line at the tip)

| ID | Sev | Status at this tip | Location |
|---|---|---|---|
| CC-3 | CRITICAL | **CLOSED on the base** (NEW-C1). `throwTo` installs the exception and `Dispatcher` case `CONTINUE` routes `deliveringAsync && raised != null` into `RAISE`. Caveat R3-9 | `Scheduler.java:178-194`; `Dispatcher.java:26-29` |
| CC-6 | HIGH | **CLOSED** by the `targetDone` guard — but a **new variant is open**: `ackThrower` readies a `completed` fiber (R3-8) | `Scheduler.java:174-177, 206-218`; `Scheduler.ready:66-72` |
| CC-7 | HIGH | **CLOSED** for the plain path (`dequeue` on RETRY + `parked-skip`) — but **reopened via the timer**: a stale fire nulls `blockedOn` and defeats the guard (R3-2/R3-3) | `Stm.java:45-47`; `Scheduler.java:132-135`; `TimerService.java:140` |
| CC-9 / RC-8 | HIGH | **OPEN.** The handler runs at the *saved* mask; GHC masks a `catch` handler | `CatchFrame.java:39` (`f.mask = (int) f.popW();`) |
| CC-10 | HIGH | **Addressed** by R2-10 credits; residual spurious-wake / non-level-triggered concern (R3-14) | `NioWait.java:148-180` |
| CC-11 | MEDIUM | **OPEN.** `close`/`shutdown` settle edges and clear `blockedOn` but ready nobody | `NioWait.java:233-245`; `TimerService.java:153-166` |
| CC-13 | MEDIUM | **CLOSED** (daemon carrier); h2 evidence is a documented hybrid | `BoundThread.java:50-94` |
| CC-15 | MEDIUM | **OPEN.** `identityHashCode` ties leave the commit order non-total; `IdentityHashMap` iteration order for colliding keys depends on insertion order | `StmTxn.java:139-150` (`order.sort(Comparator.comparingInt(System::identityHashCode))`) |
| CC-16 | MEDIUM | **CLOSED for `snapshot()`** (now under `commitLock`, R2-7, verified by the 2-writer litmus). Lock-free `readRaw()`/`version()` remain public torn-read surfaces | `TVar.java:48-67` |
| CC-17 | MEDIUM | **PARTIAL.** Both branches' read sets are now merged on double-retry, but `orElse` still builds a fresh root `StmTxn` and takes `Consumer<StmTxn>`, so it cannot nest inside an enclosing transaction | `Stm.java:123-138, 164-166` |
| CC-18 | MEDIUM | **OPEN.** Only `RetrySignal` is caught; any other `RuntimeException` escapes `atomically` as a Java throwable; no zombie-txn revalidation | `Stm.java:32-35, 84-89` |
| RC-2 | CRITICAL | **OPEN.** `Abi.BLOCK` still has no resume point; `case Abi.BLOCK` returns and `Scheduler.step` re-dispatches from `f.next`, re-running the entering block | `Dispatcher.java:79-88`; `Scheduler.java:136-137` |
| RC-5 | HIGH | **OPEN.** `summarize` still recurses per segment | `Fiber.java:476-501` (`summarize(sb, prev.ws, prev.rs, …)`) |
| RC-6 | HIGH | **OPEN and now more reachable** (R3-5) | `ApStack.java:45-52`; `Thunk.java:300-305` |
| RC-7 | MEDIUM | **OPEN.** A sync unwind still reverts the thunk to `UNEVALUATED`, so the body re-evaluates; and the revert is token-free (R3-6) | `ThunkUpdate.java:28-33`; `Thunk.java:179-194` |
| RC-4 | HIGH | **PARTIAL.** L1 is now threaded, but the plant is timing-forced, not order-forced (§3) | `LitmusCheck.java:56-167` |
| Gate discipline | — | `make check` never reached 24 of 27 targets; `Repair2Check` has no driver; `make ready` not run | `Makefile:106` |

---

## 7. Retracted / not claimed

- I **hypothesised** a lock-order deadlock between `TVar.commitLock` and `TVar.watchers` after R2-7
  made reads take `commitLock`. **Refuted by reading:** `watchers` is a leaf monitor — no path under
  it acquires `commitLock`. Downgraded to R3-12 (lock-hold width + unsynchronised scheduler state).
- I **hypothesised** that R2-1 might still be open for 3 TVars or for `orElse`. **Refuted by
  execution:** `Probe stm-2tvar`, `stm-3tvar`, `stm-orelse2` all show one live watch per TVar and a
  successful wake through **every** TVar. R2-1 is closed at the root.
- `nullTakes` in the MVar stress is **not** new (28 tip vs 25 parent); it is pre-existing and shows
  CC-12 is not fully closed, not that C6 caused it. Only the clobber (370 vs 0) and the duplication
  (13 vs 0) are attributable to C6.
- I did not build a plain-access mutant of `Thunk`/`MVar` to test RC-4 falsification, because that
  would require editing a repository tree. The RC-4 assessment is CONFIRMED-BY-READING only.

---

## 8. Recommended order of repair

1. **R3-1** — make `MVar.value` a VarHandle field published only on the winning transition; guard the
   three queues. Add the N×N multiset probe as a permanent test.
2. **R3-2 / R3-3** — make `Blocker` real: implement it on `Thunk`, the TVar watch set, `MVar`,
   `TimerService.Handle`, `NioWait.Registration`; give `Fiber` a *set* of edges; make every wake
   cancel the fiber's other edges before `ready`.
3. **R3-8** — add the throwTo-sender arm to the cancel path; guard `Scheduler.ready` against
   completed/faulted fibers.
4. **R3-4** — honour or remove the `orElse` rerun bound.
5. **R3-5 / R3-6** — fix RC-6 before readying black-hole waiters; pass the token at
   `ThunkUpdate.java:31`.
6. Re-run `make check` from a tree that has the sentinel build products (or make
   `test_real_evidence_passes` build them), so the RTS suites actually execute; add a driver for
   `Repair2Check`.
