<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2-r3 independent adversarial review — `agent/grok/w1.2-ownership-r3`

Reviewer: fresh read-only adversarial reviewer (PREFIX `O2T`). Third and last attempt.

**Tips reviewed.** The task named `24a28d04`. The tip moved while the review was
running: at 05:13 local the worktree was dirty on top of `24a28d04`, and by 05:16
the delegated agent had committed a fourth commit `a7598ed0` (its own pre-review
found C1/C2/H1/H2 at `24a28d04`). Per the coordinator's addendum, **the tip under
review is `a7598ed0b0a91ff98f223e71e5ea82c4aec00e45`**; `24a28d04` is also reported
because the named tip's state is evidence about the READY bar. `24a28d04` is an
ancestor of `a7598ed0`. Base `3c66ec43` (master). Four commits:
`ff9c0805`, `c228bffb`, `24a28d04`, `a7598ed0`.

No repository tree or worktree was modified. All execution is from
`git archive <tip> | tar -x` into the scratch dir, built with
`javac --release 25 -Xlint:all -Werror` over `jvm/rts/src` + `jvm/rts/test`
(JDK from `nix develop`). Every one of the four commits builds **clean: zero
warnings, zero errors** (rule 2 buildable — verified for all four).

---

## VERDICT: DO-NOT-INTEGRATE

**The failure reason is NOT architectural.** The two-failures-one-reason stop
should not fire on design grounds: Decision 1 is, at `a7598ed0`, genuinely
implemented and I verified it closes the lost-wakeup window by execution
(0/20000 strands at the tip; 65/20000 on a mutant with the re-check deleted).
The ownership design — one lock, owner-only apply, token in the Message, drain
at named points, one carrier per capability — holds up under adversarial probing.
What blocks integration is three bounded, local defects, two of which are hygiene
and one of which is a silent-fallback decision to reverse. None needs an ADR.

**Blocking (must precede integration)**

| ID | Severity | What |
|---|---|---|
| **O2T-1** | **CRITICAL** | Three test-only hooks compiled into production RTS classes, including a complete deliberately-wrong alternate `ready()`. The Addition-C mutation evidence is circular, and the genuine race detector does not catch the mutation it claims to pin. |
| **O2T-2** | **HIGH** | `ready()` is package-private but has **no owner identity check**; the public `Scheduler.throwTo` reaches it; three park paths do not dequeue. Verified: a BLOCKED fiber is re-dispatched and the carrier thread dies out of `Scheduler.step()`. |
| **O2T-3** | **HIGH** | `MVar.parkLocked` silently fabricates a resume frame over the caller's `f.next`, discarding the caller's continuation. Replaces the loud RC-2 / INV-STACK-003 guard with silent truncation. |

**Follow-ups (may land with the next slice):** O2T-4 (MEDIUM, pre-existing),
O2T-5, O2T-6, O2T-7, O2T-8 (all LOW).

**Real progress, keep it.** Decision 1 closed and proven; Decision 2 closed and
the `RESOURCE_CLOSED` outcome verified to reach the fiber; Decision 3 met (single
synchronized trace, MVar deques fully under the lock, TVar moved onto `RtsLock`
in the repair); Decision 5 implemented with a counter and asserted; Addition B.1
(FIFO forward), B.2 (`clearWatchesOnWake`), B.3 (real park→resume through
`Dispatcher.run`), B.4 (`waitEpoch` deleted) all met; the phase decomposition
matches design-r2 §3.4 exactly; behaviour preserved **exactly** (every harness
count identical to master); metadata clean; allowlist respected.

---

## Findings

### O2T-1 — CRITICAL — test hooks in production RTS classes; the Addition-C mutation pins are circular

`jvm/rts/src/ghcjvm/rts/MVar.java:56-60` and `MVar.java:168-171`:

```java
  /**
   * OwnershipCheck mutation pin (Addition C): when true, skip the under-lock
   * re-check so a concurrent put can strand a taker. Always false in production.
   */
  static volatile boolean bypassRecheckForMutationPin;
```
```java
      // bypassRecheckForMutationPin: skip re-check so put-after-CAS-miss strands
      // (OwnershipCheck Addition C unlock pin).
      if (!bypassRecheckForMutationPin && STATE.compareAndSet(this, FULL, EMPTY)) {
```

`jvm/rts/src/ghcjvm/rts/Scheduler.java:48-52` and `Scheduler.java:102-114`:

```java
  static volatile boolean mutationReadyEnqueueBlocked;
```
```java
  void ready(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (mutationReadyEnqueueBlocked) {
        // Mutant: r2-shaped public ready — refuse only DONE.
        if (f.state == FiberState.DONE) {
          trace.add("ready-refuse-done " + f.id);
          return;
        }
        if (enqueueLocked(f)) {
          trace.add("ready " + f.id);
        }
        return;
      }
```

Plus `MVar.java:211-216` `int takeAfterCasMiss(Fiber f)` (a test-only entry into
the locked path) and `Scheduler.java:130-144` `Fiber newUnqueuedFiber(int cap)`
(a test-only spawn duplicating `newFiber`). All four are new in `a7598ed0`; none
exists at `24a28d04`.

This is the wave-plan ALWAYS-CHECK item "no test hooks in production classes" —
the same defect class the coordinator's own W1.10 pre-review rejected as H1
(`Features.testSupportedOverride`) and required removed before READY. It is also
two pieces of mutable static global state in the RTS (AGENTS.md "avoid global
state unless there is a strong, documented performance reason").

The evidence problem is the worse half. Addition C requires "remove the lock
around the producer's check–link–BLOCKED → **red**" and "make `ready()` public
again and call it from a **foreign** thread → **red**". What the branch ships is
not a mutation of the source but a flag that selects a second, deliberately-wrong
code path that is always present. Flipping it proves the branch exists; it does
not pin the real invariant. I tested that directly:

Failure scenario (executed). I deleted the *real* re-check from
`MVar.takeOrPark` in a scratch copy of `a7598ed0` (leaving the flag alone):

```
### mutation delete-take-recheck -> rc=1 ok=118 FAIL=1
FAIL mut-unlock: production re-check CONTINUE: st=3 r0=null
```

Exactly one check fires, and it is the one that calls the production hook
`takeAfterCasMiss`. The genuine race detector,
`mut-unlock: production never strands` (`OwnershipCheck.java:494-497`, and the
identical call at `:115`), stays **green** on that mutant, because it runs
`lostWakeupStrands(false, 200)` — 200 attempts. My own 20000-attempt version of
the same race against the same mutant finds the strand easily:

```
--- natural-race probe vs the delete-take-recheck mutant ---
strands=65/20000  (taker BLOCKED while the MVar is FULL and nobody will wake it)
```

So once the hooks are removed — which they must be — the Decision-1 regression
has no detector left at the shipped attempt count.

Confidence: VERIFIED-BY-EXECUTION.
Fix: delete `bypassRecheckForMutationPin`, `mutationReadyEnqueueBlocked`,
`takeAfterCasMiss`, and `newUnqueuedFiber` from production. Raise
`lostWakeupStrands` to ≥20000 attempts, or better, make it deterministic: have
the probe hold `RtsLock.LOCK`, start the taker, wait until its thread reaches
`Thread.State.BLOCKED` (it is then between its fast-path CAS miss and the lock),
`put` from inside the held lock, release, and assert the taker returns
`CONTINUE` with the value — that is a one-shot, non-flaky pin of exactly the
Decision-1 window (it is how I reproduced the `24a28d04` defect; see O2T-9).
Keep the `ready()` mutant as a source mutation recorded in the READY note with
its command, as the r2 M1/M2/M5 mutations were. Tests: the four source mutations
I ran (O2T-9) all go red without any production hook except the re-check one,
which the strengthened probe then covers.

### O2T-2 — HIGH — `ready()` has no owner check, a public path reaches it, and three park paths do not dequeue; a BLOCKED fiber gets re-dispatched and the carrier dies

`jvm/rts/src/ghcjvm/rts/Scheduler.java:102-124` (`ready`) refuses `DONE` and
`BLOCKED`/live-token, and nothing else. There is no carrier or capability
identity anywhere in the tree: no `Capability` owner-thread field, no comparison
of `f.capId` against the capability the calling carrier owns. Decision 4 asked
for "package-private / **owner-only**"; only the first half is implemented.

A public path reaches it. `Scheduler.throwTo` (public, `Scheduler.java:530`,
the named W1.6 residual) calls `ready(target)`. And unlike `MVar.parkLocked`
— which calls `f.scheduler.block(f)` to dequeue — `TimerService.arm`
(`TimerService.java:79-103`), `NioWait.waitReadable` (`NioWait.java:72-101`) and
`TVar.watch` (`TVar.java:93-105`) set `BLOCKED` without removing the fiber from
its run queue.

Failure scenario (executed at both tips). A foreign thread delivers through the
public `throwTo` while the target is RUNNING; the target then parks on a timer:

```
after foreign throwTo: RUNNING fiber back on runq = true
after timer arm: state=BLOCKED still on runq = true
--- second step (owner takes the BLOCKED fiber off the runq) ---
step 0 progressed=true f.state=BLOCKED entries=1
RE-ENTERED while state=BLOCKED
STEP THREW: java.lang.IllegalStateException: park requires ResumePoint in f.next (RC-2 / INV-STACK-003)
```

`Scheduler.step()` popped a `BLOCKED` fiber, `runOne` re-entered it through
`Dispatcher.run` (which deliberately leaves `BLOCKED` alone), and the carrier
thread died with an unchecked exception escaping `step()`. A carrier that dies
takes its capability with it — every fiber owned by it is stranded. With a
resume point installed the throw is instead `park requires FiberState.RUNNING,
got BLOCKED`; either way the carrier dies.

A second, quieter instance: `OwnershipCheck` only ever tests that `ready()`
refuses a **BLOCKED** fiber. A foreign, non-owner `ready()` of a **RUNNING**
fiber is accepted silently, with no refusal trace:

```
=== O2T-4 ready() owner identity ===
f.capId=1 state=RUNNING
foreign (non-owner) ready() of a RUNNING fiber enqueued it on cap1: true (no exception, no refusal trace)
```

Confidence: VERIFIED-BY-EXECUTION (both tips).
Fix: give `Capability` an owner field written by `step`/`stepCapability` (it is
already contractually one carrier per capability), and have `ready` refuse — and
trace — any call whose `caps.get(f.capId)` is not the caller's capability. Make
`TimerService.arm`, `NioWait.waitReadable` and `TVar.watch` call
`scheduler.block(f)` the way `MVar.parkLocked` does. Tests: (−) foreign `ready()`
of a RUNNING fiber must not enqueue and must trace a refusal; (−) the throwTo →
arm → step sequence above must not re-enter a BLOCKED fiber; (+) owner `ready()`
of a READY fiber still enqueues.

### O2T-3 — HIGH — `MVar.parkLocked` silently replaces the caller's `f.next`, discarding its continuation

`jvm/rts/src/ghcjvm/rts/MVar.java:289-296`:

```java
  /**
   * Caller holds {@link RtsLock#LOCK}. Link → BLOCKED only; condition already
   * re-checked by the caller.
   */
  private int parkLocked(Fiber f, ArrayDeque<Waiter> q, String traceLine) {
    if (f.next == null || !Dispatcher.hasResumeNext(f.next)) {
      f.next = ContinueResume.frame();
    }
```

`Fiber.park` guards RC-2 / INV-STACK-003 by throwing when `f.next` is not a
resume point — that is the guard that forces the caller (the compiler lowering)
to install a `RETURN_POINT` before a blocking primop. `MVar` now satisfies that
guard by fabricating a frame over `f.next`, so the guard can never fire for MVar
and the caller's own `Info` is thrown away.

Failure scenario (executed at both tips) — a body `Info` that calls `take`
without installing a return point:

```
=== O2T-5 parkOn overwrites f.next ===
first dispatch status=3 entries=1 f.next is ContinueResume=true  (the caller's own Info was discarded without an error)
resume status=8 entries=1  (body re-entered? false)
```

The body is entered once, parks, is woken with the value, and then runs
`ContinueResume` → `RETURN` → `Stop` → `DONE`. It is never re-entered: the rest
of that `Info`'s work is silently dropped and the fiber reports success. A loud
guard was replaced by silent wrong behaviour. The branch's own READY note lists
this as its top uncertainty ("generated-code always installs RETURN_POINT before
MVar? (ContinueResume is fallback)") — the answer must be pinned by a test, not
by a fallback.

Confidence: VERIFIED-BY-EXECUTION.
Fix: install `ContinueResume` only when the caller opts in (an explicit overload
or an argument), and otherwise let `Fiber.park` throw as before. Tests: (−) a
body `Info` with no resume point that calls `take` must fault loudly, not
truncate; (+) a body that installs a `RETURN_POINT` resumes into it with the
value; (+) the existing `O2R-11` park→resume case keeps working.

### O2T-4 — MEDIUM — `MVar.value` is published after the CAS, so `take` can return `CONTINUE` with a null value (pre-existing on master)

`MVar.put` fast path (`MVar.java:104-113`) does `STATE.compareAndSet(EMPTY, FULL)`
and *then* `value = v` — a plain field write after the publishing CAS. A
concurrent `take` whose CAS `FULL → EMPTY` wins in between reads `value` before
it is written.

```
a7598ed0 : take returned CONTINUE with a null value 13/200000, 8/200000, 12/200000
24a28d04 : take returned CONTINUE with a null value  3/200000,  1/200000,  3/200000
master 3c66ec43 : 10/200000, 3/200000, 6/200000
```

Three samples each. **HYPOTHESIS RETRACTED:** I initially read the repair's
under-lock re-check as having widened the window (13 vs 3). Sampling master shows
3–10 per 200000, overlapping the tip's 8–13, so the three tips are not separable
at this sample size and **nothing here is attributable to this branch**. The
defect is pre-existing on master and is the same in shape at all three tips.

Confidence: VERIFIED-BY-EXECUTION (defect); the "made worse" claim is retracted.
Fix (W1.3, which owns MVar hand-off): publish the payload before the version/state
transition, as `Thunk.publish` / ADR 0013 L1 already requires of `TVar`
(`VALUE.setRelease` then `VERSION.setRelease`) — i.e. write `value` first and
make `state` the release point, or move the whole fast path under `RtsLock`.
Tests: a two-thread put/take stress asserting `CONTINUE` implies a non-null
value, ≥200000 trials.

### O2T-5 — LOW — the `ContinueResume` clause added to `Dispatcher.hasResumeNext` is dead code

`Dispatcher.java:148-153` adds `ContinueResume.isContinueResume(next)` to the
disjunction. `ContinueResume.frame()` is built by
`Info.block(CODE, 0, Abi.RETURN_POINT, "<continue-resume>", 0, 1, 0, 0)`
(`ContinueResume.java:16-17`), so the pre-existing `next.kind == Abi.RETURN_POINT`
clause already accepts it:

```
ContinueResume.frame().kind=2 RETURN_POINT=2 -> already accepted by the pre-branch hasResumeNext clause: true
ReEnter.isReEnter(frame)=false
```

This answers the task's question 7 directly: **`ContinueResume` is not a new
resume mechanism and is not an ABI change.** It is an RTS-supplied `Info` of the
already-frozen `RETURN_POINT` kind, not a new kind; `RtsIfaceCheck`'s inventory
fingerprint pins `ResumePoint`'s methods, `ReEnter.frame/isReEnter` and the
`Message` permits — none of which move — and `RtsIfaceCheck` is byte-for-byte
green at 89 checks, identical to master. Nothing needs to enter a frozen
inventory. Confidence: VERIFIED-BY-EXECUTION.
Fix: drop the redundant clause (or keep it with a comment saying it is
documentation, not a condition).

### O2T-6 — LOW — a fourth drain point exists that Addition A's argument does not name

`Scheduler.java:18-22` names three drain points ("after a BLOCK return
completes; before the next dispatch; at DONE"), and `runOne`/`stepCapability`
label them in code. But `Dispatcher.drainAtSafePoint(f)` runs inside
`Dispatcher.run` at the `CONTINUE` and `YIELD` arms (`Dispatcher.java:32`,
`:64`) — a drain the owner performs *mid-dispatch*. The design-r2 §3.4 table
does acknowledge it ("also happens inside `Dispatcher.run`"); Addition A's
safety paragraph in `Scheduler` does not. The argument still holds (the
mid-dispatch drain is the same carrier, and a wake of the RUNNING fiber no-ops),
but a safety argument that enumerates drain points should enumerate all of them.
Confidence: CONFIRMED-BY-READING. Fix: add it to the list in the Scheduler
javadoc.

### O2T-7 — LOW — `OwnershipResiduals` mis-states `MessageShutdown`'s owner

`OwnershipResiduals.java:18-22` names `MessageShutdown` as
"(scheduler teardown / W1.2 apply path)". Nothing in production posts it:
`Scheduler.shutdown()` mutates registry state directly and never posts, and the
only `new MessageShutdown(...)` in the tree is in `RtsIfaceCheck`. The
`applyShutdownMessage` arm is therefore unreachable from production. Under
INV-TEST-002 a residual list must label what is target-defined versus what is
merely not yet wired. `MessageThrowTo` (W1.6) and `MessageBlackHoleWake` (W1.7)
are named correctly; `MessageBlockedIndefinitely` is now genuinely posted by
Timer/NIO close. Confidence: CONFIRMED-BY-READING. Fix: name the WP that will
post `MessageShutdown`, or drop the kind by an ADR amendment.

### O2T-8 — LOW — Decision 5's stale-token branch is never driven by a production producer

`applyWake`'s stale arm (`Scheduler.java` — `staleWakeRefused++`) is exercised
by `O2R-2` and `mut-M5`, and both construct the `Message` by hand
(`s.postToOwner(f, new MessageHandOffComplete(...))` / `new MessageWakeup(...)`).
I could not construct an interleaving that reaches it through a production
producer: the `WaitEdge` state machine (`tryAwake`/`tryCancel`) prevents a
resource from posting twice for one edge, and a second wake after the owner has
applied the first finds the fiber not `BLOCKED` and takes the no-op arm instead.
I am not claiming it is unreachable — only that the branch does not show it is.
The counter itself is implemented and asserted, which is what Decision 5 asked
for. Confidence: CONFIRMED-BY-READING. Fix: either a test that reaches it from
two production producers, or a sentence in `OwnershipResiduals` recording that
today it is a defence-in-depth arm.

---

## Answers to the twelve task items

1. **O2R-1 — CLOSED at `a7598ed0`; OPEN at the named tip `24a28d04`.**
   `wakeCredits` is gone (the field is absent; `OwnershipCheck` asserts absence
   by reflection). Remaining mentions in production are **two, both prose**:
   `Fiber.java:365-369` (a comment explaining what replaced it) and
   `MVar.java:312` (the assertion message `"park must BLOCK without
   wakeCredits"`). Neither is code.
   At `a7598ed0`, `RtsLock` is held across **re-check → link → BLOCKED**:
   `MVar.takeOrPark` / `putOrPark` / `readOrPark` (`MVar.java:150-195`) take the
   lock, re-test the condition, and either `CONTINUE` or call `parkLocked`. The
   fast-path CAS outside the lock is now only a hint. `TVar.watch`
   (`TVar.java:93`), `TimerService.arm` (`TimerService.java:90`) and
   `NioWait.waitReadable` (`NioWait.java:88`) set `BLOCKED` under `RtsLock`,
   `q` and `regs` respectively; only `TVar` was moved onto `RtsLock` (in the
   repair) — `TimerService` and `NioWait` still use their own monitors, which is
   safe here because those two have no condition to re-check.
   A wake arriving before the section sees `RUNNING` and no-ops:
   `applyWake` (`Scheduler.java:220-224`) traces `<kind>-noop`.
   **The r2 defect (take on an EMPTY MVar after an unrelated wake) is fixed**:
   `O2R-1: empty take BLOCKs` / `still BLOCKED` / `r[0] untouched` all green,
   and the fiber-global credit is gone.
   **At `24a28d04` the decision was not implemented** and I reproduced a
   deterministic lost wakeup there — see O2T-9 below.

2. **O2R-5 — MET, verified.** `TimerService.shutdown` (`TimerService.java:165-191`)
   and `NioWait.close` (`NioWait.java:237-257`) post
   `MessageBlockedIndefinitely(f, new HsException(HsException.RESOURCE_CLOSED, null))`
   through `postToOwner`. The named class is **`HsException.RESOURCE_CLOSED`**
   (`= "resourceClosed"`), the +7 lines in `HsException.java:11-19`. The owner
   applies it in `applyBlockedIndefinitely`, which cancels the blocker, clears
   `blockedOn`/`waitToken`, sets `READY`, and **enqueues an `AsyncReq`** so the
   exception is delivered. Reproduced from a genuinely foreign thread:

   ```
   armed: state=BLOCKED pending=0
   after foreign close: state=BLOCKED blockedOn=true      <- no foreign clear
   after owner drain: state=READY pendingAsync=1
   dispatch status=9 (RAISE=5 DONE=8) raised=resourceClosed
   ```

   Status 9 is `FAULT`; I calibrated it — an uncaught `HsException.USER`
   delivered the same way also yields 9 — so that is the ordinary uncaught-async
   path in a bare probe, not a `RESOURCE_CLOSED`-specific defect. The exception
   does reach the fiber. Grepped all producers: no foreign-thread `blockedOn`
   clear remains in `MVar`, `TVar`, `TimerService` or `NioWait`. The only direct
   clears left are owner-side (`Scheduler.applyWake` / `applyShutdownMessage` /
   `applyBlockedIndefinitely`, `StmTxn`'s async-cancel arm) plus
   `Scheduler.shutdown()`'s global settle, which is the scheduler's own teardown
   under the lock.

3. **O2R-3 — MET.** The trace is one `Collections.synchronizedList`
   (`Scheduler.java:32`); Decision 3 permitted "per-capability **or** one
   synchronized list". `MVar`'s deques are now fully under `RtsLock` — append
   (`link` via `parkLocked`) **and** poll (`wakeOne`, `wakeAll`,
   `wakePutterLocked`, `cancel`, `waiters`). `TVar`'s watcher queue moved from
   its own monitor onto `RtsLock` in the repair. Two-thread test present
   (`o2r3TraceTwoThread`, 2 threads × 2000 ops). Attempt 2's null-entry/variance
   probe is clean: 0 null entries, 4000/4000 ops, on 3 consecutive runs. I found
   no lock-order inversion between `RtsLock` and the remaining `q` / `regs`
   monitors (no path takes `RtsLock` and then either).

4. **O2R-4 — PARTIAL; see O2T-2.** `void ready(Fiber f)` at `Scheduler.java:102`
   is package-private (asserted by reflection in the suite) and refuses `DONE`
   and `BLOCKED`-with-live-token, tracing the refusal. Enqueue-on-wake happens
   only inside `applyWake` under the lock. **But there is no owner check** — no
   capability id is compared against a current carrier, because no carrier
   identity exists in the tree — and the public `Scheduler.throwTo` does reach
   `ready()` from outside. The foreign-`ready` mutation goes red only for a
   BLOCKED victim and only via the production flag; a foreign `ready()` of a
   RUNNING fiber is accepted silently.

5. **O2R-2 / O2R-9 — MET.** `MVar.Waiter` stores the link-time `WaitEdge`
   (`MVar.java:29-38`); `postHandOff` posts `w.edge`, not a read of the victim
   (`MVar.java:343-350`). `applyWake` compares by identity against
   `fiber.waitToken`, unlinks under the lock via `Blocker#cancel`, and counts
   the mismatch in `staleWakeRefused`. Two tests assert the count increments by
   exactly one. Both drive the stale path with a hand-built `Message`; see
   O2T-8 for reachability from production.

6. **Addition A — written, with one gap (O2T-6).** Drain points are named in the
   `Scheduler` class javadoc (`:18-22`) and labelled at the call sites
   (`runOne`: "Named drain: after a BLOCK return completes (and before next
   dispatch)"; at DONE and FAULT; `stepCapability`: "Named drain: before the
   next dispatch"). The Dispatcher change is 8 lines across two hunks: the
   safe-point drain moved **before** the `READY → RUNNING` transition (so an
   `applyWake` cannot leave the fiber `READY` for the rest of the iteration,
   where `park` would throw), and the redundant `ContinueResume` clause in
   `hasResumeNext`. One carrier per capability is stated in the ownership table
   in **both** `Capability.java:9-12` and `Scheduler.java:18-22`, each saying a
   second carrier requires an ADR. The post-park window argument is written out
   in `Scheduler.java:18-22` and `Fiber.java:365-369`. Missing from the
   enumeration: the mid-dispatch `Dispatcher.drainAtSafePoint`.

7. **Addition B — all four met.** B.1 forward appends at the tail
   (`applyInboxMessage`) and `migrate` prepends a fiber's moved messages at the
   destination head so per-fiber FIFO survives a migrate; `o2r6ForwardFifo`
   asserts the order. B.2 `StmTxn.clearWatchesOnWake` no longer clears
   `blockedOn` (`StmTxn.java:200-214`), and `o2r8ClearWatchesLeavesBlockedOn`
   pins it. B.3 real park-and-resume of a value through `Dispatcher.run`
   (`o2r11ParkResumeDispatcher`: `BLOCK` → put → owner drain → `READY` with the
   value in `r[0]` → `Dispatcher.run` → `DONE`, value intact). B.4 `waitEpoch`
   is **deleted** and the suite asserts the field's absence by reflection; the
   only remaining occurrences are in that test.
   **`ContinueResume` is a `RETURN_POINT` frame of the W0.7 freeze, not a new
   resume mechanism and not an ABI change** — see O2T-5 for the evidence. The
   problem is not the frame; it is that `MVar` installs it silently (O2T-3).

8. **O2R-10 / Addition C — met in form, weak in two places, and see O2T-1.**
   The multi-cap test runs one thread per capability through
   `Scheduler.stepCapability`, plus a third producer thread. `OwnershipCheck`
   run 3 times at `a7598ed0`: **119 ok / 0 FAIL each time**, `ownership-ok 22`
   (22 is the number of probe functions in `run()` — verified, the literal is
   correct). At `24a28d04` it was 81 ok / 0 FAIL, 3/3.
   *Failing-first evidence:* **not recorded in the branch**. Addition C requires
   a failing-first test against `c9bb75b3` for each of O2R-1..O2R-10; the branch
   adds no evidence file, and `OwnershipCheck` at r3 cannot compile against
   `c9bb75b3` (it references `ContinueResume`, `stepCapability`,
   `staleWakeRefused`). The claims live only in the `REVIEW-QUEUE` NOTE. I
   reproduced two of them independently against the r2 source: O2R-1 (the wake
   credit → `take` returns `CONTINUE` with a stale register) is the defect the
   r2 review already verified and is gone here; O2R-4 (public `ready()` enqueues
   a parked fiber) goes red the moment the refusal is removed (see below).
   *Mutations — four reproduced by real source edits at `a7598ed0`:*

   | mutation | result |
   |---|---|
   | delete the re-check in `MVar.takeOrPark` | rc=1, 1 FAIL — but only via the production hook; see O2T-1 |
   | delete the stale-token check in `applyWake` | rc=1, 5 FAIL (`O2R-2` ×2, `mut-M5` ×3) |
   | make `ready()` public and delete the BLOCKED refusal | rc=1, 5 FAIL |
   | delete the owner drain in `step()` | rc=1, 3 FAIL (`F7D-1r2`, `mut-M1` ×2) |

   I had also run the first three at `24a28d04`; the same three went red there.
   *Value conservation* is asserted as `values > 0 && values <= puts`
   (`OwnershipCheck.java`, `O2R-10: value conservation`) — an inequality that
   passes if 1 of 40 values is delivered, not conservation. Addition C asked for
   conservation **on values**. LOW-to-MEDIUM; I did not raise it to a blocker
   because the no-duplicate-enqueue and no-ready-of-DONE halves of O2R-10 are
   real assertions.

9. **Phase decomposition — correct and matches design-r2 §3.4.** `takeNext`,
   `resumeStm`, `runOne` are package-private (asserted by reflection), and
   **production `step()` and `stepCapability` both call them** — verified by
   reading `Scheduler.java:451-479` and `:405-436`, which sequence
   `pollIngress → drainOwnerInbox → takeNext → resumeStm → runOne`. That is the
   §3.4 table row for row: Poll ingress → `pollIngress()`; Owner drain →
   `drainOwnerInbox(c)`; Which fiber → `takeNext(c)` under `RtsLock`; STM resume
   → `resumeStm(f)`; Run one → `runOne` → `Dispatcher.run(f)`; Park →
   `Fiber.park`; Post → `Waker.postToOwner`; Apply → owner `apply*` inside
   drain. `Scheduler` is still `final`. No test-only field or flag in production
   **at `24a28d04`** (`git diff 3c66ec43 24a28d04 -- jvm/rts/src | grep -iE
   'harness|test|hook'` returns only javadoc and the pre-existing
   `AsyncHarness`); **at `a7598ed0` that is no longer true** — O2T-1.
   `resumeStm` is not a new phase: it wraps `Stm.resumeIfPending`, which existed
   on master and was already called from `step()` before `Dispatcher.run`; the
   decomposition only gave it a name. It is correct on the point asked:
   `Stm.resumeIfPending` returns `null` while `fiber.blockedOn != null`
   ("still parked"), so a parked STM fiber is not resumed until its watch fires
   and `applyWake` clears `blockedOn`. The residual risk is not in `resumeStm`
   but in how a BLOCKED fiber can be on the run queue at all — O2T-2.

10. **Residuals — acceptable, with one inaccuracy.** `OwnershipResiduals.java`
    is a private-constructor class with no members and no behaviour: pure
    documentation, which is the acceptable form. It names `Scheduler.throwTo`
    (W1.6) and `Thunk` black-hole park/publish (W1.7) with their owning WPs, and
    names the unused `Message` kinds: `MessageThrowTo` → W1.6,
    `MessageBlackHoleWake` → W1.7, `MessageBlockedIndefinitely` → now posted by
    Timer/NIO close with HRP detection left to Goal 0012, `MessageShutdown` →
    mis-attributed (O2T-7).

11. **Behaviour preservation — exact.** Every harness count is identical to
    master at both tips:

    | harness | master `3c66ec43` | `24a28d04` | `a7598ed0` |
    |---|---|---|---|
    | SelfCheck | 161 | 161 | 161 |
    | SchedCheck | 150 | 150 | 150 |
    | AsyncCheck | 110 | 110 | 110 |
    | StmCheck | 199 | 199 | 199 |
    | LitmusCheck | 12 | 12 | 12 |
    | RtsIfaceCheck | 89 | 89 | 89 |
    | MemCheck | 163 | 163 | 163 |

    All rc=0, zero FAIL. `StmCheck`'s 9 changed lines are eight added
    `drainInbox()` calls (the funnel now requires an explicit owner drain where
    the producer used to clear `blockedOn`) and one **strengthening**:
    `s.caps.get(0).runq.contains(g) || g.blockedOn == null` became `&&`. No test
    was weakened (INV-TEST-003 clean). `EXPECTED_CHECKS = 161` in
    `tests/e2e/test_runtime.py` is untouched and still matches SelfCheck's 161.
    The e2e runtime test is unchanged.

12. **Metadata — clean.** All four commits: author and committer exactly
    `Moritz Angermann <moritz@zw3rk.com>`; no `Co-authored-by`, `generated by`,
    `cursoragent`, `Claude`, `Copilot` or `assistant` anywhere in the messages.
    `Goal-0005-Category: none` on all four (accepted by
    `tests/goal0005/test_order.py:106`, which allows a trailer starting with
    `none`). `MANIFEST.json` and `SHA256SUMS` untouched. No `goals/`, `state/`,
    `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`,
    threshold, allowlist or NORMATIVE_DOCS touch — the diff is 16 files, all
    `jvm/rts/**` plus `Makefile`, which the task allowlist permits.
    **`oracle/0010/model` is untouched — confirmed** (`git diff --stat 3c66ec43
    a7598ed0 -- oracle/ goals/ state/ docs/ MANIFEST.json SHA256SUMS tests/`
    returns nothing), so the mixed-commit guard is not engaged. The r2 review is
    present at `oracle/0000/evidence/2026-09-23-w1.2-r2-independent-review/REVIEW.md`
    and is **byte-identical** to the scratch copy — but it was committed by
    `3c66ec43` on master, not by this branch; the branch adds no evidence file
    of its own, which is the Addition-C gap noted in item 8.

### O2T-9 — the named tip `24a28d04` did not meet its own READY bar (recorded for the stop-rule judgement)

At `24a28d04`, Decision 1 was **not** implemented: `MVar.put`/`take`/`read`
performed the condition CAS outside `RtsLock` and `parkOn` took the lock only to
link, never re-checking. I reproduced the resulting lost wakeup deterministically
and naturally before the repair landed:

```
taker thread state in window: BLOCKED
put status=0 (CONTINUE=0) isFull=true
take status=3 (BLOCK=3)
taker.state=BLOCKED blockedOn=true
mvar isFull=true waiters=1
RESULT: LOST WAKEUP — taker BLOCKED on a FULL MVar
second put status=3 (BLOCK=3), taker.state=BLOCKED -> deadlock=true

strands=12/20000  (taker BLOCKED while the MVar is FULL and nobody will wake it)
```

The same probes at `a7598ed0`: `no strand`, `strands=0/20000`, taker resumes
with `THE-VALUE`. The fix is real.

The `Addition C` mutation that was supposed to catch this
(`mutationUnlockCheckLinkBlockedPinned`) passed unchanged at `24a28d04` under a
lock-removal mutation; the only redness came incidentally, as a
`NullPointerException` on the shared `linkingInto` field inside an unrelated
trace test. So `24a28d04` was declared READY with the r2 defect class — a lost
wakeup on the MVar block path — still open and its own pin vacuous. That is a
process fact, not an architectural one: the fix took one commit and is local to
`MVar`. **I do not read this as the two-failures-one-reason architectural stop.**

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| a | Author **and** committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all four commits; no `Co-authored-by` / `cursoragent` / `generated by` / tool attribution | **PASS** |
| b | No touch of `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** (16 files, all `jvm/rts/**` + `Makefile`) |
| c | SPDX on every new tracked `.java` (`ContinueResume`, `OwnershipResiduals`, `HarnessSeamDriver`, `OwnershipCheck`) | **PASS**; no new `.md` |
| d | New test classes run by a target reachable from `check`; no silent skip | **PASS** — `rts-iface-check` (in `CHECKS` and in `check`) runs `OwnershipCheck` and `HarnessSeamDriver`; both `exit(1)` on failure and cannot skip green |
| e | **No test hooks in production classes** | **FAIL** at `a7598ed0` — `MVar.bypassRecheckForMutationPin`, `MVar.takeAfterCasMiss`, `Scheduler.mutationReadyEnqueueBlocked`, `Scheduler.newUnqueuedFiber` (**O2T-1**). PASS at `24a28d04`. |
| e′ | Case counts are distinct behaviours, not loop-padded | **PASS** — 22 distinct probe functions, 96 `check(` sites, 119 assertions at run time (some in loops over distinct cases); `ownership-ok 22` is the probe count and is correct |
| f | Small, coherent, buildable commits, one concern each | **PASS** — r2 content / Decisions 1–5+A–C / phase decomposition / repair; all four build clean with `-Xlint:all -Werror` |
| g | `Goal-0005-Category:` trailer on every commit touching `jvm/` | **PASS** — `none` on all four, accepted by `tests/goal0005/test_order.py` |
| h | No absolute machine paths or secrets in committed evidence | **PASS** — the branch commits no evidence |
| i | Stayed inside the WP allowlist; did not do another WP's work | **PASS** — `jvm/rts/src/**`, `jvm/rts/test/**`, `Makefile`; `throwTo` left to W1.6 and `Thunk` to W1.7 as named residuals; the `MVar` work is the wake-funnel/park path Decision 1 required, not W1.3's hand-off semantics |

---

## Tests run

All from a `git archive` export into the scratch dir; the repository worktree was
never modified. `javac --release 25 -Xlint:all -Werror` over `jvm/rts/src` +
`jvm/rts/test`, JDK from `nix develop`.

| Run | Tip | Result |
|---|---|---|
| Build | `ff9c0805`, `c228bffb`, `24a28d04`, `a7598ed0`, master `3c66ec43` | all rc=0, zero warnings |
| SelfCheck / SchedCheck / AsyncCheck / StmCheck / LitmusCheck / RtsIfaceCheck / MemCheck | master vs `24a28d04` vs `a7598ed0` | 161 / 150 / 110 / 199 / 12 / 89 / 163 ok, 0 FAIL — identical at all three |
| `OwnershipCheck` ×3 | `24a28d04` | 81 ok, 0 FAIL, rc=0 each |
| `OwnershipCheck` ×3 | `a7598ed0` | **119 ok, 0 FAIL, rc=0 each** |
| `HarnessSeamDriver` | both | 9 ok, `harness-seam-ok`, rc=0 |
| Mutation: delete `step()` owner drain | both | rc=1, 3 FAIL |
| Mutation: delete `applyWake` stale-token check | both | rc=1, 5 FAIL |
| Mutation: `ready()` public + no BLOCKED refusal | both | rc=1, 5 (`a7598ed0`) / 4 (`24a28d04`) FAIL |
| Mutation: remove `synchronized(RtsLock.LOCK)` from `parkOn` | `24a28d04` | rc=1, 2 FAIL — both in `O2R-3` (an NPE on `linkingInto`); the test that claims to pin it stayed green |
| Mutation: delete the real re-check in `takeOrPark` | `a7598ed0` | rc=1, **1 FAIL**, via the production hook; the 200-attempt race probe stayed green |
| Probe: deterministic lost wakeup | `24a28d04` / `a7598ed0` | **strand + deadlock** / **no strand** |
| Probe: natural two-thread race, 20000 trials | `24a28d04` / `a7598ed0` / re-check-deleted mutant | **12** / **0** / **65** strands |
| Probe: `value` publication race, 200000 trials ×3 | master / `24a28d04` / `a7598ed0` | 10,3,6 / 3,1,3 / 13,8,12 nulls |
| Probe: `RESOURCE_CLOSED` from a foreign closer | both | reaches the fiber (`raised=resourceClosed`) |
| Probe: foreign non-owner `ready()` of a RUNNING fiber | both | enqueued, no refusal |
| Probe: `throwTo` → `ready` → timer `arm` → `step` | both | BLOCKED fiber re-entered; carrier throws out of `step()` |
| Probe: `parkLocked` overwrites `f.next` | both | caller's `Info` discarded; body never re-entered |
| Probe: `ContinueResume.frame().kind` | both | `2` == `Abi.RETURN_POINT` |
| Probe: concurrent `pollIngress` from two carriers | both | 200/200 timers fired, no exception, no double-fire |

---

## What W1.3..W1.8 may rely on, and whether they may start

**They may not start.** W1.2 is not integrable and the wave plan blocks
W1.3..W1.8 on W1.2 INTEGRATE. After the three blockers are fixed, they may rely
on: the `Message` hierarchy and its frozen `permits` list; `Scheduler.postToOwner`
appending to the owner's inbox under `RtsLock.LOCK`; `Capability.drainInbox()`
applying owner-side and forwarding on migrate with per-fiber FIFO preserved;
`step()`/`stepCapability` draining only the capability about to run; `Fiber.park`
binding `blockedOn`/`waitToken`/`BLOCKED` under the caller's guard with the
`WaitEdge` as the identity token; `applyWake` unlinking under the lock and
refusing a stale token with a counter; one `RtsLock` covering inbox, run queue,
MVar queues, TVar watchers and the trace; `HsException.RESOURCE_CLOSED` as the
Timer/NIO teardown outcome; and one carrier per capability.

They must **not** rely on: `ready()` being owner-enforced (it is not — O2T-2);
`MVar` installing a resume frame for them (that behaviour must change — O2T-3);
`MVar.value` being safely published (O2T-4 — **W1.3 owns this fix**); the
`MessageShutdown` apply arm being reachable; `Scheduler.throwTo` (W1.6 converts
it) or `Thunk` black-hole park (W1.7); or the two production mutation flags,
which must be gone.

**What the W1.1-r3 harness gets from this tip.** Everything design-r2 §3.4 asks
for, and it matches the table row for row: `pollIngress()`, `drainOwnerInbox(c)`,
`takeNext(c)` (under `RtsLock`), `resumeStm(f)`, `runOne(c, f)` — all
package-private, all called by production `step()` and `stepCapability(capId)`,
so the harness sequences the same methods production does rather than a parallel
scheduler. Plus `Fiber.park`, `Waker.postToOwner`, `Capability.drainInbox()`
public, `Scheduler.stepCapability(int)` public for a per-capability owner loop,
and `staleWakeRefused` as an observable counter. The harness must live in package
`ghcjvm.rts` in the test tree (the phases are package-private; `RtsIfaceCheck`'s
inventory fingerprint is unchanged, so no public API grew — WE-17 met). The one
caveat: `HarnessSeamDriver` is a minimal scaffold the r3 branch owns, and W1.1-r3
is expected to replace it, so the two branches will collide on that file —
serialize them or give the coordinator that file.
