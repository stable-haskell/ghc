# 03 — Adversarial review: RTS single-threaded evaluation core

**Reviewer:** read-only adversarial source review, no prior context.
**Tree:** `/Users/angerman/Projects/zw3rk/jvm-ghc`, branch `master`, HEAD `4b33af2d`
("Refresh handoff hashes for Goal 0011 activation evidence"), 2026-09-21.
**Scope:** `jvm/rts/src/ghcjvm/rts/{Dispatcher,Fiber,Thunk,ThunkUpdate,Pap,Apply,ApplyFrame,ApStack,Con,Info,Code,Abi,CafRegistry,CatchFrame,MaskFrame,UnderflowFrame,ProfileFrame,CaptureFrame,StackCapture,HsException,Stop,Linker,Loader,Json,Main}.java`
plus `jvm/rts/test/ghcjvm/rts/{SelfCheck,LitmusCheck}.java`. `AsyncUnwind`,
`AsyncResume`, `AsyncHarness`, `Scheduler` and `jvm/compiler/.../Codegen.java`
were read where a caller/callee path required it. Scheduler internals belong to
another reviewer; they appear here only where they close an evaluation-core path.
**Method:** full read of every listed file, then read-only execution of scratch
reproducers built from unmodified copies of the RTS sources under
`<scratch>/review/src/`. **No repository file was created, modified or deleted.**
Claims are labelled FACT / INFERENCE / HYPOTHESIS per INV-TEST-002, and each
finding carries VERIFIED-BY-EXECUTION / CONFIRMED-BY-READING / PLAUSIBLE.

---

## (a) Summary and maturity verdict

1. The dispatcher/frame kernel of ADR 0012 is faithfully built: constant Java
   depth, typed `Info` descriptors, two-lane registers, segmented explicit stack,
   slot-clearing pops, and a live-extent rule with a real high-water optimisation.
2. Everything that ADR 0012 covers is in good shape. Everything that **ADR 0013
   added on top of it — the black-hole state machine, its memory order, and its
   wake protocol — is materially incomplete**, and the tests that are supposed to
   prove it cannot fail.
3. `Abi.BLOCK` has **no resume point**. A fiber that parks on a black hole is
   restarted at `f.next`, so the block that issued `ENTER` runs again from the
   top, pushing its saved slots and return `Info` a second time (RC-2, verified).
4. A parked waiter is **never re-queued**: `Thunk.publish`/`revertBlackhole`
   clear `blockedOn` but never call `scheduler.ready`, which every other blocking
   subsystem does. Under the Goal 0009 scheduler the waiter is simply lost (RC-1,
   verified). ADR 0013 L3 forbids exactly this.
5. There is **no black-hole owner identity**, although ADR 0013 §2 writes
   `BLACKHOLE(owner)`. A self-referential thunk parks on its own black hole
   forever instead of `<<loop>>` (RC-3, verified). The Goal 0006 corpus contains
   `bot = bot` (`L01Bottom01`) and deliberately never forces it.
6. The ADR 0013 litmus harness is **not falsifying evidence**: L1, L2, L4 and L5
   run entirely on one Java thread. Replacing `setRelease`/`getAcquire` on
   `Thunk.state` with plain accesses leaves all twelve checks green (RC-4,
   verified by execution). The plants pass because they change program semantics,
   not because they weaken ordering.
7. `Fiber.stackSummary` recurses once per stack segment. At the corpus depth the
   ABI names (1,000,000 frames ⇒ 1,956 segments) `Fiber.uncaught()` throws
   `StackOverflowError` under `-Xss256k`, and at 512 KiB it emits a 15 MB,
   1,001,957-line diagnostic (RC-5, verified). Goal 0007's "deterministic stack
   summary, not an uncaught Java exception" fails at exactly the depth the goal
   advertises.
8. Async-interrupted thunks are a one-way door: the `ApStack` is published as the
   indirectee, never re-published as the computed value, and faults on the second
   force (RC-6, verified).
9. The hostile-manifest theme the 2026-09-15 review opened is still open and has
   grown: `Linker.repCode` and `Long.parseLong` throw unchecked exceptions that
   `Main` does not catch (exit 1, undocumented), and `Linker.plan` still recurses
   per import depth (RC-9, RC-10, both verified end-to-end through `Main.run`).
10. **Verdict: MATURE for the strict Goal 0005 subset; NOT MATURE for Goal
    0006/0008 laziness under contention.** The single-fiber, no-contention path is
    well built and well tested. The contended path (two fibers, one thunk) is
    unimplemented in two places and untested in all of them; it currently wedges.
    Goal 0006 acceptance criteria 2 and 4 ("repeated force across deterministic
    contenders", "black-hole detection … do not … wedge") and ADR 0013 L3/L4 are
    not actually met by the code — only by tests that hand-wake the waiter.

---

## (b) Findings

| ID | Sev | File:line | Claim | Confidence |
|---|---|---|---|---|
| RC-1 | CRITICAL | `Thunk.java:93-105,172-184`; `Scheduler.java:128-130` | A waiter woken by `publish`/`revertBlackhole` is never put back on a run queue; the fiber is lost | VERIFIED-BY-EXECUTION |
| RC-2 | CRITICAL | `Dispatcher.java:72-81`; `Scheduler.java:123-124`; `Codegen.java:1496-1506` | `Abi.BLOCK` has no resume point, so resuming re-runs the whole entering block and duplicates its frame pushes | VERIFIED-BY-EXECUTION |
| RC-3 | HIGH | `Thunk.java:120-133`, `:223-263` | No owner identity on `BLACKHOLE`; a self-referential thunk parks on its own black hole instead of `<<loop>>` | VERIFIED-BY-EXECUTION |
| RC-4 | HIGH | `LitmusCheck.java:55-109,112-167,303-355,358-424` | The ADR 0013 litmus suite is single-threaded and passes with release/acquire removed | VERIFIED-BY-EXECUTION |
| RC-5 | HIGH | `Fiber.java:460-491`, `:406-419` | `stackSummary` recurses per segment: `StackOverflowError` at corpus depth under `-Xss256k`; 15 MB diagnostic otherwise | VERIFIED-BY-EXECUTION |
| RC-6 | HIGH | `ApStack.java:45-65`; `AsyncUnwind.java:37-45`; `Thunk.java:265-273` | A resumed `ApStack` never updates its thunk and faults on the second force | VERIFIED-BY-EXECUTION |
| RC-7 | MEDIUM | `ThunkUpdate.java:22-34`; `Thunk.java:172-184` | A synchronous exception reverts the thunk, so the body re-evaluates; GHC installs a raise closure | VERIFIED-BY-EXECUTION |
| RC-8 | MEDIUM | `CatchFrame.java:36-46` | The handler runs at the saved mask; GHC runs a `catch` handler with async exceptions masked | CONFIRMED-BY-READING |
| RC-9 | MEDIUM | `Linker.java:360-375`, `:305`; `Main.java:79-85` | Manifest data produces unchecked Java exceptions that escape `Main` → exit 1, undocumented | VERIFIED-BY-EXECUTION |
| RC-10 | MEDIUM | `Linker.java:216,248` | `plan`/`instance` recurse per module-import depth; `StackOverflowError` escapes the typed catch | VERIFIED-BY-EXECUTION |
| RC-11 | MEDIUM | `Fiber.java:288-304`; `SelfCheck.java:585-591` | `segmentCount()` reports 1 unless an underflow frame is on top; the segmentation assertion is near-vacuous | VERIFIED-BY-EXECUTION |
| RC-12 | MEDIUM | `Dispatcher.java:58-71`; `Thunk.java:128-131` | `ENTER` is not a safe point: a lost claim loops without poll, live-extent check or fuel | CONFIRMED-BY-READING |
| RC-13 | MEDIUM | `Pap.java:77-92` | Every word argument is recorded as `REP_INT`, losing `Double#`/`Float#`/sub-word reps | CONFIRMED-BY-READING |
| RC-14 | MEDIUM | `Pap.java:78-80,99-101`; `Apply.java:26,39`; `Codegen.java:1057-1061` | Over-applied / zero-arity PAPs raise raw Java exceptions instead of `Abi.FAULT` | VERIFIED-BY-EXECUTION |
| RC-15 | LOW | `Info.java:66-69`; `Thunk.java:196-214` | `Info.thunk()` hardcodes `refArgs = 0`, so every in-process thunk test is a closed thunk | VERIFIED-BY-EXECUTION |
| RC-16 | LOW | `Linker.java:251`; `Loader.java:180` | Module class names are unnamespaced (open `L-rts-1`) | CONFIRMED-BY-READING |
| RC-17 | LOW | `ApStack.java:17,21,45-50` | `entered` is a plain one-shot flag; a `Code`+`Info` is allocated per capture | CONFIRMED-BY-READING |
| RC-18 | LOW | `Main.java:108-111` | `catch (RuntimeException \| Error)` turns `OutOfMemoryError` into exit 4 | CONFIRMED-BY-READING |
| RC-19 | LOW | `Fiber.java:255-263` | Pop underflow is an `ArrayIndexOutOfBoundsException`, not a typed fault | VERIFIED-BY-EXECUTION |
| RC-20 | LOW | `Linker.java:131-136` | Entry-binding selection is last-wins over `HashMap` order, with no duplicate refusal (open `L-rts-4`) | CONFIRMED-BY-READING |
| RC-21 | LOW | `Fiber.java:162-173,230-233` | With the test limit disabled, `grow` can return an array *smaller* than the reservation | VERIFIED-BY-EXECUTION |
| RC-22 | LOW | `Loader.java:122-141` | The class-file verifier runs (and resolves names) before the allowlist scan | PLAUSIBLE |

---

### RC-1 (CRITICAL) — a woken black-hole waiter is never re-queued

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
    // A waiter that stored blockedOn after this drain rechecks below.
  }
```

`revertBlackhole` (`Thunk.java:172-184`) has the identical body. Neither calls
`w.scheduler.ready(w)`. **FACT:** every other blocking subsystem does —
`MVar.java:75,150,161`, `TimerService.java:114,139`, `NioWait.java:155,188`,
`TVar.java:154`. **FACT:** `Scheduler.step` removes a fiber from the run queue
before dispatching and only re-adds it on `YIELD`
(`Scheduler.java:107,125-130`); `Abi.BLOCK` records `trace.add("block " + f.id)`
and nothing else.

**Failure scenario (VERIFIED-BY-EXECUTION).** Two fibers on one capability force
the same thunk; the owner yields once inside the body. Reproducer output:

```
R10 scheduler: owner suspends inside the thunk, contender parks on the black hole
  thunk state=2 (INDIRECTION=2)
  contender.blockedOn=null contender in runq? false runq size=0
  trace=[spawn 1 cap=0, spawn 2 cap=0, run 1 cap=0, yield 1, run 2 cap=0,
         block 2, run 1 cap=0, done 1, throwto-release 1 dead]
```

The thunk is published, the contender's `blockedOn` is cleared, and the contender
is on no run queue. `Scheduler.runUntilIdle()` returns with the fiber silently
dropped — not blocked, not runnable, not dead. This is the exact "lost wakeup"
ADR 0013 §3 (row *Owner drain / wake*, litmus L3) forbids, and it also breaks
`RTS-SEMANTICS.md:77` ("owner death cannot wedge a permanent black hole") for the
`revertBlackhole` path.

**Why the L3 litmus misses it:** `LitmusCheck.java:199-206` wakes the waiter by
hand (`waiter.next = new EnterThunk(t).entry(); Dispatcher.run(waiter);`) and
`SelfCheck.java:409` does the same. Both tests implement the missing runtime step
inside the test.

**Fix.** Give `Fiber` a `Waker` (or reuse `scheduler`) and call it from `publish`
and `revertBlackhole`, guarded for a null scheduler (the pre-scheduler harness).
Better: route every wake through one `Waker.ready(Fiber)` SPI so the five current
call sites and this one cannot drift again.

**Regression tests.** (−) `Scheduler` + two fibers + a thunk whose body yields
once: `runUntilIdle()` must leave both fibers `done`, and the contender must
observe the shared value. This fails on the parent. (+) the same test with a
single fiber, and an MVar-blocked fiber, both already pass — keep them adjacent so
a fix that breaks the MVar wake is caught.

---

### RC-2 (CRITICAL) — `Abi.BLOCK` has no resume point; the entering block re-runs

`jvm/rts/src/ghcjvm/rts/Dispatcher.java:72-81`:

```java
        case Abi.BLOCK -> {
          // Fiber parked (black-hole wait). Interruptible mask may deliver.
          int delivered = pollAsync(f, "block-wait");
          if (delivered >= 0) {
            status = delivered;
            continue;
          }
          // The Goal 0006 harness / later scheduler resumes it; this run returns BLOCK.
          return Abi.BLOCK;
        }
```

`f.next` is untouched on the park, and `Dispatcher.run` always restarts at
`status = Abi.CONTINUE` with `f.next.code.run(f.next.label, f)`
(`Dispatcher.java:19,34-35`). `Scheduler.step` resumes exactly that way
(`Scheduler.java:123-124`). **FACT:** the block that issued `ENTER` is re-entered
at its first instruction.

**FACT:** the compiler's `ENTER` sequence pushes state *before* returning `ENTER`
(`Codegen.java:1467-1506`): `reserve` → `pushW`/`pushR` of every saved local →
`pushInfo(returnLabel)` → `f.r[0] = target` → `ldc(Abi.ENTER); ireturn`.

**Failure scenario (VERIFIED-BY-EXECUTION).** A block with exactly that shape,
parked on a black hole and then resumed the way `Scheduler.step` resumes:

```
R1 black-hole BLOCK resume re-runs the entering block
  first run status=3 (BLOCK=3) depthRefs=3 blockedOn=true blockRuns=1
  after publish: blockedOn=null r0==thunk? true  f.next==caller entry? true
      return block saw saved=saved result=V
  resume status=8 blockRuns=2 depthRefs=3 fault=null
  stack after resume:
      <ret> 0w1r
      <stop> 0w0r
```

`blockRuns=2`: the block ran twice, pushed its saved local and return `Info`
twice, and the run ended with a leaked `<ret>` frame above `<stop>`. Had the
return block returned `Abi.RETURN` instead of `DONE` (the normal case), the
duplicate frame would be consumed as a **second return into the same
continuation** — the continuation executes twice on one call. Every allocation,
`MutVar` write and `Con` construction the block performed before the `ENTER` also
re-runs.

This violates INV-STACK-003 in spirit: at the `BLOCK` safe point the fiber's
"where to continue" lives only in the *Java bytecode offset* the block would have
reached, which is not recoverable; the RTS papers over it by restarting the block.

**Fix.** Record an explicit resume `Info` on the fiber at the park
(`f.next = <re-enter block>` before returning `BLOCK`), or make `Thunk.parkWaiter`
set `f.next` to a runtime-owned `ReEnter` block that does `return Abi.ENTER` with
`r[0]` already holding the thunk — which is precisely what
`SelfCheck.JustEnter` (`SelfCheck.java:684-701`) and
`LitmusCheck.EnterThunk` (`LitmusCheck.java:528-551`) do by hand. Promote that
block into the RTS and have `parkWaiter` install it. The same rule must hold for
every `Abi.BLOCK` producer (MVar, STM, timer, NIO) — check them in the
scheduler review.

**Regression tests.** (−) the R1 shape: a block that pushes one saved slot and a
return `Info`, parks on a black hole, resumes; assert `framesPushed` is unchanged
by the resume and that the return block runs exactly once. (+) the same block with
an already-evaluated thunk (no park) must still push exactly one frame.

---

### RC-3 (HIGH) — no black-hole owner; no `<<loop>>` detection

`jvm/rts/src/ghcjvm/rts/Thunk.java:120-133`:

```java
  public int enter(Fiber f) {
    int s = (int) STATE.getAcquire(this);
    if (s == INDIRECTION) {
      return enterIndirectee(f, payload);
    }
    if (s == BLACKHOLE) {
      return parkWaiter(f);
    }
    if (!STATE.compareAndSet(this, UNEVALUATED, BLACKHOLE)) {
      // Lost the claim; retry enter (observer path or contending claim).
      return Abi.ENTER;
    }
    return beginEvaluation(f);
  }
```

`state` is a bare `int` (`Thunk.java:47`); there is no owner field anywhere in the
class. **FACT:** ADR 0013 §2 specifies the state as `BLACKHOLE(owner)`, and §3's
owner-death row says "token-checked CAS → UNEVALUATED". Neither the owner nor the
token exists. `grep -rn "NonTermination\|<<loop>>"` over `docs/ goals/ jvm/`
returns nothing.

**Failure scenario (VERIFIED-BY-EXECUTION).** `x = x`:

```
R2 self-referential thunk (x = x)
  status=3 (BLOCK=3, FAULT=9) state=1 blockedOn==self? true fault=null
  -> the fiber that owns the black hole parks on its own black hole; no <<loop>>.
```

Native GHC raises `NonTermination` (`<<loop>>`) because the black hole is owned by
the current TSO. Here the *owner itself* becomes its own waiter: combined with
RC-1 the fiber is wedged with no diagnostic. Goal 0006 acceptance criterion 4
("Recursive/cyclic closure environments and black-hole detection do not overflow
the host stack or wedge") is therefore **not met by the implementation**. The Goal
0006 corpus does contain the case — `oracle/0006/corpus/L01Bottom01/L01Bottom01.hs`
has `bot = bot {-# NOINLINE bot #-}` — but its header says
"Reachable bottom CAF, **not entered on the success path**" and `entry` only forces
it for `n == 0`, which the driver never passes.

**Fix.** Store the owning `Fiber` (or a scheduler-issued token) alongside
`BLACKHOLE`; `parkWaiter` must compare it with `f` and raise `NonTermination`
when they are equal. The `revertBlackhole` CAS must then be token-checked, as
ADR 0013 §3 already requires, so a revert cannot steal a live owner's black hole.

**Regression tests.** (−) `bot = bot` forced: expect a `<<loop>>`-tagged
`HsException`, differential against the pinned oracle. (+) an indirect cycle
`a = b; b = a`; (+) a legitimate recursive-let thunk group (`xs = 1 : xs`) that
must *not* be reported as a loop.

---

### RC-4 (HIGH) — the ADR 0013 litmus harness cannot falsify the memory-order table

ADR 0013 §5 makes `LitmusCheck` the evidence for the ordering table and freezes
`N = 1000` with "Forbidden outcomes must be observed **zero** times".

**FACT:** L1, L2, L4 and L5 create no threads. L1's "correct path"
(`LitmusCheck.java:59-86`) publishes and reads back on the same thread:

```java
      while (steps++ < 8) {
        if (!ownerDone && rng.nextBoolean()) {
          t.publish(fresh);
          ownerDone = true;
        } else if (ownerDone || rng.nextBoolean()) {
          if (t.stateAcquire() == Thunk.INDIRECTION) {
            seen = t.payload();
            break;
          }
        }
      }
```

Under the JMM a single thread always sees its own writes in program order, so the
forbidden outcome is unreachable by construction. Only the "L3 concurrent"
sub-test (`LitmusCheck.java:243-276`) starts real threads, and it asserts a
liveness property, not an ordering one.

**Failure scenario (VERIFIED-BY-EXECUTION).** I copied the RTS sources unmodified
into scratch, ran the suite (12 `ok` lines, exit 0), then replaced
`STATE.setRelease(...)` with `STATE.set(...)` and `STATE.getAcquire(...)` with
`STATE.get(...)` in `Thunk.java` only — keeping the CAS — and re-ran:

```
ok L1 release-publish: 0 stale payloads in 1000
ok L1 plant: observed stale/null payload 1000/1000 times
ok L2 single-owner CAS: eval count 1 in 1000
...
ok L5 plant(b): Loader rejected <clinit> CAF cell
exit=0
```

All twelve checks still pass. The harness that ADR 0013 §5 and
`docs/testing/GOAL-0006-FREEZE.md` pin as the memory-order authority does not
detect the removal of the ordering it certifies. The plants pass for an unrelated
reason: `plantPublishStateBeforePayload(null)` (`Thunk.java:154-157`) writes a
*null payload*, so the plant is observable as a data-content difference on one
thread; `L2`'s plant double-increments a counter; `L4`'s plant just never reverts.

This is an INV-TEST-002/INV-TEST-003-adjacent integrity problem: the evidence
does not support the claim it is cited for. It is not a weakened test (nothing was
changed after a failure), but it is a test that was never able to fail.

**Fix.** Each of L1, L2, L4, L5 needs ≥2 real threads with a shared barrier and an
outcome histogram, or an explicitly documented downgrade of what the harness
proves (structural, not ordering) plus a separate ordering instrument. ADR 0013
§6 rejects jcstress; a hand-rolled two-thread harness with `Thread.onSpinWait`
and N×M interleavings is the minimum. Keep the existing single-threaded checks as
*structural* tests under a different name so the distinction is visible.

**Regression tests.** The plant for L1 must be the *ordering* plant (state
released before the payload is written, observed from a second thread), not the
null-payload plant. Verify the plant fails before shipping the fix.

---

### RC-5 (HIGH) — `stackSummary` recurses per segment and blows the host stack at corpus depth

`jvm/rts/src/ghcjvm/rts/Fiber.java:466-491`:

```java
  private static void summarize(StringBuilder sb, long[] words, Object[] refs, int w, int r) {
    while (r > 0) {
      Object top = refs[r - 1];
      if (!(top instanceof Info info) || info.code == null) {
        break;
      }
      ...
      if (info == UnderflowFrame.frame()) {
        SavedSegment prev = (SavedSegment) refs[r - 1];
        summarize(sb, prev.ws, prev.rs, prev.wsp, prev.rsp);
        return;
      }
```

`uncaught()` (`Fiber.java:406-419`) calls `stackSummary()` unconditionally, and
`Dispatcher.run` calls `uncaught()` on an unhandled `RAISE`
(`Dispatcher.java:93-95`).

**Failure scenario (VERIFIED-BY-EXECUTION).** A fiber with 1,000,000 explicit
frames — the depth `Abi.java:73-79` names as the corpus maximum ("S04Deep, depth
1,000,000") — spills into 1,956 segments:

```
--- 1,000,000 frames -Xss256k
segments=1 depthRefs=2003913
stackSummary threw StackOverflowError at segments=1
uncaught() threw StackOverflowError

--- 1,000,000 frames -Xss512k
summary lines=1001957 chars=15033264
uncaught() -> 9 message chars=15033278
```

Two defects in one path:

1. **`-Xss256k`** — the exact stack ADR 0012's obligation list names
   ("deep recursion passes under `-Xss256k` and under `-Xint`") — an uncaught
   Haskell exception on a deep stack produces a host `StackOverflowError`.
   `Main.java:105-107` catches it and prints
   `"host StackOverflowError, which ADR 0012 forbids"` with exit 4, so a correct
   program is reported as an RTS ADR violation and the deterministic summary the
   Goal 0007 interface map §4 promises ("Uncaught raise ends the run with a
   deterministic stack summary … not an uncaught Java exception") is lost.
2. **At any larger `-Xss`** the diagnostic is a 15 MB, 1,001,957-line stderr
   dump. `RTS-SEMANTICS.md:100-112` asks for a bounded incident bundle;
   `docs/operations/RESOURCE-BUDGETS.md` governs log growth.

**Fix.** Make `summarize` iterative over segments (the `SavedSegment` chain is
already a linked list — the same de-recursion `Linker.staticValue` documents at
`Linker.java:262-268`), and bound the summary: top *k* frames, a
`… N more frames …` elision, bottom *k*. Keep the full walk behind a flag.

**Regression tests.** (−) 1,000,000 frames under `-Xss256k`: `uncaught()` must
return `Abi.FAULT` with a bounded message. (+) a 3-frame stack must still print
every frame, byte-identical to today, so the capture determinism test
(`SelfCheck.java:593-605`) keeps its meaning.

---

### RC-6 (HIGH) — a resumed `ApStack` never updates its thunk and faults on re-entry

`jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:37-45` publishes the frames *above* the
`<update>` frame and drops the update frame itself:

```java
      if (top == ThunkUpdate.frame()) {
        f.popR(); // Info
        Object raw = f.popR();
        if (raw instanceof Thunk thunk) {
          List<ApStack.FrameSnap> chunk = new ArrayList<>(accum);
          Collections.reverse(chunk); // bottom-first
          thunk.publishApStack(new ApStack(chunk));
          accum.clear();
        }
        continue;
      }
```

`publishApStack` → `publish` (`Thunk.java:112-114`), so the thunk's state becomes
`INDIRECTION` with an `ApStack` payload. `Thunk.enterIndirectee`
(`Thunk.java:265-273`) then runs the `ApStack` directly, with **no new claim, no
black hole and no `<update>` frame**, and `ApStack.Enter.run`
(`ApStack.java:47-50`) refuses a second entry:

```java
      if (entered) {
        return f.fault("ApStack entered twice");
      }
```

**Failure scenario (VERIFIED-BY-EXECUTION):**

```
R4 ApStack re-entry
  force #1: status=8 fault=null
  force #2: status=9 fault=ApStack entered twice
```

So a thunk interrupted by an async exception, whose exception is caught, is
(a) never updated with the value its resumption computes — every later force
re-runs the suspended computation, contradicting "Entering an `ApStack` … does not
re-run the thunk body (noDuplicate / non-replay)" (`ApStack.java:10-12`) at the
level of the *whole* suspension — and (b) hard-faults on the second force. Goal
0008 AC4 ("`noDuplicate`-protected observable-effect cases do not replay") is
tested only for a single force: `AsyncCheck.java:181-187` asserts the payload
*is* an `ApStack` and never re-enters it.

**Fix.** Re-claim the thunk when entering an `ApStack` indirectee: push a fresh
`<update>` frame for the thunk before restoring the captured frames, so the
resumption's result is published and a second force sees a value. GHC's
`AP_STACK` entry does exactly this. Then `entered` can go away.

**Regression tests.** (−) interrupt a thunk mid-body, catch, force twice, assert
both forces return the same value and the body's effect count is 1. (+) interrupt,
catch, never force again — the existing `AsyncCheck` case.

---

### RC-7 (MEDIUM) — a synchronous exception re-opens the thunk, so the body re-evaluates

`jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:22-34`:

```java
  @Override
  public int unwind(Fiber f) {
    if (f.deliveringAsync) {
      // Async packaging is owned by AsyncUnwind; this path is sync-only.
      return f.fault("UPDATE sync unwind entered during async delivery");
    }
    f.popR();
    Object raw = f.popR();
    if (raw instanceof Thunk thunk) {
      thunk.revertBlackhole();
    }
    return Abi.RAISE;
  }
```

**Failure scenario (VERIFIED-BY-EXECUTION):**

```
R3 synchronous exception inside a thunk -> revert -> re-evaluation
  force #1: status=9 state=0 evals=1
  force #2: status=9 state=0 evals=2
  -> body evaluated 2 times (GHC updates the thunk with a raise closure).
```

**INFERENCE:** native GHC's `raiseExceptionHelper` updates the thunk's updatee
with a `raise` closure, so re-entering re-raises the *same* exception without
re-running the body. The divergence is observable for any thunk whose body has an
effect (`unsafePerformIO`), whose evaluation is expensive, or whose second
evaluation could produce a *different* exception or diverge.

This is a **declared** choice — `docs/testing/GOAL-0008-FREEZE.md:46` says
"sync path keeps Goal 0007 revert" and `GOAL-0007-INTERFACE-MAP.md:33,46` says
"revert black hole, pop" — but I found no record of it as a **GHC divergence**
with a differential case pinning the difference, which INV-TEST-002 and the
"target-defined behavior" discipline call for.

**Fix / decision.** Either implement the raise closure (a `Thunk` whose body
re-raises a stored `HsException`, published as the indirectee), or record it as a
named target-defined divergence in `docs/architecture/SELECTED-SEMANTICS.md` with
a differential case that demonstrates the difference and an owning goal.

**Regression tests.** (−) `x = unsafePerformIO (effect >> throw E)` forced twice
inside `catch`: effect count must be 1 (or the divergence must be recorded and
the expected count pinned). (+) a non-throwing thunk forced twice: body count 1,
already covered by `SelfCheck.java:372-379`.

---

### RC-8 (MEDIUM) — the catch handler runs at the saved mask, not masked

`jvm/rts/src/ghcjvm/rts/CatchFrame.java:36-46`:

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

**INFERENCE:** `Control.Exception.catch` documents that the handler is called with
asynchronous exceptions masked; GHC's RTS raises the TSO to
`BLOCKEX|INTERRUPTIBLE` before entering the handler when it was not already
blocked. Here the handler runs at exactly the mask recorded at `catch#` — which
may be `Abi.UNMASKED`. `skipAsyncPoll` suppresses exactly **one** delivery
(`Dispatcher.java:107-110`), so the second safe point inside the handler can
deliver.

This is latent today — JSTG v2 has no `catch`/`raise` form
(`GOAL-0007-INTERFACE-MAP.md:23-27`), so `CatchFrame` is reachable only from
`SelfCheck`/`AsyncCheck` — but it is the semantics Goals 0008/0009 will inherit,
and `AsyncCheck`'s mask matrix (`AsyncCheck.java:55-84`) asserts delivery/holding
*before* the handler, never the mask *during* it.

**Fix.** On `unwind`, set `f.mask = max(savedMask, Abi.MASKED_INTERRUPTIBLE)` and
push a `<mask>` frame carrying `savedMask` so the restore is explicit and
inspectable, then drop `skipAsyncPoll` (it is a one-shot approximation of the same
thing).

**Regression tests.** (−) an unmasked `catch` whose handler hits two safe points
with two pending async requests: neither may be delivered inside the handler.
(+) a handler that explicitly unmasks must receive one.

---

### RC-9 (MEDIUM) — manifest data still escapes as unchecked Java exceptions

`jvm/rts/src/ghcjvm/rts/Linker.java:360-375`:

```java
  static byte repCode(String rep) {
    return switch (rep) {
      case "lifted", "unlifted", "boxed" -> Abi.REP_REF;
      ...
      default -> throw new IllegalArgumentException("representation " + rep);
    };
  }
```

and `Linker.java:305`: `f.words.add(Long.parseLong(Json.str(am.get("word"), "word")));`

`Main.java:79-85` catches only `Linker.Refused`, `Loader.Rejected`,
`Json.Refused` and `IOException` around linking.

**Failure scenario (VERIFIED-BY-EXECUTION)** — a jar whose manifest declares
`"field_reps": ["NOT-A-REP"]`, driven through the real `Main.run`:

```
R13 Main.run on a jar whose manifest has an unknown representation
  Main.run propagated java.lang.IllegalArgumentException: representation NOT-A-REP
  -> the JVM prints a trace and exits 1
```

Exit 1 is not in the documented set (`Main.java:27-28`: 0/2/3/4/5). This is the
same theme the 2026-09-15 review filed as `L-rts-2` (still open at HEAD,
untracked outside that report) and the sibling of the `Json` depth bug it filed
as M4 — which *was* fixed (`Json.MAX_MANIFEST_DEPTH`, `Json.java:40-49`, with the
symptom written down in the javadoc), but only for `Json`.

**Fix.** Make every parse of jar-provided data return a typed refusal: change
`repCode` to throw `Refused`, wrap `Long.parseLong`, and add a
`catch (RuntimeException | StackOverflowError)` backstop around the whole link
block in `Main.run` mapping to `EXIT_LOAD` with the offending manifest named.

**Regression tests.** (−) one jar per malformed field (`rep`, `word`,
`static_def` naming an unknown binding, `static_def` with an unknown constructor —
`Linker.java:347,357`): each must exit 3 or 5 with a named reason.
(+) the well-formed jar must still link.

---

### RC-10 (MEDIUM) — `Linker.plan`/`instance` recurse per module-import depth

`Linker.java:216` (`plan(target.module());`) and `Linker.java:248`
(`imports[j] = instance(p.importModules()[j]).info(...)`).

**Failure scenario (VERIFIED-BY-EXECUTION)** — a 20,000-module import chain:

```
R8 deep module import chain in Linker.plan/instance
  StackOverflowError escapes Linker.plan (depth 20000)
```

The same file explicitly de-recursed the *static* builder for this reason
(`Linker.java:262-268`: "a chain of top-level constructors can be longer than the
Java stack allows (periodic review H1)"); the module graph did not get the same
treatment. Open as `L-rts-3` since 2026-09-15.

**Fix.** Work-list both passes (topological order over the import graph, cycle
detection already exists via `planning`).

**Regression tests.** (−) a 50,000-module chain must produce a typed refusal or
link, never `StackOverflowError`. (+) a 3-module chain links; a 2-module cycle is
refused (already covered).

---

### RC-11 (MEDIUM) — `segmentCount()` is wrong away from a segment boundary

`Fiber.java:288-304` walks only while the *top* reference slot is the underflow
frame:

```java
  int segmentCount() {
    int n = 1;
    Object[] walkR = rs;
    int walkRsp = rsp;
    while (walkRsp > 0) {
      Object top = walkR[walkRsp - 1];
      if (!(top instanceof Info info) || info != UnderflowFrame.frame()) {
        break;
      }
```

**VERIFIED-BY-EXECUTION:** a fiber with 1,000,000 `<profile>` frames has 1,956
underflow links (derived: `summarize` emitted 1,001,957 lines = 1,000,000 +
`<stop>` + 1,956, and `stackDepthRefs()` = 2,003,913 = 2,000,000 + 1 + 2×1,956),
while `segmentCount()` returns **1**.

`SelfCheck.java:570-591` ("segment: filling spills into a second segment",
`segments.segmentCount() >= 2`) passes only because the fill loop `break`s the
instant `framesPushed` jumps, i.e. while the underflow frame is still on top. The
test therefore never observes a multi-segment stack in a realistic state, and the
same method is the only observable a future segmentation test would reach for.

**Fix.** Track a segment counter on `Fiber` (incremented in `spillSegment`,
decremented in `restoreSegment`), or walk the `SavedSegment` chain from the
current segment's *bottom* rather than its top.

**Regression tests.** (−) push 4,000 frames without stopping at a boundary;
`segmentCount()` must be ≥ 4. (+) an empty fiber reports 1.

---

### RC-12 (MEDIUM) — `Abi.ENTER` is not a safe point

`Dispatcher.java:58-71` handles `ENTER` without calling `pollAsync`, without the
live-extent check, and without touching fuel; `Thunk.enter` returns `Abi.ENTER`
again when the claim CAS is lost (`Thunk.java:128-131`), and `parkWaiter` returns
`Abi.ENTER` on both `UNEVALUATED` rechecks (`Thunk.java:242-245,257-260`).

**INFERENCE:** under contention with `revertBlackhole` (owner death, or the sync
unwind of RC-7) two fibers can alternate claim/revert, leaving one spinning in the
`ENTER → ENTER` arm with no async delivery, no yield and no fault — a livelock
that is invisible to masking and to `--check-live-extent`. ADR 0012 §5 names the
dispatcher loop between two blocks as *the* safe point; the `ENTER` arm silently
is not one.

**Fix.** Bound the retry (decrement fuel per retry and `YIELD` at zero), and run
the same poll/live-extent code the `CONTINUE` arm runs. Factoring the safe-point
preamble into one private method would make the omission impossible.

**Regression tests.** (−) a thunk reverted on a timer while a fiber retries:
the fiber must yield and deliver a pending async within `poll_fuel` retries.
(+) a single lost claim followed by a successful one still completes.

---

### RC-13 (MEDIUM) — PAPs lose word-argument representations

`Pap.java:77-92`:

```java
  public Object applyWord(long w) {
    ...
    byte[] nr = new byte[argReps.length + 1];
    System.arraycopy(argReps, 0, nr, 0, argReps.length);
    nr[argReps.length] = Abi.REP_INT;
```

Every word-lane argument is tagged `REP_INT`, whatever it is. `Abi.java:43-53`
distinguishes eleven representations, and `Fiber`'s javadoc records that
`Float#`/`Double#` travel in the word lane *as raw bits*. `RTS-SEMANTICS.md:31`
requires "PAPs retain argument representations".

**CONFIRMED-BY-READING.** No current consumer reads `argReps` (the field is
public and only written), so this is latent — but it is exactly the metadata a
profiler, a stack walker, an `ApStack` capture of a PAP, or an FFI callback (Goal
0015) would need, and it will be wrong by then rather than absent.

**Fix.** Take the representation as a parameter (`applyWord(long w, byte rep)`);
the compiler already knows it at the call site (`Codegen.java:1050-1057` selects
`applyRef`/`applyWord` from `v.ref()`). Add an assertion that
`argReps[i]` agrees with `fun`'s declared argument reps on saturation.

**Regression tests.** (−) build a PAP over `Double# -> Int# -> …`, saturate, and
assert `argReps` matches the function's declared reps. (+) the existing
all-`Int#` case.

---

### RC-14 (MEDIUM) — the apply path signals errors with raw Java exceptions

`Pap.java:78-80` and `:99-101`:

```java
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
```

`Apply.applyWord`/`applyRef` (`Apply.java:26,39`) call these without a guard, so
the exception unwinds through `Dispatcher.run` into `Main`'s
`catch (RuntimeException | Error)`. The compiler adds a second such path:
`Codegen.java:1057-1061` emits `checkcast ghcjvm/rts/Pap` after
`Pap.applyRef`/`applyWord` with the comment "Under-saturation must yield another
Pap, not Saturated" — a `ClassCastException` on any arity miscount.

**Failure scenario (VERIFIED-BY-EXECUTION):**

```
R5 apply to a zero-arity function value / already-saturated PAP
  arityLeft=0
  raw Java exception escapes Apply: java.lang.IllegalStateException: PAP is already saturated
```

`Pap.ofFunction` (`Pap.java:59-65`) accepts a `FUNCTION` `Info` with
`wordArgs + refArgs == 0` and produces `arityLeft = 0`; applying to it throws.
`Apply.asPap` also faults cleanly on a `Con` or `null` target
(`Apply.java:72-74`) but has no arm for an `ApStack` target.

**INFERENCE on reachability:** a zero-arity `FUNCTION` `Info` should not be
produced by the compiler (zero-arity bindings are thunks —
`Admission.isThunkShape`, `Codegen.java:280`), so this is a defence-in-depth gap
rather than a live bug. It nonetheless contradicts
`GOAL-0007-INTERFACE-MAP.md:64-65` ("`Abi.RAISE` is the only way generated or
runtime code starts an unwind. The dispatcher does not catch `Throwable` …").

**Fix.** Return `f.fault(...)` from `Apply` for a saturated/zero-arity PAP and
for a non-`Pap`, non-`Info` target; keep the `IllegalStateException` only in the
`Pap` constructor's argument validation, which runs on the linking thread.

**Regression tests.** (−) `Apply.applyWord` on a zero-arity PAP must return
`Abi.FAULT` with a named message. (+) the existing unary saturation case
(`SelfCheck.java:462-466`).

---

### RC-15 (LOW) — `Info.thunk()` hardcodes `refArgs = 0`

`Info.java:66-69`:

```java
  public static Info thunk(Code code, int label, String name) {
    return new Info(code, label, Abi.THUNK, name, 0, 0, 0, 0, 0, new byte[0]);
  }
```

`Thunk.beginEvaluation` writes the captured free variables into `f.r[0..]`
(`Thunk.java:203-211`), and `Fiber.liveExtentViolation` treats every reference
register at or above `i.refArgs` as stale (`Fiber.java:441-445`).

**VERIFIED-BY-EXECUTION:**

```
R6 thunk with free reference variables under --check-live-extent
  status=9 (FAULT=9) fault=live extent: reference register 0 is stale before withfree
```

**FACT:** the compiler does not use this factory — it sets `spec.refArgs` from the
free-variable lane counts (`Codegen.java:705-714`) — so production is unaffected.
The consequence is a **coverage** one: every in-process thunk in `SelfCheck`,
`LitmusCheck` and `AsyncCheck` is built with `Info.thunk(...)`
(`SelfCheck.java:312`, `LitmusCheck.java:481,508`, `AsyncCheck.java:157,173,309`),
hence closed; no unit test ever exercises `Thunk.setEnv`, free-variable install,
or a recursive let group's sibling references.

**Fix.** Give the factory the lane counts
(`Info.thunk(code, label, name, wordArgs, refArgs)`) and add one open-thunk test.

---

### RC-16 … RC-22 (LOW)

- **RC-16 — module classes are unnamespaced.** `Linker.instance` passes the class
  name as its own reference prefix (`Linker.java:251`:
  `loader.load(p.className(), p.className())`) and `Loader.allowed` admits
  `name.equals(prefix)` (`Loader.java:180`). A jar may therefore name its module
  class `ghcjvm/rts/<anything>` and have its constructor run at link time. Open as
  `L-rts-1` since 2026-09-15; `java.*` is still excluded by `defineClass` and
  parent-first delegation keeps real RTS names resolving to the real classes
  (INFERENCE). Fix: require the module class to live under its unit/module prefix
  and check it before `load`.
- **RC-17 — `ApStack` one-shot flag and per-capture allocation.**
  `private boolean entered;` (`ApStack.java:17`) is plain and non-volatile, and
  each `ApStack` allocates a fresh `Enter` `Code` plus an `Info`
  (`ApStack.java:21`). Under Goal 0009's multi-capability mode two fibers could
  both pass the guard. Fixing RC-6 removes the flag.
- **RC-18 — `Main` catches `Error`.** `Main.java:108-111`
  (`catch (RuntimeException | Error e)`) turns `OutOfMemoryError` into
  `EXIT_FAULT` with a one-line message. `RTS-SEMANTICS.md:88` says never to catch
  `Throwable` broadly and reinterpret VM-fatal conditions. The launcher boundary is
  a defensible place for it, but OOM and `LinkageError` should be re-thrown or
  reported distinctly from a Haskell fault.
- **RC-19 — pop underflow.** `Fiber.popR`/`popW` (`Fiber.java:255-263`) index
  without a bound; verified `ArrayIndexOutOfBoundsException: Index -1`. Companion
  to the open `L-rts-7` (unbounded pushes).
- **RC-20 — last-wins entry selection.** `Linker.link` (`Linker.java:131-136`)
  iterates a `HashMap` and assigns without `break`, so two candidate entry
  bindings resolve in hash order. Open as `L-rts-4`. Fix: refuse a duplicate.
- **RC-21 — `grow` can shrink.** `Fiber.grow` caps at `stackLimit`
  (`Fiber.java:230-233`) while `disableLimitForTest` skips the limit check
  (`Fiber.java:162`). Verified: `reserve(0, 2000)` on a limit-8 fiber with the
  test flag set returns `true`, then `pushR` throws
  `ArrayIndexOutOfBoundsException: Index 8 out of bounds for length 8`. Test-only
  today (the production limit check guarantees `needed ≤ stackLimit`), but the
  negative control at `SelfCheck.java:539-543` relies on this flag.
- **RC-22 — verifier runs before the allowlist (PLAUSIBLE).** `Loader.check`
  runs `ClassFile.verify(model)` with `ClassHierarchyResolver.defaultResolver()`
  as fallback (`Loader.java:122-127`) *before* the constant-pool allowlist loop
  (`Loader.java:133-141`). A hostile class file therefore gets its names resolved
  through the system class loader's resources first. I did not demonstrate an
  escalation (the default resolver parses resources rather than initialising
  classes on JDK 25), so this is a hardening note: scan the pool first, then
  verify.

---

## (c) Test-coverage gaps

What `SelfCheck` (702 lines, ~40 checks) and `LitmusCheck` (552 lines, 12 checks)
**do not** exercise. Each line is a FACT about the two files.

**Evaluation / thunks**
- No self-referential or mutually-recursive thunk is ever forced (RC-3). The
  corpus's `bot = bot` is explicitly on the unreached path.
- No thunk with free variables: every in-process thunk uses `Info.thunk(...)`,
  which makes an open thunk fail the live-extent check (RC-15). `Thunk.setEnv`
  has no test at all.
- No test re-enters a thunk after a sync unwind (RC-7) or after an async
  `ApStack` publish (RC-6). `SelfCheck.java:512-514` asserts the state reverted to
  `UNEVALUATED` and stops there.
- No test drives `Thunk.dropWaiter`/`dropWaiterForAsync`, or a waiter cancelled by
  an async exception while parked.
- No test where a *parked* fiber is resumed by the runtime rather than by the
  test re-pointing `f.next` (RC-1, RC-2). `SelfCheck.java:409` and
  `LitmusCheck.java:201` both hand-wake.

**PAP / apply**
- `papApply` covers word-only undersaturation, one ref saturation, and one unary
  saturating apply. Not covered: mixed word/ref argument order (the lane-order
  assumption in `Pap.enter`, `Pap.java:122-129`), PAP-of-PAP, oversaturation
  through a chain of `ApplyFrame`s, `Pap.enter` register-capacity refusal
  (`Pap.java:119-121`), `Apply` on a `Con`/`ApStack`/`null` target, zero-arity
  (RC-14), and `argReps` correctness (RC-13).

**Stack / frames**
- `Code.unwind`'s default arm (pop `wordSlots` + `refSlots`) is never driven by a
  frame that has both word and reference slots.
- `Dispatcher`'s `RETURN` arm, `YIELD` arm and default "status N is not
  implemented" arm have no in-process test (already noted as `L-rts-10` in the
  2026-09-15 review; still true).
- Nested `catch`, an exception raised *inside* a handler, and `catch` +
  `<underflow>` + `<update>` in one unwind are untested. Mask state *during* a
  handler is untested (RC-8).
- Multi-segment stacks are only observed at a segment boundary (RC-11); the
  segment restore path is driven once, by hand
  (`SelfCheck.java:588`: `UnderflowFrame.frame().code.run(0, segments)`).
- `stackSummary` is tested on a 3-frame stack only (RC-5).

**Memory model**
- L1/L2/L4/L5 are single-threaded and pass with the ordering removed (RC-4).
  Only `L3 concurrent` (`LitmusCheck.java:243-276`) starts threads, and it asserts
  liveness. `CafRegistry`'s `ConcurrentHashMap` is never exercised concurrently.
- No test covers `Thunk.publish` racing `parkWaiter`'s `blockedOn` store from two
  real threads — the one race the recheck at `Thunk.java:249-261` exists for.

**Link / load / parse**
- `Loader.load`, `findClass`, duplicate-define, and the shard-class path
  (`prefix + "$"`, `Loader.java:180`) have no in-process test. **HYPOTHESIS:** a
  shard class referenced at run time would fail to load, because `findClass`
  unconditionally throws (`Loader.java:100-103`) and only the module class is ever
  defined; ADR 0012 §1 provides for shards, so this will surface when a module
  first exceeds a class limit.
- No malformed-manifest test in process: bad `rep`, bad `word`, unknown
  `static_def` target, duplicate module, duplicate entry, deep import chain
  (RC-9, RC-10, RC-20).
- `Json` negative coverage is good (10 cases) but has no `MAX_MANIFEST_DEPTH`
  boundary case (127/128/129) and no test that the *unbounded* `parse(byte[])`
  overload is used only where the javadoc says.

**Launcher**
- No test of `Main.run`'s exit statuses at all from Java; the exit contract is
  covered only by the Python e2e suites.

---

## (d) Proposed decomposition of `jvm/rts`

Today `jvm/rts/src/ghcjvm/rts/` is **one flat package of 46 files** and
`jvm/rts/test/ghcjvm/rts/` declares the *same* package, so tests are insiders
rather than clients (`SelfCheck.java:96-104` even reaches `Fiber.rsp` by
reflection). Package-private access is load-bearing across ~20 files. Parallel
ownership is not possible without a split.

### Proposed modules

| Module | Contents | Depends on |
|---|---|---|
| `rts-abi` | `Abi`, `Info`, `Code` | — |
| `rts-stack` | `Fiber` registers + segmented stack + live extent, `UnderflowFrame`, `StackCapture` | `rts-abi` |
| `rts-core` | `Dispatcher`, `Thunk`, `ThunkUpdate`, `Pap`, `Apply`, `ApplyFrame`, `Con`, `ApStack` | `rts-abi`, `rts-stack` |
| `rts-exn` | `HsException`, `CatchFrame`, `MaskFrame`, `ProfileFrame`, `CaptureFrame`, `Stop`, `AsyncUnwind`, `AsyncResume` | `rts-abi`, `rts-stack` |
| `rts-link` | `Json`, `Loader`, `Linker`, `CafRegistry`; `Main` in its own `rts-launch` | `rts-abi` only |
| `rts-conc` | `Scheduler`, `Capability`, `MVar`, `TVar`, `Stm`, `StmTxn`, `SparkPool`, `TimerService`, `NioWait`, `WaitEdge`, `BoundThread`, `AsyncHarness`, `AsyncReq` | `rts-abi`, `rts-stack`, SPIs |
| `rts-mem` | `ByteArray`, `HsArray`, `MutVar`, `Addr`, `NativeSegment`, `StableTable` | `rts-abi` |

### Minimal stable interfaces between them

Four small SPIs carry every cross-module edge, and each one also fixes a finding:

1. **`Waker`** — `void ready(Fiber f)`. `rts-core` calls it from `Thunk.publish`
   and `revertBlackhole`; `rts-conc` implements it with `Scheduler.ready`; the
   pre-scheduler harness implements a no-op. **Fixes RC-1** and removes the
   `Fiber.scheduler` field's hard type dependency on `rts-conc`.
2. **`Blocker`** — `void cancel(Fiber f)`. Implemented by `Thunk`, `TVar`,
   `NioWait.Registration`, `TimerService.Handle`. Replaces the `instanceof` chain
   in `Fiber.clearBlockForAsync` (`Fiber.java:346-364`), which is today the single
   worst coupling in the tree: the stack/fiber module names four subsystems.
3. **`ResumePoint`** — `Info resumeInfo()` set on the fiber before any
   `Abi.BLOCK`. The dispatcher runs it on resume instead of restarting `f.next`.
   **Fixes RC-2** and makes the park contract checkable (`assert f.resumeInfo() != null`
   whenever a block returns `BLOCK`).
4. **`Stack`** — `reserve / pushW / pushR / pushInfo / popW / popR / topInfo /
   snapAndPop / popFrameSlots / stackDepth* / summary`. The only surface
   `rts-core`, `rts-exn` and generated code need; `Fiber.SavedSegment` becomes
   private to `rts-stack`.

### Cross-file couplings that obstruct this today

| Coupling | Where | Obstructs |
|---|---|---|
| `Fiber` has ~22 public mutable fields owned by four different subsystems (`stmWatchTokens`, `stmResumeBody`, `stmResumeTrace`, `asyncHarness`, `scheduler`, `blockedOn`, `deliveringAsync`, `skipAsyncPoll`, `inAccelerator`, `yieldToScheduler`) | `Fiber.java:44-113` | every split; `Fiber` is the god object |
| `Fiber.clearBlockForAsync` switches on `Thunk \| TVar \| NioWait.Registration \| TimerService.Handle` | `Fiber.java:346-364` | `rts-stack` → `rts-core`/`rts-conc` inversion |
| `Fiber.SavedSegment` is package-private and read by `UnderflowFrame` and `Fiber.summarize` | `Fiber.java:136-150`, `UnderflowFrame.java:23-26` | moving `UnderflowFrame` out of `rts-stack` |
| Package-private `Fiber` methods used by `rts-exn`/`rts-conc`: `resumeSnap`, `peekTopInfo`, `snapAndPop`, `popFrameSlots`, `restoreSegment`, `enqueueAsync`, `pollAsync`, `hasPendingAsync`, `pendingAsyncCount`, `segmentCount`, `disableLimitForTest` | `Fiber.java:271-392` | any package boundary |
| Package-private `Thunk` test/harness methods: `tryClaimForTest`, `installUpdateFrameForTest`, `plantPublishStateBeforePayload`, `plantStatePlain`, `revertOwnerDeathForTest`, `clearWaitersForTest`, `dropWaiterForAsync` | `Thunk.java:135-194,275-277` | tests must stay in-package; plants ship in production code |
| `Dispatcher` names `Thunk`, `ApStack`, `Pap`, `Con`, `AsyncHarness`, `AsyncReq`, `AsyncUnwind` directly | `Dispatcher.java:58-128` | `rts-core` ↔ `rts-exn`/`rts-conc` |
| `Loader.RTS_ALLOWLIST` is a hard-coded list of 20 internal class names | `Loader.java:36-56` | any package rename is an ABI break; the allowlist and `Abi.RTS_ABI` must move together |
| `Linker` mixes manifest parsing, reachability, static construction, class loading and instantiation in 396 lines | `Linker.java` | splitting `rts-link` further |
| Tests declare `package ghcjvm.rts;` and use reflection on private fields | `SelfCheck.java:2,96-104` | making any field private |

**Suggested order** (each step is independently buildable and reviewable):
`rts-abi` first (it is already dependency-free and is the compiler-shared
contract); then `rts-link` (it only needs `rts-abi`, and isolating it makes the
RC-9/RC-10/RC-16 hardening a single-owner slice); then the `Waker`/`Blocker`
SPIs, which unblock `rts-conc`; then `rts-stack`/`rts-core`/`rts-exn`, which must
be one writer until `ResumePoint` lands because RC-2 spans all three.
`Loader.RTS_ALLOWLIST` and `Abi.RTS_ABI` must be bumped together in the same
commit as any rename, and `jvm/compiler/.../Codegen.java`'s `ClassDesc` constants
(`Codegen.java:74-85`) move with them.

---

## (e) Open questions

1. **Is a black-hole `BLOCK` reachable from compiled Haskell today?** It needs two
   fibers, which needs `forkIO`, which Goal 0009 owns. If it is not yet reachable,
   RC-1/RC-2 are *blockers for Goal 0009* rather than live bugs — but they are
   already exercised by `SchedCheck`-style code paths and should be fixed before
   the goal that would first hit them, not after.
2. **Was ADR 0013's "N = 1000 … interleavings" understood as
   single-threaded?** §5 says "deterministic harness iterations (or
   interleavings)". If single-threaded was the intent, the ADR's memory-order
   table has no evidence and should say so; if not, the freeze's zero-observation
   claim needs re-deriving on a real harness. This needs an operator decision
   because ADR 0013 is accepted and `GOAL-0006-FREEZE.md` pins it.
3. **Is the sync-revert (RC-7) a recorded GHC divergence or an unrecorded one?**
   `GOAL-0008-FREEZE.md:46` states the mechanism; I found no entry in
   `docs/architecture/SELECTED-SEMANTICS.md` or a differential case naming the
   difference from GHC's raise closure.
4. **Do the ten `L-rts-*` findings from `docs/research/CODEBASE-REVIEW-2026-09-15.md`
   have an owner?** `L-rts-1/2/3/4/5/6/7` are all still true at HEAD and appear in
   no goal, ADR, or register outside that report. `M4` (the `Json` depth bug) was
   fixed; the rest were not.
5. **Shard classes.** ADR 0012 §1 provides for them, `Loader.allowed` admits
   `prefix + "$"`, but `Loader.findClass` refuses to define anything on demand and
   only the module class is ever `load`ed. Is a shard meant to be an inner class of
   the module class (defined by the same `defineClass`) or a separate class file?
   The answer changes `Loader` and `Linker.instance`.
6. **`Fiber.checking` is opt-in** (`Main.java:49`, `--check-live-extent`), so in a
   default run a stale reference slot is a silent semantic-root leak
   (open `L-rts-6`). Should Goal 0012's reachability work make it default-on for
   the differential corpus?
7. **Stack-limit vs heap ceiling.** `Abi.DEFAULT_STACK_LIMIT = 64_000_000` slots
   per lane; at 8 bytes per word slot plus a reference slot that is ≥ 1 GiB of
   arrays before the typed fault fires (open `L-rts-8`, still undemonstrated). The
   segmented design means the arrays are 1024-slot chunks, so the failure mode is
   heap exhaustion across ~62,500 live segments rather than one huge array —
   worth measuring once.

---

## Appendix — reproducers

All reproducers live under
`<scratch>/review/src/ghcjvm/rts/{Repro,Repro2,Repro3,Repro4}.java` and were
compiled against **unmodified copies** of the RTS sources
(`<scratch>/review/src/ghcjvm/`), never against the repository tree. Java:
`openjdk 25.0.3 2026-04-21 LTS (Temurin-25.0.3+9)`.

```
javac -d out $(find src -name '*.java')
java -cp out ghcjvm.rts.Repro       # R1 R2 R3 R4 R5 R6 R7 R8 R9
java -cp out ghcjvm.rts.Repro2      # R10 R11 R12 R13
java -Xss256k -Xmx1g -cp out ghcjvm.rts.Repro3 1000000   # R14 (RC-5)
java -cp out ghcjvm.rts.Repro4      # RC-21
java -cp out ghcjvm.rts.LitmusCheck # baseline, then again after weakening Thunk
```

The RC-4 experiment applied exactly this edit to the scratch copy of `Thunk.java`
and nothing else:

```
STATE.setRelease(this, INDIRECTION)  ->  STATE.set(this, INDIRECTION)
(int) STATE.getAcquire(this)         ->  (int) STATE.get(this)
```
