# W0.7-r2 delta review — `00e525e7..3705a62a` (prefix F7D)

Target: branch `agent/grok/w0.7-rts-iface-r2`, worktree
`/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.7-rts-iface-r2`, tip
`3705a62a395fac44c7a3316896ee1db565c56de6`, one commit
"Close F7R-1/2/4/6 must-precede items on W0.7-r2.".
Merge base with `master`: `49ffc1a0`.

Prior review: `scratchpad/wave0-reviews/W0.7-R2-REVIEW.md` (939 lines).
Verdict under repair: `jvm-ghc-gates/coord/verdicts/W0.7-00e525e7.md`
(INTEGRATE-WITH-FOLLOW-UPS; must-precede F7R-1, F7R-2, F7R-4, F7R-6).

Method: read-only. Every build, run, probe and mutation was done in a
`git archive 3705a62a` export under the session scratchpad
(`javac --release 25 -Xlint:all -Werror`). No repository tree or worktree was
modified. The only commands run inside the worktree are `git` reads and five
read-only Python foundation tests.

---

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.** One small item should precede integration
(F7D-4, ~15 lines, one commit on this branch; a working patch is given and was
verified by execution). Then integrate in the Wave 0 batch **in the same step
as the W0.1 normative pin** of `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md`
— that sequencing requirement is confirmed still live, measured below.

Three of the four must-precede items are closed in their stated form and each
is now backed by a regression test that I proved effective by reverting the
production repair and watching the test go red:

| Item | Status | Evidence |
|---|---|---|
| F7R-1 READY→RUNNING, park twice through the dispatcher | **CLOSED** (headline) | probe P1a now succeeds; mutation MA (delete the write) → 4 checks red |
| F7R-2(a) deferred LOST honours the mask | **CLOSED at mask=2**, open at mask=1 (F7D-2) | probes P2/P2h at mask 0/1/2; mutation MB → 1 check red |
| F7R-2(b) ack tied to the delivered sender | **CLOSED** | probe P5 reproduces the old interleaving as fixed; mutation MD → 4 checks red |
| F7R-4 inventory pin covers the surface | **HALF-CLOSED** — record components pinned (M1 red); the `park`/`reEnter`/`drainInbox`/`Message.target` SPI entries are decorative (F7D-4, M3/M4 green) | mutation M1 red, M3 and M4 green |
| F7R-6 Makefile hunk dropped, records corrected | **CLOSED** | merge-base..tip touches no `Makefile`; counterfactual gate run OK |

RtsIfaceCheck 89/89, SelfCheck 144/144, and the four pre-existing harnesses
unchanged at 150/110/199/12. `EXPECTED_CHECKS` is 144 and SelfCheck measures
exactly 144 ok lines. The check count arithmetic is consistent: the tip adds
21 named checks to the previous 68, and SelfCheck's own 55 plus RtsIfaceCheck's
89 give the pinned 144.

The downstream-reliance list from the prior review is **confirmed with four
amendments**, listed at the end.

---

## Findings

### F7D-1 — MEDIUM — no *production wake* returns a fiber to `RUNNING`; only the async `REMOVED` cancel does, so the prior review's second reproduction still stands

`jvm/rts/src/ghcjvm/rts/Dispatcher.java:29-35` at the tip:

```java
        case Abi.CONTINUE -> {
          // READY → RUNNING at dispatch entry (owner-only; F7R-1). Leaves
          // BLOCKED alone so a LOST-deferred fiber can still run its body.
          if (f.state == FiberState.READY) {
            f.state = FiberState.RUNNING;
          }
```

This closes the half of F7R-1 the verdict named first (`second park ->
IllegalStateException after a cancel`). It does not close the second half
(`after a full Dispatcher.run`), because **nothing in production writes
`READY` except `clearBlockForAsync`'s `REMOVED` arm**. `Fiber.state` writers at
the tip, whole production tree:

```
Fiber.java:79    = FiberState.RUNNING   (field initializer)
Fiber.java:368   = FiberState.BLOCKED   (park)
Fiber.java:450   = FiberState.READY     (clearBlockForAsync, REMOVED arm only)
Dispatcher.java:33 = FiberState.RUNNING (new: READY -> RUNNING)
```

`Scheduler.ready(Fiber)` (`Scheduler.java:63-69`) only enqueues:

```java
  public void ready(Fiber f) {
    Capability c = caps.get(f.capId);
    if (!c.runq.contains(f)) {
      c.runq.addLast(f);
      trace.add("ready " + f.id);
    }
  }
```

Measured (reviewer probe, clean export of the tip). P1a is the cancel route and
now passes; P1b is the scheduler route and still refuses:

```
P1a park1 status=3 state=BLOCKED
P1a cancel=REMOVED state=READY blockedOn=null waitToken=null
P1a park2 OK status=3 state=BLOCKED runs=2
P1b park1 status=3 state=BLOCKED
P1b after Scheduler.ready: state=BLOCKED runq=1
P1b park2 REFUSED park requires FiberState.RUNNING, got BLOCKED
```

Failure scenario: W1.3 migrates `MVar.take` to `park`. A take parks; the putter
hands off and readies the taker through the scheduler (the only wake that
exists at this tip); the taker resumes with `state == BLOCKED`, and its *next*
`park` throws `IllegalStateException` out of `Code.run`. The new
`parkTwiceThroughDispatcher` check cannot see this because it drives the
resume with `clearBlockForAsync()`, the one path that does write `READY`.

Related, and worth one line for W1.2's manifest: the comment "Leaves BLOCKED
alone so a LOST-deferred fiber can still run its body" makes explicit that a
`BLOCKED` fiber is dispatched and runs. `Fiber.state` is therefore advisory at
this tip — it gates `park` and nothing else.

Confidence: VERIFIED-BY-EXECUTION.

Fix (W1.2, per the freeze's own §4 sentence "Owner wake apply clears
`blockedOn` / `waitToken` and sets `state=READY`"): supply the owner-side
unpark. Until it exists, the freeze should say that the only `READY` writer is
the async `REMOVED` cancel. Test: park → owner wake (via `Scheduler.ready`
plus the unpark that clears `blockedOn`/`waitToken`) → park again must succeed.

### F7D-2 — MEDIUM — the new mask gate delivers a deferred `LOST` request at `mask=1`, contradicting two of the branch's own Javadocs; and no test covers `mask=1`

`jvm/rts/src/ghcjvm/rts/AsyncHarness.java:68-76`:

```java
  /** Mask predicate shared by pending and deferred (LOST) delivery (F7R-2). */
  public static boolean maskAllows(Fiber f) {
    int m = f.mask;
    if (m == UNMASKED) {
      return true;
    }
    if (m == MASKED_INTERRUPTIBLE) {
      return f.blockedOn != null;
    }
    return false;
  }
```

The `LOST` arm deliberately does **not** clear `blockedOn`
(`Fiber.java:453`: "LOST / NOT_INTERRUPTIBLE: leave wait state"), so at
`mask=1` `maskAllows` is true for a fiber whose wait has already been
satisfied. Two Javadocs in this same branch say that is the wrong predicate:

```java
 * <p>{@link #LOST} means the blocking operation already completed. The owner
 * must not unlink and must not undo the hand-off. Deliver any async exception
 * as for a READY fiber (queued to the next safe point).
```
(`CancelResult.java:6-10`) — a READY fiber has `blockedOn == null`, so at
`mask=1` it would **not** be delivered — and

```java
 * <p>Read together with {@link Fiber#mask} by the owner cancel path /
 * {@link AsyncHarness}; do not infer interruptibility from
 * {@code blockedOn != null} alone.
```
(`Interruptibility.java:6-9`) — which is exactly what `maskAllows` does.

Measured at the tip, both delivery paths (with the `AsyncHarness`, which
`Scheduler.newFiber` installs on every fiber, and without it):

```
P2  mask=0 deferredAfterFirst=true status=9 raised=SET  deferredLeft=false blockedOn=SET
P2  mask=1 deferredAfterFirst=true status=9 raised=SET  deferredLeft=false blockedOn=SET
P2  mask=2 deferredAfterFirst=true status=8 raised=null deferredLeft=true  blockedOn=SET
P2h(no harness) mask=0 status=9 raised=SET  deferredLeft=false
P2h(no harness) mask=1 status=9 raised=SET  deferredLeft=false
P2h(no harness) mask=2 status=8 raised=null deferredLeft=true
```

Status 9 is `Abi.FAULT`, the terminal state of an uncaught raise on a frameless
probe fiber; the evidence of delivery is `raised=SET`.

So the headline of F7R-2(a) — an async exception delivered inside a
`mask_`-uninterruptible region — is **closed**. The narrower `mask=1` case is
open, and the branch's new test cannot see it: `deferredRespectsMask` asserts
only `mask=2` (no raise) and `UNMASKED` (raise). `mask=1`, the one value where
the two readings differ, is the untested one.

Confidence: VERIFIED-BY-EXECUTION for the behaviour; CONFIRMED-BY-READING that
it contradicts `CancelResult.LOST`'s stated rule.

Fix: give the deferred path its own predicate — `mask == UNMASKED` only, since
the request is to be treated "as for a READY fiber" — or record in freeze §3.3
that a deferred `LOST` request is treated as still interruptibly blocked, and
say why. Either way add the `mask=1` case to `deferredRespectsMask`. This is
W1.6 subject matter and an INV-RTS-002 differential obligation; whichever
reading wins should be decided before W1.6 builds on it.

### F7D-3 — MEDIUM — sender identity flows through one mutable field on a scheduler-wide harness, not through the delivery's result

`AsyncHarness.java:25-27` and `:38-40`:

```java
  /** Request most recently raised by {@link #tryDeliver}; for sender ack (F7R-2). */
  private AsyncReq lastRaised;
...
  /** Last request installed into {@link Fiber#raised} by {@link #tryDeliver}, or null. */
  public AsyncReq lastRaised() {
    return lastRaised;
  }
```

`Scheduler.java:17` is `public final AsyncHarness async = new AsyncHarness();`
and `Scheduler.newFiber` does `f.asyncHarness = async;` — **one** harness for
every fiber of the scheduler. `lastRaised` is therefore scheduler-global
mutable state naming the last raise on *any* fiber, read back in
`Scheduler.throwTo` (`Scheduler.java:176`) to decide who gets acked.

It is correct today: the read is guarded by `st == Abi.RAISE`, so within one
single-threaded `step()` the value is always the request `tryDeliver` just
raised. I checked the obvious staleness route and it does not fire — probe P6
(a third sender arriving while a request is pending) produces no duplicate ack:

```
P6 ackC=blocked  pending=1
P6 trace=[spawn 1 cap=0, spawn 2 cap=0, spawn 3 cap=0, spawn 4 cap=0,
          throwto-block 2 target=1, ready 1, throwto-ack 2 delivered,
          throwto-block 3 target=1, throwto-block 4 target=1]
```

The objection is structural, and it is squarely W1.1/W1.6 territory: the fix
for a *sender-identity* defect is a shared "last" field, which stops being
sound the moment two capabilities deliver concurrently — fiber X's raise on
cap 0 can be read by a `throwTo` on cap 1. AGENTS.md's code-style rule against
global mutable state without a documented performance reason applies.

Confidence: CONFIRMED-BY-READING (the current correctness is
VERIFIED-BY-EXECUTION; the race is unreachable at this tip because there is no
concurrency).

Fix: return the raised request instead of stashing it — `tryDeliver` already
knows it. Either return `AsyncReq` (null for "nothing raised") or give the
harness `int tryDeliver(Fiber, String, AsyncReq[] out)`. Then `Scheduler.throwTo`
compares `raised == mine` with no shared state. Test: the existing
`throwToAckTiedToDelivered` covers it unchanged.

### F7D-4 — MEDIUM — the pin's `park` / `reEnter` / `drainInbox` / `Message.target` entries are string literals on **both sides** of the comparison, so an SPI signature change still cannot turn the pin red

This is the half of F7R-4 that is not closed. The record-component half is
closed and I re-ran the verdict's own mutation to prove it. But
`inventoryFingerprint()` (`jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java:825-850`)
*hardcodes* the six new SPI entries rather than deriving them:

```java
        + "Capability.drainInbox()=void;"
        + "Fiber.park(ghcjvm.rts.Fiber,ghcjvm.rts.Blocker,ghcjvm.rts.WaitEdge)=java.lang.Object;"
...
        + "Info.reEnter()=ghcjvm.rts.Info;"
...
        + "Message.target()=ghcjvm.rts.Fiber;"
...
        + "ReEnter.frame()=ghcjvm.rts.Info;"
        + "ReEnter.isReEnter(ghcjvm.rts.Info)=boolean;"
```

The identical strings are in `IFACE_INVENTORY_PIN` (`:34-35`, `:38`, `:47`,
`:53-54`). Two constants compared to each other are always equal.

Mutation-tested, three throwaway copies of the export, test tree untouched:

| Mutation | Compiles | `RtsIfaceCheck` |
|---|---|---|
| M1 `MessageHandOffComplete.payloadSlot` `Object` → `int` (the verdict's own mutation) | `-Werror` clean | **rc=1, 88 ok, 1 FAIL** — `iface inventory pin: expected pin drift` |
| M3 `Fiber.park` return type `Object` → `WaitEdge` | `-Werror` clean | rc=0, **89 ok, 0 FAIL** |
| M4 `Capability.drainInbox()` `void` → `int` | `-Werror` clean | rc=0, **89 ok, 0 FAIL** |

M3 and M4 are exactly the two methods W1.2 and W1.3 are told to build on, in
the batch that authorises W1.2..W1.8 to start.

Confidence: VERIFIED-BY-EXECUTION (mutation).

Fix, **verified by execution** — add one reflective helper and swap the six
literals for calls to it. The `IFACE_INVENTORY_PIN` string needs **no change**:
the helper emits the same shape as the existing `methodsOf`, so the fingerprint
is byte-identical on the unmutated tip.

```java
  /** One named method's descriptor, in the same shape as {@link #methodsOf}. */
  private static String methodOf(Class<?> type, String name, Class<?>... params) {
    Method m;
    try {
      m = type.getDeclaredMethod(name, params);
    } catch (NoSuchMethodException e) {
      return type.getSimpleName() + "." + name + "=MISSING;";
    }
    StringBuilder sb = new StringBuilder();
    sb.append(type.getSimpleName()).append('.').append(m.getName()).append('(');
    Class<?>[] ps = m.getParameterTypes();
    for (int i = 0; i < ps.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(ps[i].getName());
    }
    sb.append(")=").append(m.getReturnType().getName()).append(';');
    return sb.toString();
  }
```

with `+ methodOf(Capability.class, "drainInbox")`,
`+ methodOf(Fiber.class, "park", Fiber.class, Blocker.class, WaitEdge.class)`,
`+ methodOf(Info.class, "reEnter")`, `+ methodOf(Message.class, "target")`,
`+ methodOf(ReEnter.class, "frame")`,
`+ methodOf(ReEnter.class, "isReEnter", Info.class)`. Measured with that patch
applied to a scratch copy:

```
unmutated tip + patch : 89 ok, 0 FAIL   (pin string unchanged)
same + M3 (park return type Object -> WaitEdge) : rc=1, 88 ok, 1 FAIL
```

Test: keep M3 as a recorded mutation expectation next to the existing M1 note.

### F7D-5 — LOW — `Dispatcher.pollAsync`'s copy of the mask gate has no test; deleting it keeps all 89 checks green

The fix was made in two places. `AsyncHarness.tryDeliver` (`:84-87`) is
covered; `Dispatcher.pollAsync` (`Dispatcher.java:173-178`) is not:

```java
    // Deferred LOST delivery: same mask gate as a READY pending request (F7R-2).
    if (f.deferredAsync != null) {
      if (!AsyncHarness.deliverable(f)) {
        return -1;
      }
      return raiseDeferred(f, site);
    }
```

Mutation MC, that guard deleted, nothing else changed: `-Werror` clean,
`RtsIfaceCheck` rc=0, 89 ok, 0 FAIL. (Mutation MB, the same guard deleted from
`AsyncHarness`, is caught: rc=1, 88 ok, 1 FAIL.)

Reachability, stated honestly: `Scheduler.newFiber` installs the harness on
every scheduler-created fiber, so `Dispatcher.pollAsync`'s deferred arm is
reached only by a fiber built with `new Fiber(...)` and no scheduler — the
shape `RtsIfaceCheck`'s own probes use. My probe P2h exercises it and shows it
behaves identically to the harness path, so the branch is not wrong here; it is
untested. Severity LOW for that reason.

Confidence: VERIFIED-BY-EXECUTION (mutation).

Fix: add the `deferredRespectsMask` scenario a second time on a scheduler-less
fiber, or delete the duplicated arm and let both paths go through
`AsyncHarness`.

### F7D-6 — LOW — the cross-sender ack clears `blockedOn` but never wakes the sender

`Scheduler.java:175-183`:

```java
        AsyncReq raised = async.lastRaised();
        Fiber acked = raised != null && raised.sender != null ? raised.sender : null;
        if (acked != null) {
          if (acked.blockedOn == target) {
            acked.blockedOn = null;
          }
          trace.add("throwto-ack " + acked.id + " delivered");
        }
```

Sender A's `throwTo` call has already returned `"blocked"`, so A learns of its
ack only by being resumed — and nothing resumes it. `ready(acked)` is not
called (contrast `ready(target)` three lines above), and `ackThrowers`
(`Scheduler.java:196-199`) has an empty body. Measured (probe P5, after the
fix):

```
P5 ackB=blocked raised=fromA pendingLeft=1 deferred=false
   A.blockedOn=null B.blockedOn=target
P5 A on runq=false B on runq=false target on runq=true
```

This is not a regression — at `00e525e7` A stayed `blockedOn=target` for ever,
which is strictly worse — and the freeze already assigns the real mechanism to
W1.6 (`MessageWakeup` on the sender under `WaitEdge.Kind.THROWTO_SENDER`). The
point for the record is that the new check `throwto-ack: A released when its
exception raised` asserts `senderA.blockedOn == null`, which is bookkeeping,
not liveness; do not read it as evidence that exactly-once sender ack works.

Confidence: VERIFIED-BY-EXECUTION.

Fix: W1.6. Meanwhile, rename the check or add a sentence to freeze §3.4 saying
the ack is a trace fact and the wake is W1.6's.

### F7D-7 — LOW — the W0.1 pin request names the exact document path but carries no digest

`oracle/0000/evidence/2026-09-22-w0.7-independent-review/W0.1-REQUEST-F7-6-NORMATIVE-PIN.md`
at the tip names the path exactly and states the batch rule as hard:

```
Single-owner path: pin
`docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` in `NORMATIVE_DOCS`
...
**Batch sequencing (hard):** the pin must land in the **same batch step** as
W0.7 integrate.
```

`NORMATIVE_DOCS` is a `path -> 16-hex` map, so the pin also needs a digest.
Computing it with the gate's own normalisation
(`tests/foundation/test_normative_documents_frozen.py::_normalise`, then
`sha256(...).hexdigest()[:16]`) over the document at `3705a62a`:

```
docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md : 15ce66a0ddf8befa   (11275 normalised chars)
```

Arguably omitting it is the safer choice, since the document changed in this
very commit and a stale digest is worse than none. Recording it as "digest at
`3705a62a`, recompute if the branch moves" is better than either.

Confidence: VERIFIED-BY-EXECUTION.

### F7D-8 — LOW (integration hazard, not a defect) — the branch is behind `master`; a tree-level integration would revert W0.3-r3

`git diff master agent/grok/w0.7-rts-iface-r2 --stat -- Makefile tests/e2e` shows
`Makefile | 57 ++++-----`. **None of that is this branch's work.** The
merge-base diff (`49ffc1a0..3705a62a`) touches **no `Makefile` at all**; the
57 lines are `master` having moved ahead (W0.3-r3's `rts-iface-check`,
`compiler-test`, the suite-leaf guards, `worktree-bootstrap`'s `GHC_JVM_DONOR`
/ `FORCE`). Integrating by copying the branch tree would silently revert all of
it. Integrate by rebase/merge.

Confidence: VERIFIED-BY-EXECUTION.

---

## The six assigned checks, item by item

### 1. F7R-1 — closed for the stated reproduction; one route still open (F7D-1)

The whole `Fiber.java` change of the delta is documentation (8 lines, no code):

```java
   * Named run state (W0.7). {@link #park} writes {@link FiberState#BLOCKED};
-  * owner wake/cancel apply write {@link FiberState#READY} (or DONE). Storage
-  * refinement (atomicity under which guard) is Goal 0023 / W1.2; the field
-  * exists so park performs the WE-1 transition now.
+  * owner wake/cancel apply write {@link FiberState#READY} (or DONE);
+  * {@link Dispatcher#run} writes {@link FiberState#READY}→{@link FiberState#RUNNING}
+  * at CONTINUE dispatch entry (F7R-1). Storage refinement (atomicity under
+  * which guard) is Goal 0023 / W1.2; the field exists so park performs the
+  * WE-1 transition now.
   */
  public FiberState state = FiberState.RUNNING;
```

The transition itself is the 5-line `Dispatcher.java` hunk quoted in F7D-1. It
is owner-only in the sense that matters here: it runs on the carrier that is
about to execute the fiber's body, inside `Dispatcher.run`.

The relevant `Scheduler` lines are the ones that do **not** change state —
`ready` (quoted in F7D-1) — which is why F7D-1 exists.

Ownership table, `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md:159`:

```
-| `state` | Owner; Self; Test | **park / Owner wake / Owner cancel** | WE-1 transition |
+| `state` | Owner; Self; Test | **park / Owner wake / Owner cancel / Self (dispatch entry)** | WE-1: READY→RUNNING at CONTINUE |
```

and §4 gains "Owner dispatch (`Dispatcher.run` CONTINUE entry) sets
`READY`→`RUNNING` before running the fiber (F7R-1)." Both match the code.

The test parks the **same** `Fiber` twice through `Dispatcher.run` (not by
hand): `parkTwiceThroughDispatcher` (`RtsIfaceCheck.java:189-292`) runs
`Dispatcher.run(f)`, applies `f.clearBlockForAsync()`, installs a second
parking block, runs `Dispatcher.run(f)` again, and asserts no
`IllegalStateException`, status `BLOCK`, state `BLOCKED`, and `parks == 2`,
plus a negative (`DONE` still refuses `park`). Nine named checks.

Effective: mutation **MA**, the two-line `READY → RUNNING` write deleted from
`Dispatcher.run`, nothing else:

```
MA-no-ready-to-running: rc=1 ok=85 FAIL=4
    FAIL repark: second park does not throw: IllegalStateException
    FAIL repark: second park returns BLOCK: status 9
    FAIL repark: second state BLOCKED: got READY
    FAIL repark: parked twice: parks=1
```

The prior review's reproduction, re-run at the tip: the cancel route passes
(`P1a park2 OK … runs=2`); the scheduler route still refuses (`P1b park2
REFUSED park requires FiberState.RUNNING, got BLOCKED`). See F7D-1.

### 2. F7R-2 — both halves repaired; `mask=1` open (F7D-2), structure noted (F7D-3, F7D-6)

Sender identity in the `ThrowTo` message. `AsyncReq.java:11-15` gains the
field, and `MessageThrowTo` already carried `sender` (it is in the pin:
`MessageThrowTo.record=[exception:…,maskAware:boolean,sender:ghcjvm.rts.Fiber,target:…]`):

```java
  /** Throwing fiber when known (Scheduler {@code throwTo}); else null. */
  public final Fiber sender;
```

populated by the new 4-arg overload `AsyncHarness.throwTo(target, ex, source,
sender)` and by `Scheduler.throwTo`'s first line:

```java
    AsyncReq mine = async.throwTo(target, ex, "fiber" + sender.id, sender);
```

The ack path is `Scheduler.java:175-185` (quoted in F7D-6), plus the new
fall-through: when `mine.delivered()` is false, control falls out of the
`if (st == Abi.RAISE)` block to `sender.blockedOn = target; … return "blocked";`.

Mask test at 0/1/2: the branch's own `deferredRespectsMask` covers `mask=2`
(must not raise) and `UNMASKED` (must raise) — **not** `mask=1`. My probes cover
all three on both delivery paths; results in F7D-2. At `mask=2` (the verdict's
headline case) the deferred request is correctly held.

Two-sender test: `throwToAckTiedToDelivered` (`RtsIfaceCheck.java:736-790`),
nine named checks — A blocked after the LOST defer, A's deferred present, A
still blocked on target; then B's `throwTo` must return `"blocked"`, the raised
exception must be A's, `lastRaised` must be A's request, A must be released, B
must still be pending, and the trace must ack A and not B.

The prior review's failing interleaving, re-run at the tip:

```
P5 ackA=blocked deferred=true pending=0 A.blockedOn=true
P5 ackB=blocked raised=fromA pendingLeft=1 deferred=false A.blockedOn=null B.blockedOn=target
P5 trace=[… throwto-block 2 target=1, ready 1, throwto-ack 2 delivered, throwto-block 3 target=1]
```

`ackB` is now `blocked` (was `delivered`), A's exception is the one raised, A is
released and only A is acked in the trace. **Fixed**, with the liveness caveat
in F7D-6.

Effective: mutation **MD**, the ack block reverted to `00e525e7`'s
`trace.add("throwto-ack " + sender.id + " delivered"); return "delivered";`:

```
MD-revert-ack: rc=1 ok=85 FAIL=4
    FAIL throwto-ack: B not delivered for A's raise: ackB=delivered
    FAIL throwto-ack: A released when its exception raised: A still blockedOn=…
    FAIL throwto-ack: B waits; B's request still pending: B.blockedOn=null pending=1
    FAIL throwto-ack: trace acks A not B: trace=[… throwto-ack 3 delivered]
```

and mutation **MB**, the `AsyncHarness` mask gate deleted:

```
MB-no-mask-gate-harness: rc=1 ok=88 FAIL=1
    FAIL defer-mask: mask=2 does not raise deferred: raised=… deferred=null status=9
```

### 3. F7R-4 — record components closed by mutation; SPI signatures decorative

Covered in full in F7D-4, including the verdict's own M1 mutation going red and
the verified drop-in fix. For the record, `inventoryFingerprint()` now derives,
by reflection: the `Blocker`/`ResumePoint`/`Stack`/`Waker` method descriptors
(as before), the `CancelResult`/`FiberState`/`Interruptibility` values, the
sorted `Message.permits` list, **each permitted subclass's record components
(name + type, sorted)** — new and effective — and `WaitEdge.EdgeClass.values` /
`WaitEdge.Kind.values` / `WaitEdge.State.values` — new and effective. It
hardcodes six SPI descriptors — new and **not** effective.

### 4. F7R-6 — Makefile hunk dropped; records corrected and now factually true

`git diff 00e525e7 3705a62a -- Makefile` is the single-line drop:

```make
-rts-test: rts-test-build ## Run RTS Java harnesses (SelfCheck + RtsIfaceCheck)
-	@java -cp "…" ghcjvm.rts.RtsIfaceCheck
+rts-test: rts-test-build ## Run RTS Java harnesses (SelfCheck when present)
 	@java -cp "…" ghcjvm.rts.SelfCheck
```

and `git diff 49ffc1a0..3705a62a --stat` (merge base to tip) lists **no
`Makefile` at all**. The hunk is gone from the branch as a whole, which also
closes F7R-12's Makefile half. See F7D-8 about the misleading two-dot diff.

`tests/e2e/test_runtime.py` is the one remaining out-of-allowlist file, a
one-line change `EXPECTED_CHECKS = 55` → `144` relative to the merge base
(`123` → `144` within the delta). **Not a weakening**: it is an equality, not a
floor —

```python
self.assertEqual(len(lines), EXPECTED_CHECKS, "the number of checks changed; update EXPECTED_CHECKS deliberately")
```

— and the value matches measured output exactly (SelfCheck prints 144 ok lines).
INV-TEST-003 is not engaged. The cross-module coupling remains F7R-12's point
and I restate it below.

Obligation record, now correct and verified:

```
**Fact:** `check-rts` and `rts-test` are **not** prerequisites of `check`.
Wiring `RtsIfaceCheck` only into `rts-test` does not close the foundation gate.
**Closing owner:** W0.3-r3 adds `rts-iface-check` to `CHECKS`, to `check`, and to `gate-jvm`
```

W0.3-r3 is **already on `master`** (`git show master:Makefile` has
`rts-iface-check` at lines 13, 141, 143, 181 and the recipe at 266). Verified
counterfactually — the tip tree with `master`'s `Makefile` substituted, in the
scratch export:

```
tests.foundation.test_java_test_classes_are_gated  ->  Ran 4 tests OK
```

(the same test in the worktree, with the branch's older `Makefile`, is
`FAILED (failures=1): RtsIfaceCheck`, exactly as the record says).

W0.1 pin request: exact document path present, batch sequencing stated as hard,
no digest (F7D-7). Still live — `master`'s `NORMATIVE_DOCS` has
`docs/testing/GOAL-0023-FREEZE.md` but not
`docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md`, and the gate is red at
the tip:

```
tests.foundation.test_normative_documents_frozen -> rc=1, Ran 4, FAILED (failures=1)
  'docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md' : a normative document is not frozen
```

Freeze §5 carries the same correction and now points at the evidence path
rather than the non-existent `coord/…`.

### 5. The 21 new checks

`RtsIfaceCheck` goes from 68 named checks to 89. Diffing the ok-line sets
between a build of `00e525e7` and one of `3705a62a`: **21 added, 0 removed.**
They come from three new case functions and no loops:

| Case function | Checks | Distinct behaviour |
|---|---|---|
| `parkTwiceThroughDispatcher` | 9 | re-park through the dispatcher after a `REMOVED` cancel, plus a `DONE` negative |
| `deferredRespectsMask` | 3 | deferred `LOST` held at `mask=2`, raised at `UNMASKED` |
| `throwToAckTiedToDelivered` | 9 | two-sender ack attribution through the real `Scheduler` |

So 21 named checks over **3** distinct scenarios and **5** distinct behaviours
(re-park success, `DONE` refusal, deferred-held-at-mask-2, deferred-raised-
unmasked, ack-attribution). The remaining assertions are field-level checks of
those scenarios' intermediate state. That is the same convention the previous
68 follow (the prior review measured 68 checks from 14 case functions), it is
not loop-padded, and it is not inflated by repeating one assertion over a list.

**None of the 21 is structurally incapable of failing** — no enum-constant
`!= null`, no assertion on a stub's constructor argument. The mutation battery
confirms it: MA turns 4 of the 9 `repark` checks red, MD turns 4 of the 9
`throwto-ack` checks red, MB turns 1 of the 3 `defer-mask` checks red; the
remaining 12 assert first-leg state that those mutations do not disturb, and
each would fail if the `park`/`LOST`/`defer` machinery regressed.

The two checks F7R-9 named as unfailable are still present (the verdict listed
F7R-9 as a follow-up, not a must-precede, so this is expected, not a
regression) — `RtsIfaceCheck.java:376-378` (`WaitEdge.Kind.BLACK_HOLE != null
&& …`) and `:343-345` (`b.interruptibility() == …UNINTERRUPTIBLE` on a stub
that returns its constructor argument), plus the over-named `drain:
Capability.drainInbox reachable via Dispatcher` (F7R-5).

`SelfCheck` `EXPECTED_CHECKS` matches: `tests/e2e/test_runtime.py` pins 144 and
`SelfCheck` prints 144 ok lines, measured. SelfCheck's own 55 checks are
unchanged and it embeds `RtsIfaceCheck.run()`.

### 6. Metadata

| Item | Result |
|---|---|
| Delta commit author | `Moritz Angermann <moritz@zw3rk.com>` |
| Delta commit committer | `Moritz Angermann <moritz@zw3rk.com>` |
| All 8 branch commits, author **and** committer | all exactly `Moritz Angermann <moritz@zw3rk.com>` |
| `Goal-0005-Category:` trailer | `none` on all 8, including the delta commit; `tests.goal0005.test_order` Ran 7 tests, OK in the worktree |
| `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | none. `git log -p 00e525e7..3705a62a` matches `claude`/`gpt`/`anthropic`/`assistant` only at 3 lines inside the committed review text, where the review quotes its own attribution-check wording |
| `MANIFEST.json` / `SHA256SUMS` | untouched by the branch |
| `goals/` `state/` `docs/adr/` `docs/testing/*FREEZE*` AC-STATUS `oracle/*/expected` thresholds allowlists `NORMATIVE_DOCS` | untouched. The only denylist-pattern hit is `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md`, which is the branch's own freeze document under `docs/architecture`, not `docs/testing/*FREEZE*` — the prior review dismissed this and I agree |
| Committed r2 review byte-identical to the scratch original | **yes** — sha256 `5c09aaad1386fe310d1e2f622c57d2d583375179a8da4402ac6bcd010d3bf267` for both `oracle/0000/evidence/2026-09-22-w0.7-r2-independent-review/REVIEW.md` and `scratchpad/wave0-reviews/W0.7-R2-REVIEW.md`; 939 lines both |
| Was the scratch appended after the copy? | **No.** Byte-identity at review time is itself the proof: had the scratch grown after the commit, the hashes would differ. (`stat -f %Sm` was unavailable in this shell, so the mtime cross-check the prior reviewer ran could not be repeated; the hash equality supersedes it.) |
| Absolute machine paths in new committed evidence | 3 occurrences of `/Users/angerman/…` in the committed r2 review, all inside the verbatim copy the verdict ordered; matches the established `oracle/` convention |
| SPDX on new `.md` | the new `oracle/0000/evidence/2026-09-22-w0.7-r2-independent-review/REVIEW.md` has **no** SPDX line — consistent with the already-committed first review, which also has none, and `tests.foundation.test_spdx_headers` is green (Ran 4, OK). Not a finding |
| No new tracked `.java`/`.py`/`.sh` in the delta | correct — the delta adds exactly one file, that `.md` |
| Test hooks in production classes | none new. `AsyncHarness.lastRaised()` and `AsyncReq.sender` are consumed by `Scheduler.throwTo`, production code, not only by the test. See F7D-3 for the separate objection to their shape |
| Commit small, coherent, one concern | one commit, one concern ("close the four must-precede items"), compiles `-Werror` clean, and its message describes exactly the five changes made |

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author and committer exactly `Moritz Angermann <moritz@zw3rk.com>`, all 8 commits | PASS |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | PASS — only self-referential hits inside the committed review text |
| (b) no `MANIFEST.json` / `SHA256SUMS` / `goals/` / `state/` / `docs/adr/` / `docs/testing/*FREEZE*` / AC-STATUS / `oracle/*/expected` / threshold / allowlist / `NORMATIVE_DOCS` touch | PASS |
| (c) SPDX on every new tracked `.java`/`.py`/`.hs`/`.sh` | PASS (none added in the delta); `test_spdx_headers` Ran 4, OK |
| (c) SPDX comment on new `.md` | PASS by convention — the one new `.md` is the verbatim review copy; the gate is green and the sibling committed review is the same shape |
| (d) every new Java test class run by a gate reachable from `check` | **RED at this tip, GREEN on integration** — `test_java_test_classes_are_gated` fails in the worktree; the same tree with `master`'s `Makefile` (which already carries W0.3-r3's `rts-iface-check`) gives `Ran 4 tests OK`. Obligation record now states this correctly |
| (d) no test skips silently when a build product is missing | PASS — `test_runtime.py` asserts the class directories exist before running |
| (e) no test hooks in production classes | PASS — the two new production members are read by `Scheduler`; F7D-3 objects to their shape, not to their being hooks |
| (e) case counts are distinct behaviours, not loop-padded | PASS with a note — 21 new named checks, 3 case functions, 5 distinct behaviours, no loops; none unfailable. The three pre-existing weak checks (F7R-9/F7R-5) survive as recorded follow-ups |
| (f) commits small, coherent, buildable, one concern each | PASS — one commit, `-Werror` clean on both source trees |
| (g) `Goal-0005-Category:` trailer on every commit touching `jvm/rts` | PASS — `none` on all 8; `tests.goal0005.test_order` Ran 7 tests, OK |
| (h) no absolute machine paths or secrets beyond convention | PASS with a note — 3 `/Users/angerman/…` lines, all inside the verbatim review copy the verdict ordered |
| (i) stayed inside the W0.7 allowlist; did not do another WP's work | **IMPROVED to PASS-with-one** — the `Makefile` edit is gone from the branch entirely; `tests/e2e/test_runtime.py` (one deliberate count pin) is the only file outside the allowlist. No other WP's substantive work was done |
| INV-TEST-001 | PASS — no oracle expectation, threshold, normalizer or acceptance criterion touched |
| INV-TEST-002 | PASS — the lapse the prior review found (an obligation record stating a `check` reachability the gate refutes) is corrected, and the correction is itself verified |
| INV-TEST-003 | PASS — `EXPECTED_CHECKS` 123 → 144 is an equality pin tracking measured output, not a relaxed threshold; no test was weakened. Nothing was deleted from `RtsIfaceCheck` |

---

## Tests and runs

All from the scratch export of `3705a62a`, `javac --release 25 -Xlint:all -Werror`,
each `java` run under `timeout 300`.

| What | Result |
|---|---|
| `jvm/rts/src` compile (62 files) | rc=0, no output |
| `jvm/rts/test` compile (11 files) | rc=0, no output |
| `ghcjvm.rts.RtsIfaceCheck` | rc=0 — 89 lines, **89 ok**, 0 FAIL |
| `ghcjvm.rts.SelfCheck` | rc=0 — 144 lines, **144 ok**, 0 FAIL |
| `ghcjvm.rts.SchedCheck` | rc=0 — 151 lines, 150 ok + `sched-cases 150`, 0 FAIL |
| `ghcjvm.rts.AsyncCheck` | rc=0 — 111 lines, 110 ok + `async-cases 110`, 0 FAIL |
| `ghcjvm.rts.StmCheck` | rc=0 — 200 lines, 199 ok + `stm-cases 199`, 0 FAIL |
| `ghcjvm.rts.LitmusCheck` | rc=0 — 12 lines, 12 ok, 0 FAIL |
| `tests.foundation.test_java_test_classes_are_gated` (worktree) | rc=1 — Ran 4, FAILED (failures=1): `RtsIfaceCheck` ungated |
| same, scratch export + `master`'s `Makefile` | rc=0 — **Ran 4 tests OK** (W0.3-r3 closes it) |
| `tests.foundation.test_normative_documents_frozen` (worktree) | rc=1 — Ran 4, FAILED (failures=1): freeze document unpinned (W0.1) |
| `tests.foundation.test_spdx_headers` (worktree) | rc=0 — Ran 4, OK |
| `tests.foundation.test_document_arithmetic` (worktree) | rc=0 — Ran 1, OK |
| `tests.foundation.test_no_test_hides_after_main` (worktree) | rc=0 — Ran 1, OK |
| `tests.goal0005.test_order` (worktree, the `Goal-0005-Category:` trailer rule) | rc=0 — **Ran 7 tests, OK** (238.8s). The prior review could only run this inconclusively, from an export with no `.git`; run in the worktree it passes |

No run timed out. `make jvm`, `make check`, `make ready`, `make check-report`
and every Nix/GHC build were **not** run (preamble).

Mutations, throwaway copies of the export only, never in a repository tree:

| Mutation | Compiles | `RtsIfaceCheck` | Reading |
|---|---|---|---|
| M1 `MessageHandOffComplete.payloadSlot` `Object`→`int` | clean | rc=1, 88 ok, **1 FAIL** | record-component pin works (F7R-4 headline closed) |
| M3 `Fiber.park` return `Object`→`WaitEdge` | clean | rc=0, 89 ok, 0 FAIL | **pin blind to SPI signatures** (F7D-4) |
| M4 `Capability.drainInbox()` `void`→`int` | clean | rc=0, 89 ok, 0 FAIL | same (F7D-4) |
| MA `READY→RUNNING` write deleted from `Dispatcher.run` | clean | rc=1, 85 ok, **4 FAIL** | F7R-1 regression test is effective |
| MB deferred mask gate deleted from `AsyncHarness.tryDeliver` | clean | rc=1, 88 ok, **1 FAIL** | F7R-2(a) test is effective on the live path |
| MC deferred mask gate deleted from `Dispatcher.pollAsync` | clean | rc=0, 89 ok, 0 FAIL | **untested duplicate** (F7D-5) |
| MD ack block reverted to `00e525e7` | clean | rc=1, 85 ok, **4 FAIL** | F7R-2(b) test is effective |
| FIX reflective `methodOf` helper (my suggested F7D-4 fix) | clean | 89 ok, 0 FAIL — and **rc=1, 88 ok, 1 FAIL with M3 on top** | the fix works and needs no pin-string change |

Reviewer probes (one class, package `ghcjvm.rts`, compiled against the export
in the scratchpad, never added to any repository tree): P1a/P1b re-park after
cancel and after a `Scheduler.ready` wake; P2/P2h deferred `LOST` at mask 0/1/2
with and without the harness; P5 two-sender `throwTo` ack accounting and run-queue
membership; P6 a third sender against a stale `lastRaised`. Outputs quoted
inline in F7D-1, F7D-2, F7D-3 and F7D-6.

---

## Downstream reliance — confirmed, with four amendments

The prior review's "Downstream reliance" section stands as the Wave-1 contract.
Four entries change at this tip:

1. **W1.2 — "must still supply: the `READY`/`BLOCKED → RUNNING` transition and
   its permitted writer — absent, and the table forbids it as frozen (F7R-1)."**
   Amend to: `READY → RUNNING` now exists, is performed by `Dispatcher.run` at
   `CONTINUE` entry, and the ownership table permits it ("Self (dispatch
   entry)"). **`BLOCKED → RUNNING` still does not exist and is not permitted**,
   and — the part W1.2 must be told — **no production wake writes `READY`**:
   `Scheduler.ready` only enqueues. W1.2 still owns the owner-side unpark that
   clears `blockedOn` + `waitToken` and sets `state = READY` together; until it
   lands, a parked fiber woken by the scheduler cannot park again (F7D-1).
   W1.2 will also have to amend a by-then digest-pinned document if it changes
   the `state` row, exactly as the prior review warned.

2. **W1.3 — "must not rely on: `park` being callable twice on one fiber
   (F7R-1); the pin catching a change to `MessageHandOffComplete`'s components
   (F7R-4)."** Amend both: `park` *is* now callable twice on one fiber, but
   only when the resume goes through the async `REMOVED` cancel; a
   hand-off-driven wake still leaves `state = BLOCKED` (F7D-1), which is the
   route `MVar.take` will actually take. The pin *does* now catch a change to
   `MessageHandOffComplete`'s components (M1 verified) — but it does **not**
   catch a change to `Fiber.park`'s own signature (F7D-4, M3 verified). The
   `payloadSlot` lane convention is still unstated.

3. **W1.6 — "must not rely on: `Scheduler.throwTo`'s ack being attributable to
   the right sender once any blocker returns `LOST` (F7R-2); the mask being
   honoured on a deferred delivery (F7R-2)."** Amend: the ack **is** now
   attributable — W1.6 may rely on `AsyncReq.sender` / `MessageThrowTo.sender`
   and on the trace naming the delivered sender. Two new caveats replace the
   old one: the ack is **bookkeeping only**, with no wake and no re-ready of
   the acked sender (F7D-6, which is W1.6's own deliverable), and sender
   identity currently travels through one mutable field on a scheduler-wide
   `AsyncHarness` (F7D-3) — W1.6 should replace that with the delivery's return
   value before W1.1's concurrency lands. The mask **is** honoured at `mask=2`;
   at `mask=1` a deferred `LOST` request is still delivered, against the
   branch's own `CancelResult.LOST` rule (F7D-2). W1.6 must pick a reading and
   record it. The F7R-3 caveats (FIFO rotation, `cancel` called more than once
   per armed edge) and the `Interruptibility`-unconsumed caveat are unchanged.

4. **All Wave-1 WPs — "every new `RtsIfaceCheck` case changes `SelfCheck`'s
   ok-line count and so forces an edit to `tests/e2e/test_runtime.py`
   (F7R-12)."** Confirmed and now demonstrated twice in one branch: 55 → 123 →
   144. Decide the coupling once, in this batch.

Unchanged and reconfirmed: the `Waker.postToOwner` funnel and the six-variant
sealed `Message` vocabulary (no Wave-1 WP must edit `Message.java`);
`RtsLock.LOCK` as the lock identity with its release/acquire edge;
`Capability.drainInbox()` and the three dispatcher safe points as the frozen
shape (still unpinned — F7R-5, MC-adjacent); `FiberState`'s four names;
`park` + `ReEnter` with `refArgs = 1` and `r[0]` as the resume register for
W1.3; `MessageBlackHoleWake` + `WaitEdge.Kind.BLACK_HOLE` for W1.7; and for
W1.10 the `ResumePoint` / `Info.reEnter()` / `ReEnter.frame()` descriptor,
`Dispatcher.hasResumeNext` accepting a compiler `RETURN_POINT`, and
`Abi.RTS_ABI` unchanged at `"ghc-jvm-rts-0.2-draft"`.

---

## Follow-ups, in the order I would take them

**Must precede integration (one small commit on this branch):**

- **F7D-4** — make the six SPI entries reflective. The patch is given above and
  verified: 89 ok unchanged on the clean tip, red under M3. It matters *now*
  because the same batch authorises W1.2 and W1.3 to start editing exactly
  `Fiber.park` and `Capability.drainInbox`.

**Integration sequencing (governor):**

- The W0.1 pin of `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` must be
  in the **same batch step**; digest at `3705a62a` is `15ce66a0ddf8befa`
  (recompute if F7D-4 changes the branch — it will not touch that document).
- Integrate by rebase/merge, not by tree copy (F7D-8).

**Follow-ups for the first Wave 1 slice on this module (name in STATUS.md):**

- F7D-1 (no production wake writes `READY`) — W1.2, and put it in W1.2's manifest.
- F7D-2 (deferred `LOST` at `mask=1`) — decide the reading, then W1.6; add the
  `mask=1` case to `deferredRespectsMask` either way.
- F7D-3 (`lastRaised` shared mutable field) — W1.6, before W1.1's concurrency.
- F7D-5 (untested duplicate mask gate in `Dispatcher.pollAsync`) — cheap, any slice.
- F7D-6 (ack has no wake) — W1.6's own deliverable; meanwhile rename the check.
- F7D-7 (digest for the pin request) — governor, one line.
- Carried unchanged from the prior review: F7R-3, F7R-5, F7R-7, F7R-8, F7R-9,
  F7R-10, F7R-11, and F7R-12's `tests/e2e` half (its `Makefile` half is closed).

---

## Retracted / considered and dismissed

- I suspected `Scheduler.throwTo` could read a **stale** `lastRaised` and
  double-ack an earlier sender, because the field outlives any one delivery.
  It cannot at this tip: the read is inside `if (st == Abi.RAISE)`, and every
  path that returns `RAISE` writes `lastRaised` first. Probe P6 (a third
  sender arriving while a request is pending) produces `ackC=blocked` and no
  extra ack line. Retracted in favour of the structural objection, F7D-3.
- I considered whether the new `AsyncHarness.lastRaised()` accessor is a
  production test hook (WE-17 / rule (e)). It is not: `Scheduler.throwTo` reads
  it, so it has a production consumer. Dismissed.
- I considered whether raising `EXPECTED_CHECKS` to 144 weakens a threshold
  (INV-TEST-003). It does not — equality, not a floor, and the value is the
  measured output. Same conclusion the prior review reached at 123. Dismissed.
- I considered whether the 57-line `Makefile` difference against `master` meant
  the branch had re-added its hunk in a different form. It had not: the diff is
  two-dot and the difference is entirely `master` drift; the merge-base diff
  touches no `Makefile`. Retracted, and turned into the integration note F7D-8.
- I considered whether the new committed `REVIEW.md` lacking an SPDX header is
  a rule (c) violation. The sibling committed review has none either,
  `test_spdx_headers` is green, and the verdict ordered a byte-identical copy.
  Dismissed.
- I considered whether dispatching a `BLOCKED` fiber (the `Dispatcher` comment
  says the arm "leaves BLOCKED alone") is a new defect. It is the deliberate
  choice that keeps a LOST-deferred fiber runnable, and reverting it would
  break `deferredRespectsMask`. Not a finding on its own; its consequence is
  reported as the second paragraph of F7D-1.
