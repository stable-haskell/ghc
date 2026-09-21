# W0.7 "RTS interface freeze" — independent adversarial review (prefix F7)

Target as assigned: branch `agent/grok/w0.7-rts-iface`, tip `762bbb93`, base `9c3bda62`.
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.7-rts-iface`.
Reviewer: fresh, read-only. No repository file was created, edited or deleted; no git mutation.
All builds and runs were done from `git archive` exports of the two commits into the reviewer's
scratchpad, never in the worktree and never through `make`.

---

## Verdict

**DO-NOT-INTEGRATE `762bbb93`.**

Blocking reasons for that exact tip:

1. **F7-1 (HIGH, VERIFIED-BY-EXECUTION)** — the flagship RC-2 guard is vacuous at `762bbb93`:
   `Dispatcher.hasResumeNext` accepts any `Abi.FUNCTION` `Info`, which is what a blocking
   producer's own frame is, so the canonical RC-2 miss is not detected. The WP itself found
   and fixed this in a successor commit that I was not asked to review.
2. **F7-2 (HIGH, FACT)** — the branch has moved: `HEAD` is `87d415b9`
   ("Tighten RC-2 resume checks to ReEnter/RETURN_POINT only"), and the worktree was being
   edited while this review ran. `762bbb93` is stale; freezing it would freeze the defect.
3. **F7-6 (HIGH, VERIFIED-BY-EXECUTION)** — three gates reachable from `check` are red at
   **both** tips, for three different reasons, none of them MANIFEST hash drift, and none
   recorded as an obligation on another WP.

**`87d415b9` is a candidate for INTEGRATE-WITH-FOLLOW-UPS**, subject to a delta review, with
these items **before** integration:

- F7-3 — `ReEnter` declares `refArgs=0` while its contract is "`f.r[0]` holds the wait target";
  the RC-2 resume path therefore faults in checking mode. One-character-class fix plus a test
  that resumes **through `Dispatcher.run`**.
- F7-4 — the only consumer of `CancelResult` delivers the async exception anyway on `LOST`
  and on `NOT_INTERRUPTIBLE`, consuming the one-shot `AsyncReq`. This is the behaviour
  WE-5 measured at 48 destroyed values per 6000 puts. Six lines of production code.
- F7-5 — `MessageThrowTo` has no sender and `MessageWakeup` has no token, so the frozen
  records cannot express their own documented obligations; `Message` is `sealed` with an
  incomplete `permits` list, which turns `Message.java` into a shared-write file for
  W1.3/W1.6/W1.7. This is the item that most directly costs downstream WPs.
- F7-6 — the three red gates need owners named (Makefile/`tests/e2e` are outside W0.7's
  allowlist, `NORMATIVE_DOCS` is on the denylist), or the claim in the freeze document
  that `make check` covers the freeze has to be replaced by a recorded obligation.

Recommendation to the coordinator: **do not launch Wave 1 against either tip as it stands.**
F7-3 and F7-5 change the frozen surface, so W1.2/W1.3/W1.6/W1.7 would build against an
interface that is going to move. Section "Downstream reliance" below is the precise split.

The branch has real merit and I want to say so plainly: one commit, one concern, correct
metadata, clean `-Xlint:all -Werror` build, **all four pre-existing harnesses unchanged and
green with identical counts**, a genuinely complete 34-row `Fiber` ownership table, and a
`CancelResult.LOST` Javadoc that states the WE-5 obligation almost verbatim. The defects are
in the parts a freeze is judged on: enforcement strength, and whether the frozen shapes can
carry the obligations written next to them.

---

## Findings

### F7-1 — HIGH — the RC-2 guard accepts the exact shape it exists to reject (at the assigned tip)

`jvm/rts/src/ghcjvm/rts/Dispatcher.java:127-133` at `762bbb93`:

```java
  /** True when {@code next} can serve as an RC-2 resume descriptor. */
  private static boolean hasResumeNext(Info next) {
    if (next == null || next.code == null) {
      return false;
    }
    return ReEnter.isReEnter(next) || next.kind == Abi.RETURN_POINT || next.kind == Abi.FUNCTION;
  }
```

and `jvm/rts/src/ghcjvm/rts/Fiber.java:334-337`:

```java
    if (fiber.next == null) {
      throw new IllegalStateException("park requires ResumePoint in f.next (RC-2 / INV-STACK-003)");
    }
```

RC-2 says a `BLOCK` must carry a resume point. The original failure mode is the caller
leaving **its own frame** in `f.next`, so the resume re-runs the caller and re-pushes its
frames. Every existing blocking producer's `Info` is exactly an `Abi.FUNCTION` with non-null
code (`MVar.java:55,83,95`, `Thunk.java:262`). With `Abi.FUNCTION` in the accept set, and
`park`'s own precondition reduced to `next != null`, the guard accepts the miss.

Failure scenario, measured: a `Code` that parks and leaves its own `Abi.FUNCTION` frame in
`f.next` runs to `Abi.BLOCK` with `checking == true` and no fault.

```
RC-2 caller-own-FUNCTION-frame plant (checking=true) -> status 3 BLOCK(NOT detected) fault=null
```

The branch's own plant (`RtsIfaceCheck.java:180-195`) does not catch this: it plants
`new Info(null, 0, Abi.FUNCTION, "no-code", ...)`, so it is rejected by the `next.code == null`
arm and never tests the `kind` predicate at all.

Confidence: VERIFIED-BY-EXECUTION (reviewer probe against a clean export of `762bbb93`).

**Already fixed at `87d415b9`**, which drops `Abi.FUNCTION`, routes `park` through the same
predicate, and adds the canonical plant. Same probe against `87d415b9`:

```
  park refused the caller FUNCTION frame: park requires ResumePoint in f.next (RC-2 / INV-STACK-003)
```

Fix: integrate `87d415b9`, not `762bbb93`. Test: the plant the successor already added, kept.

### F7-2 — HIGH — the reviewed tip is stale and the worktree was live during review

`git rev-parse HEAD` in the assigned worktree returns `87d415b9656b98fc90c69f92e140cdb77461ecd0`,
one commit past `762bbb93`. My first build, taken from the worktree, produced two failing checks
whose names exist in neither commit — the tree was mid-edit (`nix` reported
"Git tree ... is dirty"; `git status --porcelain` was clean by the time I looked). I discarded
that run and rebuilt from `git archive` exports of both commits.

Consequences: the READY line points at a tip that the WP has already superseded; a verdict on
`762bbb93` is not a verdict on what the branch now is; and any evidence captured from that
worktree while the WP is running is not attributable to a commit. Wave-plan section 5 requires
the READY line to name the tip its gate was run against.

Confidence: FACT.

Fix: append a new READY line for `87d415b9` with its own module-gate result; have the WP stop
editing a worktree that is under review, or hand review a detached copy.

### F7-3 — HIGH — `ReEnter` declares `refArgs=0` but consumes `r[0]`, so the RC-2 resume faults in checking mode

`jvm/rts/src/ghcjvm/rts/ReEnter.java:4-14` (identical at both tips):

```java
/**
 * Runtime re-enter {@link Info} for RC-2 option A (W0.7).
 *
 * <p>On run, returns {@link Abi#ENTER} with {@code f.r[0]} already holding the
 * wait target (or a wait-kind-specific register convention documented per
 * {@link Blocker}). Word and reference frame slots are zero.
 */
public final class ReEnter extends Code implements ResumePoint {
  private static final ReEnter CODE = new ReEnter();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<re-enter>", 0, 0, 0, 0);
```

The fourth and fifth numeric arguments of `Info.block` are `wordArgs` and `refArgs`. `refArgs`
is `0`. `Fiber.liveExtentViolation` (`Fiber.java:520-525`) is:

```java
  String liveExtentViolation(Info i) {
    for (int k = i.refArgs; k < r.length; k++) {
      if (r[k] != null) {
        return "reference register " + k + " is stale before " + i.name;
      }
    }
```

So a fiber resumed with the wait target in `r[0]` and `<re-enter>` in `f.next` is faulted by
the dispatcher's own `CONTINUE` arm whenever `checking` is set. Measured against a clean
export of `87d415b9`:

```
ReEnter frame: name=<re-enter> kind=2 wordArgs=0 refArgs=0
checking=false resume via Dispatcher.run -> status 8 DONE fault=null
checking=true  resume via Dispatcher.run -> status 9 FAULT fault=live extent: reference register 0 is stale before <re-enter>
```

Why the freeze's test is green anyway: `RtsIfaceCheck.reEnterEnter()` bypasses the dispatcher —
`int status = f.next.code.run(f.next.label, f);` — and `dispatcherParkResumeAssert()` parks and
returns `BLOCK` but never resumes. No test in the freeze resumes through `Dispatcher.run`.

Failure scenario: W1.3 migrates `MVar.take` to `park` + `ReEnter`, the putter hands the value
into `r[0]`, the owner resumes the fiber, and the fiber faults — in exactly the configuration
the freeze's own RC-2 guard requires, since that guard is also gated on `f.checking`. `LitmusCheck`
already runs ten checking fibers, and the W1.1 harness is the checked layer by construction.

Confidence: VERIFIED-BY-EXECUTION.

Fix: `Info.block(CODE, 0, Abi.RETURN_POINT, "<re-enter>", 0, 1, 0, 0)`, and state the register
convention once, normatively, instead of deferring it to "documented per `Blocker`" (there is
no such slot on `Blocker`). Tests: a resume through `Dispatcher.run` with `checking=true` that
must reach `DONE`; a negative case with a second stale reference register that must still fault.

### F7-4 — HIGH — the one consumer of `CancelResult` reintroduces the loss WE-5 measured

`jvm/rts/src/ghcjvm/rts/Fiber.java:413-425` (both tips):

```java
  void clearBlockForAsync() {
    Object block = blockedOn;
    if (block instanceof Blocker blocker) {
      CancelResult result = blocker.cancel(this, waitToken);
      if (result == CancelResult.REMOVED) {
        if (blockedOn == block) {
          blockedOn = null;
        }
        waitToken = null;
      }
      // LOST / NOT_INTERRUPTIBLE: leave wait state; owner delivers as READY.
      return;
    }
```

Its only callers are `Dispatcher.pollAsync` (`Dispatcher.java:150-157`) and
`AsyncHarness.tryDeliver` (`AsyncHarness.java:63-74`), and both have already done
`req.markDelivered()` and both return `Abi.RAISE` **unconditionally afterwards**. The
`CancelResult` is therefore discarded: the comment "owner delivers as READY" describes an owner
that does not exist.

Measured, park then throwTo at the next safe point, clean export of `87d415b9` (identical at
`762bbb93`):

```
REMOVED         park->3 resume->9 | cancels=1 raised=SET reqDelivered=true pendingLeft=0 blockedOn=null         waitToken=null      edgeState=BLOCKED
LOST            park->3 resume->9 | cancels=1 raised=SET reqDelivered=true pendingLeft=0 blockedOn=STILL-LINKED waitToken=STILL-SET edgeState=BLOCKED
NOT_INTERRUPTIB park->3 resume->9 | cancels=1 raised=SET reqDelivered=true pendingLeft=0 blockedOn=STILL-LINKED waitToken=STILL-SET edgeState=BLOCKED
```

Two distinct defects:

- **`LOST`**: the exception is raised at *this* safe point, not "queued for the next safe point"
  after the hand-off lands. `CancelResult.java:6-11` states the obligation correctly —
  "*The owner must not unlink and must not undo the hand-off. Deliver any async exception as
  for a READY fiber (queued to the next safe point)*" — and the code violates it. WE-5 in
  `WAIT-WAKE-PROTOCOL-OPTIONS-r3.md`: "*do-not-cancel lost 0 values over 6000 puts;
  cancel-anyway destroyed 48*". This ships the cancel-anyway arm.
- **`NOT_INTERRUPTIBLE`**: `AsyncHarness.deliverable` gates on the fiber **mask** only
  (`UNMASKED` returns `true`); it never consults `Blocker.interruptibility()`. So an unmasked
  fiber parked on an `UNINTERRUPTIBLE` blocker is interrupted anyway, the `AsyncReq` is consumed
  (`reqDelivered=true`, `pendingLeft=0`, one-shot), and the fiber unwinds **while still linked**
  (`blockedOn=STILL-LINKED`, `WaitEdge` still `BLOCKED`). A stale armed edge after completion is
  one of the invariants W1.1 is being written to check, and `WaitEdge` is a Goal 0010 AC8
  classified edge.

Latency, stated honestly: no production class implements `Blocker` at either tip
(`grep -rn "implements Blocker" jvm/rts/src` → nothing), so this is **not reachable from
compiled Haskell today**. It is the semantics the freeze hands to the first WP that implements
`Blocker`, i.e. W1.3.

Confidence: VERIFIED-BY-EXECUTION for the observed states; CONFIRMED-BY-READING for the
"destroyed value" consequence (the Haskell continuation that would consume the hand-off never
runs; my probe's `r[0]` survives only because the probe has no frames to unwind).

Fix: make the callers respect the result — `NOT_INTERRUPTIBLE` must re-queue the `AsyncReq`
(or not poll it at all: consult `blocker.interruptibility()` inside `deliverable`) and must not
return `RAISE`; `LOST` must defer to the next safe point. Tests: the three arms driven **through
`Dispatcher.run`** asserting the delivered/pending/linked triple, not through a direct
`clearBlockForAsync()` call; plus WE-5's named schedule (a `cancel` returning `LOST` is followed
by delivery of the value that caused the loss).

Note the test as written asserts the hazard as success: `RtsIfaceCheck.blockerNotInterruptible()`
checks only `f.blockedOn == b && f.waitToken == edge` after calling `f.clearBlockForAsync()`
directly, so the residual link is recorded as the pass condition and the wrongful delivery is
never observed.

### F7-5 — HIGH — three frozen message shapes cannot carry their own documented obligations

`MessageThrowTo.java:4-10`:

```java
/**
 * Asynchronous exception delivery request via {@link Waker#postToOwner} (W0.7).
 *
 * <p>On a {@link FiberState#DONE} target the owner still releases the sender and
 * does not enqueue the target.
 */
public record MessageThrowTo(Fiber target, HsException exception) implements Message {
```

The record has **no sender**. The owner cannot release a sender it cannot name. WE-3 requires
exactly this ("*A `MessageThrowTo` whose target is `DONE` still releases its sender (CC-4 / R3-8)*")
and W1.6 is defined as "FIFO pending queue, **per-sender ack**, mutual throwTo symmetry break".

`MessageWakeup.java:9`:

```java
public record MessageWakeup(Fiber target) implements Message {
```

No token. `Blocker.cancel(fiber, token)` is token-addressed and `park` binds a `WaitEdge`
identity precisely so a settled wait cannot be re-settled — and then the wake, the other half
of the same protocol, is addressed by fiber alone. Two producers that both posted a wakeup for
one fiber (a timer and an MVar; a NIO readiness and a black-hole publish) cannot be
discriminated after the first drain makes the fiber `READY` and it parks again on something
else. That is the ABA case; `WaitEdge` already has a settled-once state machine
(`tryAwake`/`tryCancel`, `WaitEdge.java:51-71`) that the frozen wake message cannot reach.

`Message.java:12-13`:

```java
public sealed interface Message
    permits MessageWakeup, MessageThrowTo, MessageBlockedIndefinitely {
```

`sealed` is the right instinct for a freeze — no silent extension — but the `permits` list is
incomplete against `Waker`'s own Javadoc, which promises that "*black-hole wake … and value
hand-off completion notices go through `postToOwner`*". Consequence for the wave plan: every
WP that needs a message kind must edit `Message.java`. W1.3 (hand-off completion), W1.6
(sender ack), W1.7 (black-hole claim) are specified to run **in parallel and file-disjoint**
(wave plan section 7). Section 3's rule then applies: "*If two WPs need the same file,
serialise them or make one the owner*". A freeze exists to prevent that, and this one creates it.

Confidence: CONFIRMED-BY-READING.

Fix, before Wave 1: add the sender to `MessageThrowTo`, add the token to `MessageWakeup`,
enumerate the full `permits` list now (hand-off completion, black-hole wake, sender ack) even
if the bodies are empty, or declare `Message.java` a single-owner file held by W1.2 and say so
in the freeze document. Tests: a drain that must refuse a wakeup whose token is not the
fiber's current `waitToken`; a `DONE`-target throwTo that must release a named sender.

### F7-6 — HIGH — three gates reachable from `check` are red, at both tips, and none is recorded as an obligation

All three verified by execution in the worktree (read-only Python, no build):

**(a) `tests/e2e/test_runtime.py` ok-line count.** `EXPECTED_CHECKS = 55`
(`tests/e2e/test_runtime.py:27`), asserted as `len(lines) == EXPECTED_CHECKS` with the message
"the number of checks changed; update EXPECTED_CHECKS deliberately". `SelfCheck.java:54-56` now
calls `RtsIfaceCheck.run()`, which prints its own lines. Measured `SelfCheck` output: **85 lines
at `762bbb93`, 89 at `87d415b9`**, against a pinned 55. `make e2e` is a prerequisite of `check`
(`Makefile:106`), so `make check` and `make ready` are red. The branch does not touch
`tests/e2e/`.

**(b) `tests/foundation/test_java_test_classes_are_gated.py`.**

```
AssertionError: Lists differ: ['jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java'] != []
 : compiled test classes no gate runs:
jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java
```

The guard counts a class only when its simple name is a whole token in a check-reachable recipe
or in a file such a recipe *discovers*. `RtsIfaceCheck` is named only inside
`jvm/rts/test/.../SelfCheck.java`, which no discover root scans. In substance the class **is**
run by `check` (through `SelfCheck`), and I want that distinction on the record — but the guard
is itself a gate reachable from `check`, so the tree is red either way. The freeze document
§5 asserts coverage instead of recording the obligation: "*`RtsIfaceCheck` is also invoked from
`SelfCheck` so `make e2e` / `make check` cover the freeze*".

**(c) `tests/foundation/test_normative_documents_frozen.py`.**

```
AssertionError: Items in the first set but not the second:
'docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md' : a normative document is not frozen;
add it to NORMATIVE_DOCS with its digest, or it can be rewritten with the gate green
```

`NORMATIVE_ROOTS` includes `docs/architecture/` and the frozen set is *derived*, fail-closed by
design. A new document under a normative root is red until pinned. `NORMATIVE_DOCS` is on the
review denylist and is W0.1's file, and the wave plan's hash-refresh procedure does **not**
cover this (it is not MANIFEST drift).

Confidence: VERIFIED-BY-EXECUTION for all three.

Fix: (a) and (b) need a named owner — W0.3 for the Makefile line, or an explicit
`tests/e2e/test_runtime.py` update in the integration commit; (c) needs W0.1 to pin the digest.
Whichever the coordinator chooses, the freeze document's §5 claim must be replaced by the
recorded obligation, per wave-plan rule (6): a known failure is never excused because the
chosen gate does not run it.

### F7-7 — MEDIUM — `park` is not the operation WE-1 defines, and the lock and the happens-before edge are not frozen at all

`Fiber.java:336-349` at `87d415b9`:

```java
  public static Object park(Fiber fiber, Blocker blocker, WaitEdge edge) {
    if (fiber == null || blocker == null || edge == null) {
      throw new NullPointerException("park(fiber, blocker, edge)");
    }
    if (!Dispatcher.hasResumeNext(fiber.next)) {
      throw new IllegalStateException("park requires ResumePoint in f.next (RC-2 / INV-STACK-003)");
    }
    if (edge.waiter != fiber) {
      throw new IllegalArgumentException("WaitEdge.waiter must be the parking fiber");
    }
    fiber.blockedOn = blocker;
    fiber.waitToken = edge;
    return edge;
  }
```

WE-1's normative definition is four actions: "*allocates the token, performs the
`RUNNING → BLOCKED(t)` transition, **links the fiber into the blocker** and **settles the
`WaitEdge`**, and returns*". This performs the token bind and two field writes. It does not
link, does not transition (no state field exists; the `87d415b9` Javadoc honestly softens this
to "conceptually"), and does not settle the edge — measured `edgeState=BLOCKED` is the
constructor's initial value, not something `park` set.

Why it matters for a freeze rather than for an implementation: the whole point of one park
entry is that the token bind and the link happen together under one guard. Leaving the link to
"the caller's responsibility" means W1.3, W1.5 and W1.7 each choose their own order relative
to the token bind, which is the race WE-1 was written to close. Related gaps in the same area:

- **No lock is frozen.** D2's "one single lock for all shared objects" has no artifact — no
  `Rts.LOCK`, no lock-holder assertion, nothing. Six parallel WPs can each invent one. The
  freeze document mentions the lock only in a legend ("D2 one lock initially").
- **No happens-before edge is stated.** WE-2 names it: "*the unlock of the object's lock, or
  the owner's later acquisition of the message that was published under that lock*". The
  freeze document §4 says a foreign carrier "may write result registers + resume `Info` under
  the shared-object lock, then must `postToOwner`" and never states the acquire side.
  `Fiber.w`, `Fiber.r` and `Fiber.next` are plain fields; `Waker`'s Javadoc carries no
  memory-ordering contract. INV-RTS-004 requires documented ordering.
- **`park` does not enforce its own precondition.** Nothing checks that a guard is held.

Confidence: CONFIRMED-BY-READING (plus `edgeState` measured unchanged).

Fix: either land the link inside `park` (a `Blocker.link(fiber, edge)` callback keeps producers
disjoint) or say in the freeze document, as a recorded deviation from WE-1, that linking is
per-producer and name the WP that closes it. Add the lock object and the release/acquire
sentence to `Waker`'s contract.

### F7-8 — MEDIUM — the drain seam is the wrong shape and has no call sites

`Dispatcher.java:28-33`:

```java
  static void drainOwnerInbox(Fiber f) {
    if (f == null) {
      throw new NullPointerException("fiber");
    }
    // Goal 0023: apply queued Message values for f's owning capability.
  }
```

WE-3's drain is a **capability** inbox: "*the draining capability forwards the message to the
new owner and does not apply it*" when `Fiber.capId` has moved. A `drainOwnerInbox(Fiber)`
signature cannot express "drain my inbox and forward what is not mine" — it is addressed by
the wrong object. There are also zero production call sites (the only caller in the tree is
`RtsIfaceCheck.java:229`), so the **safe points are not frozen**: the contested part of WE-3 —
*where* the drain happens — remains prose. `87d415b9` softens the Javadoc to "call sites are
reserved for Goal 0023", which is honest but concedes the point.

Secondary: a package-private, no-op production method whose only caller is a test is at least
adjacent to "no test hooks in production classes". Goal 0023's structural rule (WE-17) is about
mutable statics and public mutable fields, so I do not call this a violation; I record it as a
thing to delete or wire.

Confidence: CONFIRMED-BY-READING.

Fix: freeze the drain on the capability (`Scheduler`/capability type) with the forwarding rule
in the signature's contract, and name the two call sites in `Dispatcher.run` even if the body
stays empty — a reserved call site is a freeze; a reserved sentence is not.

### F7-9 — MEDIUM — the two `WaitEdge.Kind` values WE-9 assigns to this protocol are missing, and `park` requires a `WaitEdge`

WE-9: "*Edge kinds this protocol adds, tied to Goal 0010 AC8: `MVAR` (the enum value exists and
is commented reserved), `BLACK_HOLE`, and `THROWTO_SENDER`.*" `WaitEdge.java:9-16` is unchanged
by this branch and has `STM_RETRY, TIMER, NIO, BOUND_PARK, STABLE_PTR, MVAR` — no `BLACK_HOLE`,
no `THROWTO_SENDER`. Since `park`'s signature *requires* a `WaitEdge`, W1.6 (throwTo senders)
and W1.7 (black holes) must both edit `WaitEdge.java`, and black-hole waits are the most common
`BLOCK` producer on master (`Thunk.java:262`).

WE-9 also says of the `final long cancelToken`: "*The `long` field is not the protocol token;
an implementation removes it or stops comparing it.*" The freeze neither removes it nor records
that it is dead, so two token concepts now coexist (`WaitEdge.cancelToken` and
`Fiber.waitToken` = edge identity), alongside two cancel mechanisms (`WaitEdge.tryCancel()`,
which is settled-once and `synchronized`, and `Blocker.cancel`, which is neither and does not
touch the edge state). Nothing reconciles them.

Confidence: CONFIRMED-BY-READING.

Fix: add the two kinds and either delete `cancelToken` or comment it dead, in this freeze;
state in one sentence which of the two cancel mechanisms is normative.

### F7-10 — MEDIUM — nothing mechanically pins the frozen surface

The freeze has no signature or digest pin of the Java it freezes. `RtsIfaceCheck` asserts
behaviours, not shapes: a downstream WP can change `Blocker.cancel`'s parameters, drop a
`CancelResult` value, or re-point `Info.reEnter()` and the freeze notices nothing as long as
the file still compiles and the nine cases still pass. The project already has the pattern in
two forms — `Abi.RTS_ABI` and the `NORMATIVE_DOCS` digest table — and this freeze uses neither.
Ironically the one mechanical pin that *would* apply, the normative-document digest, is exactly
the gate the branch leaves red (F7-6c).

Interfaces are otherwise sealed appropriately: `Message` is `sealed`, `ReEnter` is `final` with
a private constructor and a shared frame, `Blocker`/`Waker`/`ResumePoint`/`Stack` are open
because implementors are the point.

`Abi.java` is untouched and `Abi.RTS_ABI` stays `"ghc-jvm-rts-0.2-draft"`. I judge that correct:
nothing generated-code-visible changed. `Loader.RTS_ALLOWLIST` needs no entry either, since no
generated class names `Blocker`, `Waker`, `WaitEdge` or `Stack` — but if Goal 0024's option B
ever emits a direct `Fiber.park` call, `Blocker` and `WaitEdge` will need entries. Worth one
line in the freeze document.

Confidence: CONFIRMED-BY-READING.

Fix: a `RtsIfaceFreeze` test that pins the method descriptors of the eight frozen types (via
reflection, sorted, one string), so a downstream change to the surface is a deliberate line.

### F7-11 — MEDIUM — `Message` holds a strong `Fiber` reference and is not classified

WE-3 closes with an explicit obligation: "*A queued message holds a strong `Fiber` reference.
It is a scheduler root owned by the capability, **classified before an inbox exists** (Goal 0012,
`REACHABILITY-AND-GC.md` §4). It is not `WaitEdge.EdgeClass.ADMIN_ONLY` … It is not
`RESOURCE_TO_WAITER` …*". The three `Message` records now exist and hold `Fiber target`; the
freeze document does not classify them and `REACHABILITY-AND-GC.md` is untouched. INV-HEAP-002
requires administrative Java references to be explicitly classified as semantic or non-semantic
roots.

Confidence: CONFIRMED-BY-READING.

Fix: one row in the freeze document, or a recorded obligation naming the WP that adds the
`REACHABILITY-AND-GC.md` §4 row (that file is normative and digest-pinned, so it needs W0.1).

On the related question of whether `MessageBlockedIndefinitely` is premature: **I judge it
acceptable.** It declares a message shape and explicitly disclaims the mechanism ("*Ownership
apply is Goal 0023 / Goal 0012*"). INV-HEAP-003 forbids *claiming* blocked-indefinitely
behaviour from Java weak references; naming a message type is not that claim, and no detector
exists at either tip. It does add a third `permits` entry while the entries W1.3/W1.6/W1.7
actually need are absent (F7-5), which is a priority inversion rather than an invariant breach.

### F7-12 — MEDIUM — test genuineness: four checks that cannot fail, and a "FIFO" claim with no concurrency

`RtsIfaceCheck` at `762bbb93` prints 30 lines from nine case functions; at `87d415b9`, 34. No
loops, so the counts are distinct assertions rather than loop padding — good. But four of them
cannot fail:

```java
    Dispatcher.drainOwnerInbox(new Fiber(8, 64, false));
    check("drainOwnerInbox: callable no-op", true, "");
```

```java
    check(
        "FiberState names",
        FiberState.RUNNING != null
            && FiberState.BLOCKED != null
            && FiberState.READY != null
            && FiberState.DONE != null,
        "");
```

plus `check("Fiber implements Stack", Stack.class.isAssignableFrom(Fiber.class), "")` — a
compile-time fact — and `check("ResumePoint: info is frame", new ReEnterProbe().info() == ReEnter.frame(), "")`,
where `ReEnterProbe.info()` is the test's own body returning `ReEnter.frame()`. These inflate
the `SelfCheck` ok-line count that `EXPECTED_CHECKS` pins (F7-6a).

The `Waker` case is the one I would push back on hardest:

```java
    Waker waker =
        (fiber, message) -> {
          if (message.target() != fiber) {
            throw new IllegalArgumentException("target mismatch");
          }
          inbox.add(message);
        };
...
    check("waker: FIFO three messages", inbox.size() == 3, "size " + inbox.size());
```

`ArrayList.add` appending in call order is a property of the test's own lambda, not of the RTS.
Naming it "FIFO" attaches R2-5's ordering guarantee to a check that cannot evidence it. The
whole class is single-threaded and starts no thread. For an interface freeze that is a
defensible choice — but Goal 0023's prohibitions say "*No single-threaded test as the sole
evidence of a concurrency property*", and neither the class Javadoc nor the freeze document
says that no concurrency coverage is claimed. The class Javadoc instead over-claims the
opposite: "*Each case pairs a planted failure with a control that must pass*", which is true of
the park and dispatcher cases and false of the `Stack`, `Waker`, `FiberState` and `ReEnter`
cases.

Confidence: CONFIRMED-BY-READING (counts VERIFIED-BY-EXECUTION: 30 and 34 ok lines).

Fix: drop the four vacuous checks; rename `waker: FIFO three messages` to something that
describes what it tests (`postToOwner rejects a target mismatch`); add one sentence to the class
Javadoc and to freeze document §5 stating that this is a single-threaded shape check and that no
ordering or concurrency property is evidenced here.

### F7-13 — MEDIUM — the ownership table forbids the normal wake, and two Javadoc claims outrun the code

The ownership table is the best part of this branch: I enumerated `Fiber`'s field declarations
mechanically and found 34, and the table has a row for each of the 34. That is a real
deliverable, complete in the dimension the wave plan asked for.

Two problems inside it. First, the write column for the two wait fields:

```
| `blockedOn` | Owner; Self; legacy | **park / Owner cancel only** | Foreign clears illegal |
| `waitToken` | Owner; Self | **park / Owner cancel only** | WaitEdge identity |
```

A successful **wake** is neither `park` nor a cancel. Under the table as frozen, no writer is
permitted to clear `blockedOn` when a fiber is woken normally — so either the table is wrong or
every wake leaves a stale `blockedOn` and a stale armed `WaitEdge` after completion, which is
one of the invariants W1.1 exists to check and which feeds the ABA case in F7-5. Nothing in the
code clears them on resume today.

Second, there is **no row for fiber state**, because no field stores it. So `FiberState` is
frozen as four names whose storage W1.2 must add — to `Fiber.java`, a single-owner file — and
the ownership table cannot classify the field the state machine needs. The review question
"one field or two, and is the transition atomic under which guard" has no answer at this tip:
the transition is two plain non-atomic writes (`blockedOn`, then `waitToken`) with no guard
enforced.

Also in this class: `Fiber.park`'s Javadoc at `762bbb93` claims it "*records
`FiberState.BLOCKED`*" — it does not; `87d415b9` corrects this to "conceptually transitions
toward". And `Dispatcher`'s class Javadoc says "*`Fiber#park` is the sole `Abi#BLOCK` entry*"
while `park` has **zero** production callers and four production sites return `Abi.BLOCK`
directly. The freeze document §3.1 is more careful ("Every producer of `Abi.BLOCK` must go
through `park` (Goal 0023 wires this)"), but the Javadoc a downstream implementer reads is the
overclaim. Minor, same family: `Fiber` now carries both `stackDepthWords()` and `depthWords()`
for one concept, two names a downstream WP may choose between.

Confidence: CONFIRMED-BY-READING.

Fix: add the wake writer to the two rows; add a `state` row (or say plainly that state storage
is deferred and that `Fiber.java` stays W1.2-owned for it); make the `Dispatcher` Javadoc say
"will be" until it is.

### F7-14 — LOW — a second freeze document for Goal 0023, off the naming convention

W0.1 already landed `docs/testing/GOAL-0023-FREEZE.md` (pinned at `33ca81d663696d62` in
`NORMATIVE_DOCS`), and the wave plan lists "Freeze documents for 0023 and 0024" under **W0.1**.
This branch adds a second, `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md`. The wave plan
does authorise W0.7 to write "a freeze document", so this is not out of allowlist — but two
normative documents named "freeze" for one goal invite divergence, and every sibling document
of this kind is `docs/architecture/GOAL-00NN-INTERFACE-MAP.md`.

Confidence: FACT.

Fix: coordinator's call — rename to `GOAL-0023-INTERFACE-MAP.md`, or state in one line how the
two documents divide the work. Either way it needs the digest pin from F7-6c.

### F7-15 — LOW — `postToOwner` has two sources of truth for its target

```java
  void postToOwner(Fiber fiber, Message message);
```

`Message.target()` already names the fiber, and the Javadoc says the parameter "must match
`Message#target()`" with nothing enforcing it. In a frozen signature that is a permanent
opportunity for a mismatch bug.

Fix: `postToOwner(Message message)`, or keep both and assert equality in the contract and in
every implementation's precondition.

### F7-16 — LOW — the `REMOVED` arm can leave `blockedOn` and `waitToken` inconsistent

Measured: if a `cancel` implementation returns `REMOVED` having re-pointed `blockedOn`, the
guard `if (blockedOn == block)` correctly skips the clear, but `waitToken = null` runs
unconditionally:

```
after REMOVED while blockedOn moved: blockedOn=set-to-other waitToken=CLEARED
```

A fiber blocked on one blocker with a null token is a state no rule covers, and it is the state
in which `Blocker.cancel(this, null)` would next be called. Contrived today (no production
`Blocker`); free to fix.

Confidence: VERIFIED-BY-EXECUTION.

Fix: move `waitToken = null` inside the `blockedOn == block` guard. Also worth noting: double
cancel through `clearBlockForAsync` is benign today (measured `cancels=1`, the second call falls
through the `instanceof` chain), but Goal 0023 AC4 requires `Blocker.cancel` to answer "exactly
once per armed edge" and `CancelResult` has no value for "already cancelled / not linked", so
a direct second call by the owner — which is what W1.6 will do — is unspecified and the only
available answers (`LOST`, `REMOVED`) are both misleading. State the at-most-once precondition
in `Blocker`'s Javadoc, or add the fourth value.

---

## Goal 0023 acceptance criteria — does the freeze satisfy or contradict any?

| AC (quoted from `goals/0023-unify-rts-wait-wake-ownership.md`) | Effect of this freeze |
|---|---|
| 2. "*Option 4: every cross-capability effect is a `postToOwner` message applied at a semantic safe point; no direct mutation of another capability's fiber wait state*" | Neither met nor contradicted. `Waker` exists with no implementor; the freeze document's §4 foreign-carrier rule is consistent with WE-2. The drain shape is wrong (F7-8). |
| 3. "*One object lock guards all shared objects named in D2*" | **Not frozen at all** (F7-7). Nothing in the branch represents the lock. |
| 4. "*`Blocker.cancel` returns `removed` / `lost` / `notInterruptible` **exactly once per armed edge** (WE-5)*" | Names match exactly (`REMOVED`/`LOST`/`NOT_INTERRUPTIBLE`). "Exactly once per armed edge" is **unrepresentable** in the frozen SPI and unstated in its Javadoc (F7-16). The only consumer violates the `LOST` obligation (F7-4). |
| 5. "*no fiber left blocked after its wake condition is satisfied; no double-ready; no ready-of-DONE*" | Partially set up: the `DONE` rules are written into the `Message` Javadocs. The ownership table's write column forbids the normal wake from clearing `blockedOn` (F7-13), which works against this AC. |

No acceptance criterion is weakened, no oracle expectation or threshold is touched, and no
protected surface is edited. INV-TEST-001 and INV-TEST-003 are intact.

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on every commit | PASS — both commits, author and committer |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | PASS — `git log -p` scan for those plus `claude`/`gpt`/`anthropic`/`assistant` returned nothing |
| (b) no `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, threshold, allowlist or `NORMATIVE_DOCS` touch | PASS — 18 files, all `jvm/rts/**` plus one `docs/architecture/*.md`. The `FREEZE` in that filename is not `docs/testing/*FREEZE*`. |
| (c) SPDX on every new `.java` | PASS — `tests.foundation.test_spdx_headers` green; all 12 new SPI files and the test carry it |
| (c) SPDX comment on the new `.md` | PASS — `<!-- SPDX-License-Identifier: Apache-2.0 -->` line 1, matching `docs/research` convention |
| (d) every new Java test class run by a gate reachable from `check` | **FAIL** — F7-6b, verified; also F7-6a (`EXPECTED_CHECKS`) and F7-6c (unfrozen normative document) |
| (d) no test skips silently when a build product is missing | PASS — `test_runtime.py` asserts the class dirs exist ("run `make jvm` first") before running |
| (e) no test hooks in production classes | PASS with a note — no mutable static or public mutable field whose only writer is a test. `Dispatcher.drainOwnerInbox` is a no-op whose only caller is the test (F7-8). |
| (e) case counts are distinct behaviours, not loop-padded | PARTIAL — no loops, but four checks cannot fail (F7-12) |
| (f) commits small, coherent, buildable, one concern each | PASS — `762bbb93` freeze, `87d415b9` the RC-2 tightening; both compile clean with `-Xlint:all -Werror` and both are green on their own harnesses |
| (g) `Goal-0005-Category:` trailer on every commit touching `jvm/rts` | PASS — `Goal-0005-Category: none` on both |
| (h) no absolute machine paths or secrets in committed content | PASS — no `/Users/` or `/home/` in the diff |
| (i) stayed inside the W0.7 allowlist; did not do another WP's work | PASS — owns `Fiber.java`, `Dispatcher.java`, `Info.java` (three of its four named files; `Abi.java` untouched, which is fine), plus new `jvm/rts` files and its freeze document. It did **not** reach into the Makefile, `tests/`, `goals/` or `state/` — which is correct, and is why F7-6 needs another WP's hand. |

---

## Tests run

Everything below was built with `javac --release 25 -Xlint:all -Werror` from `git archive`
exports of the two commits into the reviewer's scratchpad. No `make` target was run; the
worktree was not written to. (`.build/jvm` exists in the worktree with a full
`ghc-jvm-compiler.jar`, timestamped while the WP was still committing; it is the WP's own
`make jvm`, not the reviewer's — I never built the `compiler` module.)

| What | `762bbb93` | `87d415b9` |
|---|---|---|
| `jvm/rts/src` compile | rc=0, no warnings | rc=0, no warnings |
| `jvm/rts/test` compile | rc=0, no warnings | rc=0, no warnings |
| `ghcjvm.rts.RtsIfaceCheck` | rc=0, 30 lines, 30 ok, 0 FAIL | rc=0, 34 lines, 34 ok, 0 FAIL |
| `ghcjvm.rts.SelfCheck` | rc=0, 85 lines, 85 ok, 0 FAIL | rc=0, 89 lines, 89 ok, 0 FAIL |
| `ghcjvm.rts.SchedCheck` | rc=0, 151 lines, 150 ok, 0 FAIL | rc=0, 151 lines, 150 ok, 0 FAIL |
| `ghcjvm.rts.AsyncCheck` | rc=0, 111 lines, 110 ok, 0 FAIL | rc=0, 111 lines, 110 ok, 0 FAIL |
| `ghcjvm.rts.StmCheck` | rc=0, 200 lines, 199 ok, 0 FAIL | rc=0, 200 lines, 199 ok, 0 FAIL |
| `ghcjvm.rts.LitmusCheck` | rc=0, 12 lines, 12 ok, 0 FAIL | rc=0, 12 lines, 12 ok, 0 FAIL |

Behaviour preservation on the four pre-existing concurrency harnesses is genuine: identical
counts at both tips, and the `SelfCheck` delta is exactly the embedded `RtsIfaceCheck` (85
lines less 30 is the 55 that `EXPECTED_CHECKS` pins).

Foundation tests (read-only Python, run in the worktree):

| Target | Result |
|---|---|
| `tests.foundation.test_java_test_classes_are_gated` | **FAIL** — `RtsIfaceCheck` ungated (F7-6b) |
| `tests.foundation.test_normative_documents_frozen` | **FAIL** — new document unpinned (F7-6c); other 3 tests in the module ok |
| `tests.foundation.test_spdx_headers` | ok |
| `tests.foundation.test_no_test_hides_after_main` | ok |
| `tests.foundation.test_document_arithmetic` | ok |

Reviewer probes (three classes, in the scratchpad, package `ghcjvm.rts`, compiled against each
export; never added to the repository): `CancelResult` consumption through
`Dispatcher.run`/`pollAsync`; the RC-2 caller-own-frame plant; `ReEnter` resume in checking and
non-checking mode; `REMOVED` pair consistency; double cancel. Outputs are quoted inline in
F7-1, F7-3, F7-4 and F7-16.

Not run, deliberately: `make jvm`, `make check`, `make ready`, `make check-report`, and the
requested `test_java_test_classes_are_gated` invocation under `nix develop` — the module is
pure Python with no build dependency, so I ran it with the system `python3` instead of taking a
Nix shell and a gate lease for it. F7-6b is verified either way.

---

## Downstream reliance — what Wave 1 may and may not build on

**Can be relied on (stable at `87d415b9`, no known reason to move):**

- `Stack` as `Fiber`'s public stack SPI: `reserve/pushW/pushR/pushInfo/popW/popR/topInfo` are
  the pre-existing methods, unchanged; `depthWords/depthRefs/summary` delegate to the existing
  `stackDepthWords/stackDepthRefs/stackSummary`. Segment restore and `UnderflowFrame`
  collaboration stay package-private. INV-STACK-001/002 untouched; INV-STACK-003 is asserted by
  `park`'s precondition.
- `Fiber.waitToken` as a public field holding the `WaitEdge` **object identity** as the cancel
  token (WE-9's choice), and `park` returning that same object.
- `CancelResult`'s three names and the `LOST` obligation as written in its Javadoc — the
  *contract* is right even though the current consumer violates it (F7-4).
- `Interruptibility`'s three values, including `DEFERRED_TO_CALL_RETURN`.
- `FiberState`'s four names.
- `Blocker` as "the wait resource answers cancel", and `Waker`/`postToOwner` as the single
  funnel — the *shape* of the ownership model.
- The 34-row `Fiber` ownership table as the classification baseline, with the two corrections
  in F7-13.
- `ReEnter` being a shared singleton frame installed into `f.next` (not pushed), and resume
  entering `r[0]`.
- **A consequence downstream must plan for:** at `87d415b9`, `park` *refuses* a plain
  `Abi.FUNCTION` `Info` in `f.next`. Every producer migrating to `park` must install a `ReEnter`
  or a compiler `RETURN_POINT`, so the current "resume re-runs my own block and re-checks the
  condition" model (`MVar.java:55,83,95`, `Thunk.java:262`) is a rewrite, not a wrapper. The old
  and new paths do coexist without a duplicate-frame hazard — `waitToken` stays null on the old
  path, so the checking guard is skipped, and resume is whatever `f.next` says — but a producer
  migrated half-way (park + `ReEnter`, wake path still assuming re-execution) would silently
  consume a stale `r[0]`, and nothing in this freeze detects that. Per-producer failing-first
  tests are the only guard.

**Must NOT be relied on yet:**

- `Interruptibility` being honoured anywhere: `AsyncHarness.deliverable` ignores it (F7-4).
- `LOST` deferring delivery: it does not (F7-4).
- `ReEnter` as a usable resume frame on the checked path: it faults (F7-3).
- `MessageThrowTo` / `MessageWakeup` field lists, and the `Message` `permits` list: all three
  must change for W1.3/W1.6/W1.7 (F7-5). **W1.6 in particular cannot start against this tip** —
  its per-sender ack has no field to live in.
- `Dispatcher.drainOwnerInbox`'s signature and its call sites (F7-8). **W1.2 should expect to
  replace it**, not extend it.
- Any lock identity or lock order, and any happens-before edge for the foreign payload write
  (F7-7). W1.2 owns this and must publish it before W1.3–W1.7 start.
- Fiber state storage: no field exists; `Fiber.java` must stay single-owner for W1.2 (F7-13).
- `park` linking the waiter: it does not; producers still link (F7-7).
- `WaitEdge.Kind` covering black holes or throwTo senders (F7-9) — **W1.6 and W1.7 will collide
  on `WaitEdge.java`** unless the coordinator adds the kinds now or assigns the file.

Per-WP summary: **W1.2 (ownership core)** can start on the `Waker`/`Blocker`/`FiberState`
shapes but must define the lock, the state field, and the real drain — three things the freeze
did not freeze. **W1.3 (MVar)** can start on `park`/`Blocker`/`CancelResult` only after F7-3
and F7-4 land, and needs a hand-off-completion `Message`. **W1.6 (throwTo)** is blocked on F7-5.

---

## Retracted

- I initially suspected `Info.block` of overriding its `kind` argument, from two failing checks
  in my first build. It does not (`Info.java:56-59` passes `kind` through). The failures came
  from compiling a worktree that was being edited mid-review — new tests against old
  production code. Retracted; the real finding is F7-2, and the run was discarded and redone
  from clean exports.
- I initially suspected that a double `clearBlockForAsync` would call `Blocker.cancel` twice.
  Measured `cancels=1`: the first cancel nulls `blockedOn`, so the second call falls through
  the `instanceof` chain. Retracted as a defect; the documentation gap it pointed at is kept in
  F7-16, because the owner in W1.6 will call `Blocker.cancel` directly rather than through
  this chain.
