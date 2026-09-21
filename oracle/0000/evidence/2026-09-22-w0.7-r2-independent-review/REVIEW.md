# W0.7 second attempt — independent adversarial review (prefix F7R)

Target: branch `agent/grok/w0.7-rts-iface-r2`, tip `00e525e7`, base `49ffc1a0`
(verified an ancestor of `master` = `c9f358ae`, 18 commits behind it).
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.7-rts-iface-r2` — read-only; no file in any
repository tree was created, edited or deleted, and no git mutation was made.

Method. All builds and runs were done from a `git archive` export of `00e525e7` into the
reviewer's scratchpad, with `javac --release 25 -Xlint:all -Werror` (the flags
`nix/jvm-modules.nix` pins) and the Nix-pinned JDK already on `PATH` (temurin 25.0.3).
`make jvm` was **not** run: it writes `.build/` into the tree under review, and the preamble
forbids writing to a repository tree. The export compile + `java -cp` runs are the same work
`make jvm` + `make rts-test` would do (the freeze document §5 gate is literally this command
sequence). Two Python foundation modules need `git ls-files`, so those were run in the worktree
under `nix develop` with `PYTHONDONTWRITEBYTECODE=1`; `git status --porcelain` was empty before
and after every such run.

Worktree integrity: `HEAD` = `00e525e789325fe7f72614b8f208eede83aa5df1`,
`git status --porcelain` empty, `git diff 00e525e7` empty, at the start **and** at the end of the
review. The tree was not edited under me (contrast F7-2 of the first round).

---

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.**

All five blockers of `coord/verdicts/W0.7-87d415b9.md` are genuinely addressed, and I verified
each by execution rather than by reading the commit messages. The eight MEDIUM items are
addressed too, six of them well. This is a much stronger freeze than `87d415b9`: `park` links
and transitions, the D2 lock is a named object with a stated release/acquire edge, the message
vocabulary is complete enough that **no** Wave-1 WP needs to edit `Message.java`, the drain is a
capability method with three real production call sites, and there is a mechanical inventory pin.

Four items must land **before** integration. Three are in files W0.7 already owns and are small;
the fourth is a coordinator sequencing constraint.

1. **F7R-1 (HIGH)** — the frozen state machine has no writer that returns a fiber to `RUNNING`, and
   the ownership table does not permit one, so `Fiber.park` can be called **at most once per
   fiber**. Measured. One code line plus two document lines; cheapest now, because the document
   is about to be digest-pinned.
2. **F7R-2 (HIGH)** — a deferred (`LOST`) async request is raised at the next safe point with the
   fiber's mask ignored, and `AsyncHarness.deliverable`'s new early return makes the existing
   production `Scheduler.throwTo` acknowledge the **wrong sender**. Measured at all three mask
   values. Both are in `Dispatcher.java` / `AsyncHarness.java`, which W0.7 owns.
3. **F7R-4 (MEDIUM)** — the inventory pin does not cover the `Message` record components, so the
   one surface W1.3 is most likely to retype is unpinned. Demonstrated with a mutation: changing
   `MessageHandOffComplete.payloadSlot` from `Object` to `int` compiles clean and leaves
   `RtsIfaceCheck` 68/68 green.
4. **F7R-6 (MEDIUM)** — the committed obligation record states a reachability that is false
   (`check-rts` is **not** a prerequisite of `check`), and the Makefile hunk it describes does not
   gate the class. W0.3-r3 does: I verified the foundation gate turns green with W0.3-r3's
   Makefile over this tree. Correct the record, drop the Makefile hunk (safe — see F7R-6), and
   integrate only in a batch that contains W0.3-r3.

**Integration sequencing (hard):** `tests.foundation.test_normative_documents_frozen` is red at
this tip because `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` is a new document under a
normative root and is unpinned. `foundation-tests` is a prerequisite of `check`. So integrating
this tip without the W0.1/governor `NORMATIVE_DOCS` pin in the same batch leaves `make check`
red, and the wave plan requires the FULL gate at every interface-freeze commit. The branch
correctly refused to edit that table and recorded the request
(`…/W0.1-REQUEST-F7-6-NORMATIVE-PIN.md`); the pin is the coordinator's to apply.

**On launching Wave 1:** the surface itself is now stable enough. Nothing in my findings changes
a signature in `IFACE_INVENTORY_PIN`; F7R-1 adds a permitted writer to a table row, and
F7R-2 and F7R-3 are behaviour inside W0.7's own two files. With items 1–4 done, **W1.2 may start, and
W1.3 / W1.6 / W1.7 / W1.10 may start against W1.2** — the collision the freeze existed to prevent
(`Message.java`, `WaitEdge.java`) is closed. The per-WP split is in "Downstream reliance".

Merits, plainly: 68 distinct named checks with no loop padding; a real RC-2 plant that faults on
a non-null-code `FUNCTION` frame; a resume **through** `Dispatcher.run` in checking mode with a
paired negative; three genuine `CancelResult` arms driven through the dispatcher; all four
pre-existing harnesses byte-for-byte unchanged in count and green; correct metadata and trailers
on all seven commits; and the first review committed byte-identically (sha256 match).

---

## Findings

### F7R-1 — HIGH — nothing returns a fiber to `RUNNING`, so `park` works exactly once per fiber

`jvm/rts/src/ghcjvm/rts/Fiber.java:359-367` at the tip:

```java
    if (fiber.state != FiberState.RUNNING) {
      throw new IllegalStateException("park requires FiberState.RUNNING, got " + fiber.state);
    }
    blocker.link(fiber, edge);
    fiber.blockedOn = blocker;
    fiber.waitToken = edge;
    fiber.state = FiberState.BLOCKED;
    return edge;
```

`Fiber.state` has exactly three writers in the whole production tree: the field initializer
(`Fiber.java:77`, `= FiberState.RUNNING`), `park` (`→ BLOCKED`) and `clearBlockForAsync`'s
`REMOVED` arm (`Fiber.java:447-449`, `BLOCKED → READY`). `Dispatcher.run` never writes it. The
freeze document's own ownership table forbids the missing writer: the `state` row's write column
is "**park / Owner wake / Owner cancel**" and §4 closes with "Owner wake apply clears
`blockedOn` / `waitToken` and sets `state=READY`". `READY`, never `RUNNING`.

Measured (reviewer probe P1, clean export of `00e525e7`):

```
P1 after park1: state=BLOCKED
P1 after cancel REMOVED: result=REMOVED state=READY blockedOn=null waitToken=null
P1 second park: REFUSED IllegalStateException: park requires FiberState.RUNNING, got READY
P1 woken-by-hand fiber after Dispatcher.run: status=8 state=BLOCKED
P1 re-park after full run: REFUSED park requires FiberState.RUNNING, got BLOCKED
```

Failure scenario: W1.3 migrates `MVar.take` to `park`. The first take parks and is woken; the
second take on the same fiber throws `IllegalStateException` out of `park` — i.e. out of `Code.run`,
through the dispatcher loop, as a Java exception rather than a Haskell fault. Every loop that
waits twice hits it. No test in `RtsIfaceCheck` can see this: each of the fourteen case functions
allocates a fresh `Fiber`, so no fiber is ever parked twice.

Why this is a freeze item and not just a W1.2 implementation detail: the wave plan makes W1.2 the
single owner of the state machine, so W1.2 *can* add the write — but it would then have to amend a
`NORMATIVE_DOCS`-pinned document's ownership table to be allowed to, and the table is the artifact
downstream WPs are told to classify against. A freeze that defines a four-state machine and omits
one of its four transitions hands the ambiguity to six parallel WPs.

Confidence: VERIFIED-BY-EXECUTION.

Fix: add the resume transition and name its writer. Either `Dispatcher.run` sets
`f.state = FiberState.RUNNING` when it begins running a fiber (add "Self (dispatch entry)" to the
`state` row's write column), or state plainly in §3.1 and §6 that `READY → RUNNING` is unassigned
and that `park`'s `RUNNING` precondition is unsatisfiable for a re-parking fiber until W1.2 lands
it. Tests: park → cancel `REMOVED` → resume → park again must succeed; park → owner wake → park
again must succeed; and a `DONE` fiber must be refused.

### F7R-2 — HIGH — a deferred `LOST` request ignores the mask, and `deliverable`'s new early return makes `Scheduler.throwTo` ack the wrong sender

Two defects with one cause. `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:45-48`:

```java
  /** True when the fiber's mask permits delivery now. */
  public static boolean deliverable(Fiber f) {
    if (f.deferredAsync != null) {
      return true;
    }
```

and `AsyncHarness.java:67-75` (the deferred arm of `tryDeliver`, reached before any mask test):

```java
    if (f.deferredAsync != null) {
      AsyncReq req = f.deferredAsync;
      f.deferredAsync = null;
      if (!req.markDelivered()) {
        return f.fault("double delivery of deferred " + req);
      }
      f.deliveringAsync = true;
      f.raised = req.exception;
```

`Dispatcher.raiseDeferred` (`Dispatcher.java:212-224`) is the same shape, also with no mask test.

**(a) Mask bypass.** The `LOST` rule the branch implements says (freeze §3.3, and
`CancelResult.java:7-11` verbatim) "*Deliver any async exception as for a READY fiber (queued to
the next safe point)*". Delivery to a READY fiber is mask-gated — that is what `deliverable`'s
remaining body does. The deferred path is not. `f.mask` is written by `MaskFrame`
(`MaskFrame.java:31,38`) and `CatchFrame.java:39`, so the mask can differ between the safe point
that deferred and the safe point that delivers. Measured (probe P2/P2b; status 9 = `Abi.FAULT`,
the terminal state of an uncaught raise on a frameless probe fiber — the evidence is `raised=SET`):

```
P2 mask=0 deferredAfterFirst=true secondStatus=9 raised=SET deliveringAsync=false
P2 mask=1 deferredAfterFirst=true secondStatus=9 raised=SET deliveringAsync=false
P2 mask=2 deferredAfterFirst=true secondStatus=9 raised=SET deliveringAsync=false
P2b masked second safe point: status=9 raised=SET mask=2
```

`mask=2` is `Abi.MASKED_UNINTERRUPTIBLE`. The contrast is already in the tree: `AsyncCheck`'s
mask matrix asserts that an ordinary pending request is *not* delivered at `mask=2`. So the branch
introduces a path that delivers an async exception inside a `mask_` region. That is an
INV-RTS-002 differential-conformance obligation and CC-9/RC-8's own subject matter.

**(b) Wrong sender acked.** `Scheduler.throwTo` (`Scheduler.java:164`) calls
`AsyncHarness.deliverable(target)` and then `async.tryDeliver(target, "throwto")`, and reports
`"delivered"` to *its* sender when it sees `Abi.RAISE`. With a deferred request present,
`deliverable` returns `true` for the wrong reason and `tryDeliver` raises the **previous**
sender's exception. Measured (probe P5, through the real `Scheduler`):

```
P5 ackA=blocked deferred=true pending=0
P5 ackB=delivered raised=fromA pendingLeft=1 deferred=false
```

Sender B is told "delivered" although B's exception is still pending; sender A, whose exception
was actually raised, stays `blocked` on the target for ever (its ack never comes). Exactly-once
`throwTo` ack and per-sender ack are W1.6's named deliverable and a Goal 0023 AC-5 obligation.

Reachability, stated honestly: both need a `Blocker` that returns `LOST`, and
`grep -rn "implements Blocker" jvm/rts/src` finds none, so neither is reachable from compiled
Haskell today. `Scheduler.throwTo` is production code, and this is the semantics W1.3 turns on.

Confidence: VERIFIED-BY-EXECUTION.

Fix: keep the request in `deferredAsync` and gate its raise on the same mask predicate as an
ordinary pending request (deliver when `mask == UNMASKED`, or `MASKED_INTERRUPTIBLE` while
blocked); drop the early return in `deliverable` and instead make the mask test consider
`deferredAsync` as a queued request. Tests: a deferred request must not raise at `mask=2` and must
raise once the mask returns to `UNMASKED`; `Scheduler.throwTo` with a deferred request present
must not ack the new sender, and the earlier sender must be acked when its exception is raised.

### F7R-3 — MEDIUM — `NOT_INTERRUPTIBLE` re-queues at the tail, breaking the documented FIFO, and re-cancels once per safe point

`jvm/rts/src/ghcjvm/rts/Dispatcher.java:196-203`:

```java
      case NOT_INTERRUPTIBLE -> {
        // Leave the one-shot request pending; do not unwind.
        f.enqueueAsync(req);
        return -1;
      }
```

`Fiber.enqueueAsync` is `pending.addLast(req)` (`Fiber.java:413-415`), and the request was already
removed from the head by `f.pollAsync()` (`pending.pollFirst()`). `AsyncReq`'s own class Javadoc
is "*Ordering is FIFO on the target `Fiber`'s pending queue*", and W1.6 is specified as "FIFO
pending queue, per-sender ack". Measured (probe P4, two senders, three safe points):

```
P4 enqueued: A=#1 A from senderA B=#2 B from senderB pending=2
P4 pass 0: cancels=1 pending=2 raised=null
P4 pass 1: cancels=2 pending=2 raised=null
P4 pass 2: cancels=3 pending=2 raised=null
P4 queue order after 3 safe points: B A
```

Two things in one measurement. The queue is rotated, so the order senders are served in depends on
how many safe points the fiber passed while uninterruptible — the FIFO property is lost. And
`Blocker.cancel` is invoked once per safe point on one armed edge (`cancels=3`), while Goal 0023
AC-4 requires `cancel` to answer "exactly once per armed edge". The freeze states no at-most-once
precondition on `Blocker.cancel` (the first review's F7-16 asked for one, or for a fourth
`CancelResult` value for "already cancelled / not linked"); neither landed, and now the frozen
dispatcher itself is the repeat caller.

Confidence: VERIFIED-BY-EXECUTION.

Fix: do not pop before you know the outcome — peek, or add a package-private `requeueFirst` and use
it in this arm; and either consult `blocker.interruptibility()` once before polling, or state in
`Blocker`'s Javadoc that `cancel` is idempotent and may be called at every safe point while the
wait is uninterruptible. Tests: two senders and an `UNINTERRUPTIBLE` blocker — after N safe points
the head must still be the first sender; and a cancel counter must match the stated contract.

### F7R-4 — MEDIUM — the inventory pin does not cover the record components, `park`, or the seam methods

`RtsIfaceCheck.IFACE_INVENTORY_PIN` (`jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java:29-44`) pins the
declared methods of `Blocker`, `ResumePoint`, `Stack`, `Waker`, the values of `CancelResult`,
`FiberState`, `Interruptibility`, `WaitEdge.Kind`, and the `Message` `permits` list — by **simple
name only**:

```java
          + "Message.permits=[MessageBlackHoleWake, MessageBlockedIndefinitely, MessageHandOffComplete,"
          + " MessageShutdown, MessageThrowTo, MessageWakeup];"
```

`inventoryFingerprint()` collects `Message.class.getPermittedSubclasses()` and keeps
`getSimpleName()`. No record component, and no signature of `Fiber.park`, `Info.reEnter()`,
`Capability.drainInbox()`, `Message.target()`, `ReEnter.frame()/isReEnter()`, `RtsLock.LOCK`,
`WaitEdge.EdgeClass` or `WaitEdge.State` is in the string. The verdict asked for "an inventory
digest test that fails on **any** signature change".

Demonstrated by mutation (scratch copy of the export, one line changed in
`MessageHandOffComplete.java`, test tree untouched):

```
M1  MessageHandOffComplete(Fiber target, Object token, Object payloadSlot)
 -> MessageHandOffComplete(Fiber target, Object token, int payloadSlot)
    src rc=0  test rc=0  RtsIfaceCheck: lines=68 ok=68 FAIL=0
```

The message record W1.3 owns can be retyped with `-Werror` clean and the freeze silent — the exact
event the pin exists to catch, on the exact type the freeze document labels "W1.3".

Confidence: VERIFIED-BY-EXECUTION (mutation).

Fix: extend `inventoryFingerprint()` with `getRecordComponents()` per permitted subclass (name +
type, sorted) and with the descriptors of `Fiber.park`, `Info.reEnter`, `Capability.drainInbox`,
`Message.target`, `ReEnter.frame`, `ReEnter.isReEnter`, plus `WaitEdge.EdgeClass`/`State` values;
re-baseline the pin string in the same commit. Test: the mutation above must turn the pin red.

### F7R-5 — MEDIUM — the drain safe points are not pinned: deleting all three call sites keeps every harness green

`Dispatcher.java:118-130` plus three call sites (`CONTINUE`, post-`YIELD`, `BLOCK`) are a real
improvement on `87d415b9`'s zero call sites, and `Capability.drainInbox()`
(`Capability.java:21-31`) is the right object with the forwarding rule in its contract. But the
check that claims to prove it:

```java
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "drain-done", 0, 0, 0, 0);
    int status = Dispatcher.run(f);
    check("drain: Capability.drainInbox reachable via Dispatcher", status == Abi.DONE, "status " + status);
```

asserts only that the fiber reached `DONE`. Demonstrated by mutation — all three
`drainAtSafePoint(f);` lines deleted from `Dispatcher.run`, nothing else changed:

```
M2 removed call sites: 3
   RtsIfaceCheck lines=68 ok=68 FAIL=0
   SelfCheck ok=123 FAIL=0 | SchedCheck ok=150 | AsyncCheck ok=110 | StmCheck ok=199 | LitmusCheck ok=12
```

Every gate stays green with the seam gone, including the check named after it. Since the body is a
no-op and a counter in `Capability` would be a production test hook (Goal 0023 WE-17), the honest
pin is structural: assert that `Dispatcher`'s class file references
`ghcjvm/rts/Capability.drainInbox` (constant-pool scan, the same style as the existing bytecode
checks), or that `drainAtSafePoint` is called from the three arms via a source-shape test.

Confidence: VERIFIED-BY-EXECUTION (mutation).

Fix: as above; or drop the word "reachable" from the check name and record in freeze §3.2 that the
safe points are asserted by review only, naming W1.2 as the WP that makes them testable.

### F7R-6 — MEDIUM — the committed obligation record states a reachability that is false, and the Makefile hunk does not gate the class

`oracle/0000/evidence/2026-09-22-w0.7-independent-review/W0.3-OBLIGATION-RtsIfaceCheck.md:8-9`:

```
**W0.7-r2 action:** wired into the existing `rts-test` leaf (prerequisite of
`check-rts` → `check`):
```

`check-rts` is not a prerequisite of `check`. `check`'s prerequisite list (`Makefile:146`) is
`validate … jstg-reader-check`; it contains neither `check-rts` nor `rts-test`. Freeze document
§5 carries the same implication ("Makefile `rts-test` names both (F7-6b)"). Measured at the tip,
in the worktree under `nix develop`:

```
tests.foundation.test_java_test_classes_are_gated
AssertionError: Lists differ: ['jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java'] != []
Ran 4 tests  FAILED (failures=1)
```

So the Makefile hunk this branch added — which is also outside W0.7's file allowlist — does not
close F7-6b. W0.3-r3 does. `agent/grok/w0.3-build-layout-r3` (`9aa1c342`) adds
`rts-iface-check` to `CHECKS`, to `check` and to `gate-jvm`, and its recipe runs the exact class
name:

```make
rts-iface-check: ## W0.7 RTS interface freeze harness (RtsIfaceCheck)
	@$(MAKE) --no-print-directory rts-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RtsIfaceCheck
```

Verified counter-factually: this tree with W0.3-r3's `Makefile` substituted gives
`test_java_test_classes_are_gated` → `Ran 4 tests OK`.

Dropping the Makefile hunk at cherry-pick, as the READY line proposes, is therefore **safe**: the
only thing it removes is a duplicate `RtsIfaceCheck` invocation inside a target that `check` does
not reach; `RtsIfaceCheck` keeps running through `SelfCheck` (which `e2e` runs) and, once W0.3-r3
is in, through `rts-iface-check`. W0.7-r2 and W0.3-r3 both rewrite the `rts-test:` recipe line, so
keeping the hunk also invites a cherry-pick conflict for no benefit.

Confidence: VERIFIED-BY-EXECUTION.

Fix: correct the obligation record to name `rts-iface-check` on W0.3-r3 as the closing target and
state plainly that the gate is red until that lands; same correction in freeze §5; drop the
Makefile hunk. Wave-plan rule (6) — a known failure is not excused because the chosen gate does
not run it — is otherwise satisfied by the two coord records.

### F7R-7 — MEDIUM — `waitToken` is never cleared by any production wake, so a partly-migrated fiber faults in checking mode

`Dispatcher.java:83-86`:

```java
          drainAtSafePoint(f);
          if (f.checking && f.waitToken != null && !hasResumeNext(f.next)) {
            return f.fault("BLOCK after park without ResumePoint in f.next (RC-2)");
          }
```

The guard is correct in itself and it is what makes the F7-1 real plant work. But it depends on
`waitToken` being cleared when the wait ends, and the only production clear is
`clearBlockForAsync`'s `REMOVED` arm — the async path. The legacy wake paths
(`Thunk.publish` / `Scheduler.ready` / the MVar hand-off) do not touch `waitToken`, because none
of them knows about it yet. Measured (probe P7: park; then clear `blockedOn` and `state` the way a
legacy wake does; then block again from a legacy producer with its own `FUNCTION` frame, which is
`MVar.java:55,83,95` and `Thunk.java:262`):

```
P7 legacy BLOCK after an earlier park: status=9 fault=BLOCK after park without ResumePoint in f.next (RC-2) waitToken=STILL-SET
```

This is the answer to "do the old and new paths coexist without a duplicate-frame hazard": they
coexist only while no single fiber uses both. The first fiber that parks on a migrated producer and
later blocks on an unmigrated one faults in checking mode — and `LitmusCheck` runs ten checking
fibers, while the W1.1 harness is the checked layer by construction. Latent today (no production
`park` caller), but it lands on W1.2's first partial migration, which is the whole shape of
W1.3–W1.8 running in parallel.

Confidence: VERIFIED-BY-EXECUTION.

Fix: state in freeze §3.1 that a wake must clear `waitToken` and that the guard is defined only for
fibers whose last wait went through `park`; better, give the owner a single
`Fiber.unpark(fiber, token)` in this freeze that clears `blockedOn`, `waitToken` and sets
`state` — then there is one writer for the pair, as there is one for park. Tests: park → legacy
wake → legacy block must not fault; park → owner unpark → park must succeed.

### F7R-8 — MEDIUM — the `WaitEdge` is left armed after a cancel, and nothing says who settles it

`park` binds the edge as the token but never touches its state machine, and `Blocker.cancel`'s
contract does not mention it. Measured (probe P3):

```
P3 edge after park: BLOCKED
P3 edge after REMOVED cancel: BLOCKED (fiber state READY)
```

So after a successful cancel the `WaitEdge` is still `State.BLOCKED` — an armed edge on a fiber
that is `READY`. "No armed edge after completion" is one of the invariants W1.1 is being written to
check, and `WaitEdge` is the Goal 0010 AC8 classified edge that Goal 0012's HRP consumes.

The freeze does resolve the *token* question well (freeze §3.3: "Normative cancel mechanism for
park waits is `Blocker.cancel`; `WaitEdge.tryCancel` is Goal 0010 edge settlement and is not the
park-token path", and `WaitEdge.cancelToken`'s Javadoc now declares the `long` dead for new
paths — both first-round asks). What it does not answer is whether anyone must still *settle* the
edge state for a park wait. As frozen, `tryAwake`/`tryCancel` are dead for park waits, so
W1.3 and W1.7 will each decide for themselves.

Confidence: VERIFIED-BY-EXECUTION (edge state), CONFIRMED-BY-READING (the silence).

Fix: one sentence in §3.3 — either "park waits do not use `WaitEdge.State`; it stays `BLOCKED` and
is not read" (and then say so in the `WaitEdge.State` Javadoc, so a downstream WP does not trust
it), or "the owner settles the edge with `tryAwake`/`tryCancel` in the wake/cancel apply". Test:
whichever is chosen, assert it after a `REMOVED` cancel and after a wake.

### F7R-9 — MEDIUM — two checks cannot fail, and one tests only the test's own stub

The four vacuous checks the first review named are gone (`drainOwnerInbox` no-op, `FiberState`
names, `Fiber implements Stack`, `ResumePoint: info is frame`), the `waker: FIFO three messages`
claim is gone, and both the class Javadoc and freeze §5 now state that this is a single-threaded
shape check with no concurrency property evidenced. Three residuals, all in `RtsIfaceCheck.java`:

```java
    check(
        "WaitEdge.Kind BLACK_HOLE/THROWTO_SENDER",
        WaitEdge.Kind.BLACK_HOLE != null && WaitEdge.Kind.THROWTO_SENDER != null,
        "");
```

Enum constants are never null; removing one is a compile error, not a check failure. This **cannot
fail**, and it is redundant: `IFACE_INVENTORY_PIN` already pins `WaitEdge.Kind.values`.

```java
    check(
        "blocker: declares UNINTERRUPTIBLE",
        b.interruptibility() == Interruptibility.UNINTERRUPTIBLE,
        "");
```

`StubBlocker.interruptibility()` returns the constructor argument, so this asserts a property of
the test. It cannot fail while the stub is written this way.

Third, `drain: Capability.drainInbox reachable via Dispatcher` — F7R-5, cannot fail for the
property its name claims.

Also worth one line: nothing in production reads `Blocker.interruptibility()` at this tip
(`grep` finds only the freeze document, the enum's own Javadoc and the test). The three-way
outcome is driven entirely by what `cancel` returns, which is a legitimate choice, but
`Interruptibility` is frozen unconsumed — downstream must not assume it is honoured anywhere.

Confidence: CONFIRMED-BY-READING (counts VERIFIED-BY-EXECUTION: 68 ok lines, 14 case functions,
no loops).

Fix: delete the first two checks (the pin covers the first); `55 + 68 = 123`, so
`EXPECTED_CHECKS` moves with them — update it in the same commit.

### F7R-10 — LOW — `park` neither holds nor asserts the guard its contract requires

The contract is explicit — `Fiber.java:337-339`, "*Called by the owning capability while holding
the blocker's guard (`RtsLock.LOCK` for D2's first implementation)*" — and freeze §3.1 repeats it.
Nothing enforces it. Measured (probe P6):

```
P6 holdsLock(RtsLock.LOCK) before park=false
P6 park succeeded with no guard held, token=true
```

`park` is a three-field write plus a `link` callback; unguarded, the token bind and the link are
not atomic against a concurrent `cancel`, which is the race WE-1 exists to close. This was
acceptable at `87d415b9` because no lock existed; now one does, so the check is available.

Confidence: VERIFIED-BY-EXECUTION.

Fix: `if (!Thread.holdsLock(RtsLock.LOCK)) throw new IllegalStateException(...)` in `park`, or
`assert Thread.holdsLock(...)`. It is a production precondition check, not a test hook, and it
makes D2's "one lock" load-bearing instead of documentary. Test: a `park` with no guard held must
throw; the same `park` inside `synchronized (RtsLock.LOCK)` must succeed. (If the coordinator
prefers to keep `park` lock-agnostic for a later lock-striping goal, say that in §3.1 and drop the
"while holding the guard" clause — the two statements cannot both stand.)

### F7R-11 — LOW — the `REMOVED` arm still clears `waitToken` when `blockedOn` has moved

First round's F7-16, unchanged at `Fiber.java:441-450`:

```java
      if (result == CancelResult.REMOVED) {
        if (blockedOn == block) {
          blockedOn = null;
        }
        waitToken = null;
        if (state == FiberState.BLOCKED) {
          state = FiberState.READY;
        }
      }
```

If a `cancel` implementation returns `REMOVED` having re-pointed `blockedOn`, the guard correctly
skips the `blockedOn` clear while `waitToken = null` and the `READY` transition run anyway,
leaving a fiber blocked on a blocker with a null token and state `READY`. Contrived today; the
fix is to move both writes inside the guard.

Confidence: CONFIRMED-BY-READING (measured on the equivalent code at `87d415b9` in the first
round).

### F7R-12 — LOW — two files outside the W0.7 allowlist, and `EXPECTED_CHECKS` now couples two modules

`Makefile` (F7R-6, drop it) and `tests/e2e/test_runtime.py` are outside the wave-plan allowlist
for W0.7 (`Fiber.java`, `Dispatcher.java`, `Abi.java`, `Info.java` plus a freeze document). The
`test_runtime.py` change is one line and is the deliberate update the assertion message asks for —
`EXPECTED_CHECKS = 55` → `123`, and I measured `SelfCheck` at exactly 123 ok lines
(`55 + 68 = 123`, the pre-existing 55 plus `RtsIfaceCheck`'s 68). No threshold was weakened: it is
an equality pin, raised to match new deliberate output, and no expected output, normalizer or
oracle was touched (INV-TEST-001 and INV-TEST-003 intact).

The residual is structural: by calling `RtsIfaceCheck.run()` from `SelfCheck`, every future
`RtsIfaceCheck` case forces an edit to a `tests/e2e/` file. W1.2–W1.8 will all add cases. Either
give `rts-iface-check` its own count assertion (W0.3-r3 already gives it a target) and leave
`SelfCheck` alone, or note in freeze §5 that `EXPECTED_CHECKS` is a shared pin every Wave-1 WP
must bump.

Confidence: FACT.

### F7R-13 — LOW — `git diff --check` flags the document that is about to be digest-pinned

```
docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md:7: trailing whitespace.
+**Status:** frozen for Wave 1 implementers (r2).
```

Two trailing spaces — a Markdown hard break, deliberate. It is the only `git diff --check` hit in
the branch. Worth thirty seconds now because the next action on this file is a `NORMATIVE_DOCS`
digest pin: whoever later strips the whitespace changes the digest and reds the gate.

Confidence: VERIFIED-BY-EXECUTION.

### F7R-14 — LOW — the READY line claims more than the tip delivers

`coord/REVIEW-QUEUE.md:111,129` say "notes: F7-1/3/4/5/6 CLOSED". F7-6 is not closed: two of its
three gates are red at this tip (F7-6b by W0.3-r3's absence, F7-6c pending the W0.1 pin), which is
the outcome the verdict asked for — recorded obligations — but not "CLOSED". A READY line is the
coordinator's input to sequencing; "F7-6 obligations recorded on W0.1 and W0.3-r3; two gates red
until they land" is the accurate line, and it is the line that would have told the coordinator not
to integrate this tip alone.

Confidence: FACT.

---

## Verdict items 1–9 as assigned

### 1. F7-3 and the F7-1 real plant — CLOSED, verified through the dispatcher

`ReEnter.java:14-15` now declares `refArgs=1` and the Javadoc states the register convention
normatively ("*normative register convention for every `Blocker` resume through this frame*")
instead of deferring to a non-existent slot on `Blocker`:

```java
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<re-enter>", 0, 1, 0, 0);
```

`RtsIfaceCheck.reEnterThroughDispatcherChecking()` resumes **through `Dispatcher.run`** with
`checking=true` and a paired negative, and both pass at the tip (lines 40–41 of the harness
output):

```
ok ReEnter: Dispatcher.run checking resumes r[0] to DONE
ok ReEnter: Dispatcher.run checking faults stale r[1]
```

The positive case pushes a `RETURN_POINT` continuation declaring `refArgs=1`, puts a `Con` in
`r[0]`, installs `ReEnter.frame()` in `next`, and reaches `Abi.DONE`; the negative leaves `r[1]`
dirty and must fault with "reference register 1". That is exactly the test the verdict asked for,
and it goes through the dispatcher, not around it.

F7-1's real plant is `dispatcherParkResumeAssert()`'s third block: it parks legally with
`ReEnter`, then overwrites `f.next` with `Info.block(this, 0, Abi.FUNCTION, "caller-wait", …)` —
**non-null code**, the shape the `762bbb93` plant missed — and must fault. It passes
("`ok dispatcher: checking faults wait FUNCTION left after park (RC-2)`"). `hasResumeNext` no
longer accepts `Abi.FUNCTION`, and `park` refuses a `FUNCTION` frame up front
("`ok park: refuses wait FUNCTION in f.next`"). VERIFIED-BY-EXECUTION.

### 2. F7-4 three-way outcome — CLOSED as to the three arms; two new defects in the same code (F7R-2, F7R-3)

`Dispatcher.applyCancelResult` is the three-way funnel, shared by `pollAsync` and
`AsyncHarness.tryDeliver`:

```java
      case REMOVED -> {
        if (!req.markDelivered()) { return f.fault("double delivery of " + req); }
        f.deliveringAsync = true;
        f.raised = req.exception;
        return Abi.RAISE;
      }
      case LOST -> {
        // Do not mark delivered; raise at the next safe point (WE-5).
        f.deferredAsync = req;
        return -1;
      }
      case NOT_INTERRUPTIBLE -> {
        // Leave the one-shot request pending; do not unwind.
        f.enqueueAsync(req);
        return -1;
      }
```

Each arm has a controlled-interleaving test driven through `Dispatcher.run`
(`cancelResultThreeWay()`, 21 of the 68 checks, park → `throwTo` → resume safe point):
`REMOVED` raises now, clears the wait and cancels once; `LOST` does not raise at the first safe
point, leaves `blockedOn` and `waitToken`, defers the request, raises at the **next** safe point
and does not cancel again (`cancels==1` across both); `NOT_INTERRUPTIBLE` returns `DONE` without
raising, leaves `blockedOn` set and `pendingAsyncCount()==1`, and does not consume the one-shot
request. All green. The WE-5 obligation is met in the sense that matters: the wait is never
undone, so no handed-off value is destroyed.

Residuals, both in this code: the deferred raise ignores the mask and corrupts
`Scheduler.throwTo`'s ack (F7R-2); the `NOT_INTERRUPTIBLE` re-queue rotates the documented FIFO
and re-cancels every safe point (F7R-3).

### 3. F7-5 message vocabulary — CLOSED; no Wave-1 WP needs to edit `Message.java` or `WaitEdge.java`

`Message` permits six variants and the shapes carry their obligations:
`MessageWakeup(target, token)`; `MessageThrowTo(target, sender, exception, maskAware)` with
null-rejecting constructors on all three references; `MessageHandOffComplete(target, token,
payloadSlot)`; `MessageBlackHoleWake(target, token)`; `MessageBlockedIndefinitely(target,
exception)` explicitly disclaiming detection ("*this freeze claims no blocked-indefinitely
behaviour from Java weak references (INV-HEAP-003)*"); `MessageShutdown(target)` with the
"apply or explicitly fail every undrained message" rule. `WaitEdge.Kind` gains `BLACK_HOLE` and
`THROWTO_SENDER` with WE-9 references. I enumerated what each downstream WP needs:

| WP | Needs | Present at this tip |
|---|---|---|
| W1.3 MVar | hand-off completion with a payload slot and an ABA token; reader-first wake; `MVAR` edge kind; `LOST` for the take/put race | `MessageHandOffComplete(target, token, payloadSlot)`, `MessageWakeup(target, token)`, `WaitEdge.Kind.MVAR`, `CancelResult.LOST` — yes |
| W1.6 throwTo | per-sender identity on the request; mask awareness; an ack back to a sender blocked on the target; shutdown settle | `MessageThrowTo(target, sender, exception, maskAware)`; the ack is `MessageWakeup` on the *sender* with the sender's own park token and `WaitEdge.Kind.THROWTO_SENDER`; `MessageShutdown` — yes, no new variant needed |
| W1.7 black holes | black-hole wake addressed by token for multi-waiter claim | `MessageBlackHoleWake(target, token)`, `WaitEdge.Kind.BLACK_HOLE` — yes |
| W1.4 STM / W1.5 timers, NIO | retry wake, timer fire, NIO readiness, close/shutdown | `MessageWakeup` + existing `STM_RETRY`/`TIMER`/`NIO` kinds, `MessageShutdown` — yes |

The one unstated convention: `payloadSlot` is documented as "typically a register index boxed as
`Integer`, or a wait-kind-specific slot object", which does not say whether the index names the
word lane or the reference lane. `ReEnter`'s `r[0]` is normative for the resume target, so W1.3
has a default, but two WPs could still choose differently. One sentence in freeze §2 would fix
it. The `permits` list being `sealed` and complete is the substantive win, and the pin blind spot
on the components is F7R-4.

### 4. park, token/ABA, the lock, the happens-before edge, the drain, DONE, shutdown

- **Links and transitions.** `park` calls `blocker.link(fiber, edge)`, then writes `blockedOn`,
  `waitToken` and `state = BLOCKED`, and returns the edge; `parkLinksAndTransitions()` asserts the
  link callback fired and the state moved. WE-1's four actions are all present. Not atomic and not
  guarded (F7R-10), and the three field writes are plain (non-volatile) — acceptable while every
  caller is required to hold `RtsLock.LOCK`, which is the stated contract.
- **State before BLOCK.** `park` refuses unless `Dispatcher.hasResumeNext(fiber.next)`, i.e.
  `ReEnter` or a compiler `RETURN_POINT` with non-null code, and the dispatcher's `BLOCK` arm
  re-checks it for any fiber with a `waitToken`. INV-STACK-003 is asserted at both ends.
- **Token and ABA.** The token is `WaitEdge` object identity, returned by `park` and stored in
  `waitToken`; `park` also checks `edge.waiter == fiber`. A fresh edge per wait makes identity
  unique per armed wait, so no monotonic counter is needed, and `MessageWakeup`/
  `MessageHandOffComplete`/`MessageBlackHoleWake` all carry it so the owner can reject a stale
  wake. This is coherent. The legacy `WaitEdge.cancelToken` long is documented dead for new paths.
  The gap is on the clearing side, not the binding side (F7R-7).
- **The single lock is named:** `RtsLock.LOCK`, a `public static final Object`, with the D2
  rationale in its Javadoc and in freeze §3.2.
- **A happens-before edge is named per cross-carrier write:** `RtsLock.java:13-18` and freeze
  §3.2 both state it — the foreign carrier writes result registers and the resume `Info` under
  `LOCK`, and the edge to the owner's read is either the unlock of `LOCK` after that write or the
  owner's acquisition of the `Message` published under the same lock. That is the primitive
  (monitor release/acquire), it matches WE-2, and the ownership table's `w`/`r`/`next` rows say
  "Foreign+lock" consistently. No `VarHandle` is introduced, which is right for a monitor-based
  first implementation; INV-RTS-004's "documented ordering" is satisfied at the document level.
  Unenforced at the code level (F7R-10).
- **Drain at named safe points:** `Capability.drainInbox()` — capability-addressed, with the
  `capId`-mismatch forwarding rule and "never under `RtsLock.LOCK`" in its contract — called from
  `Dispatcher.run` at three points: the top of `CONTINUE`, after `YIELD` (and after the
  `yieldToScheduler` early return, so a fiber returning the capability does not drain — correct),
  and the top of `BLOCK`. The zero-call-site problem is resolved. The call sites are not pinned by
  any test (F7R-5), and `Capability` has no inbox field yet, so W1.2 will edit `Capability.java`.
- **DONE:** the rules are in the message Javadocs (`MessageWakeup` "on a `DONE` target the owner
  refuses"; `MessageThrowTo` "the owner always releases the sender … and does not enqueue a DONE
  target") and `FiberState.DONE` exists. No production code sets `DONE`, and `park` refuses a
  non-`RUNNING` fiber, which covers "no park of DONE". "No ready of DONE" is unimplementable here
  because there is no owner apply — correctly deferred.
- **Shutdown:** `MessageShutdown` plus the "apply or explicitly fail every undrained message
  before the capability stops; dropping the inbox is not defined" rule. Shape only, as scoped.

### 5. F7-6 gate obligations

| Gate | At the tip | Owner |
|---|---|---|
| `tests/e2e/test_runtime.py` `EXPECTED_CHECKS` | **GREEN** — pinned at 123, `SelfCheck` measured at exactly 123 ok lines (`55 + 68 = 123`) | fixed here (F7R-12 notes the cross-module coupling) |
| `tests.foundation.test_java_test_classes_are_gated` | **RED** — `RtsIfaceCheck` ungated; the branch's Makefile hunk does not fix it; W0.3-r3's `rts-iface-check` does (verified) | W0.3-r3; obligation recorded, wording wrong (F7R-6) |
| `tests.foundation.test_normative_documents_frozen` | **RED** — the new `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` is unpinned | W0.1 / governor; request recorded, correctly not edited by this branch |

`tests/foundation/test_normative_documents_frozen.py` is untouched by the branch — correct; it is
on the denylist. The class name in W0.3-r3's recipe is `ghcjvm.rts.RtsIfaceCheck`, matching. The
Makefile hunk is one line plus a `##` comment change on the `rts-test` recipe; dropping it is safe
and avoids a conflict with W0.3-r3 (F7R-6).

### 6. Mechanical pin, Message classification, checks that cannot fail, FIFO, ownership table

- **Mechanical pin:** present (`IFACE_INVENTORY_PIN` + `inventoryFingerprint()`), covering nine
  types. Blind to record components and to `park`/`reEnter`/`drainInbox`/`target` — F7R-4, with a
  mutation showing a silent retype.
- **`Message` Fiber references classified:** yes, `Message.java:13-18` and freeze §3.6 —
  "*scheduler administrative root owned by the capability inbox … neither `ADMIN_ONLY` nor
  `RESOURCE_TO_WAITER`*", with the Goal 0012 row named as the follow-on and `REACHABILITY-AND-GC`
  correctly left untouched (it is normative and pinned). This is exactly what WE-3 asked for.
- **Checks that cannot fail:** four removed, two new ones added plus one over-named — F7R-9, F7R-5.
- **FIFO claim:** removed. The class Javadoc now says "*Single-threaded shape and dispatcher-path
  checks only — no concurrency or FIFO ordering property is evidenced here*"; `Message.java` and
  freeze §3.2/§5 say the same. The renamed check (`waker: postToOwner rejects target mismatch`)
  tests a real refusal. Honest and correct. (The separate, unrelated FIFO defect is F7R-3.)
- **Ownership table `blockedOn` writer:** fixed — both `blockedOn` and `waitToken` now read
  "**park / Owner cancel / Owner wake**", and §4 adds "Owner wake apply clears `blockedOn` /
  `waitToken` and sets `state=READY`". A `state` row was added, and a `deferredAsync` row. The
  same defect species recurs one level up, in the row they added: no writer returns a fiber to
  `RUNNING` (F7R-1).

### 7. Behaviour preservation and the bounded residual

All four pre-existing harnesses are unchanged files and green with identical counts at the tip
(measured): `SchedCheck` 150, `AsyncCheck` 110, `StmCheck` 199, `LitmusCheck` 12. `SelfCheck`'s
own 55 are unchanged; its total is 123 because it now calls `RtsIfaceCheck.run()`.

The residual is bounded and named. Production `Abi.BLOCK` producers are still
`MVar.java:55,83,95` and `Thunk.java:262`; `grep -rn "implements Blocker|implements Waker"
jvm/rts/src` finds none, and there is no production `Fiber.park` caller. `clearBlockForAsync`
keeps its legacy arms (`Thunk`, `TVar`, `NioWait.Registration`, `TimerService.Handle`, else
`Stm.cancel`), all returning `REMOVED` unconditionally, with a Javadoc that says they are retained
for pre-park producers and "must not grow new arms". Freeze §6 lists the migration as W1.2's
residual. Coexistence is safe for the harnesses as measured, and the interface does allow both
paths — with the one hazard in F7R-7: a fiber that uses both paths in turn faults in checking mode,
because no legacy wake clears `waitToken`. That is the duplicate-frame-adjacent hazard to name in
W1.2's task manifest.

### 8. Runs

| What | Result |
|---|---|
| `jvm/rts/src` compile, `javac --release 25 -Xlint:all -Werror` | rc=0, no output |
| `jvm/rts/test` compile, same flags | rc=0, no output |
| `ghcjvm.rts.RtsIfaceCheck` | rc=0 — 68 lines, 68 ok, 0 FAIL |
| `ghcjvm.rts.SelfCheck` | rc=0 — 123 lines, 123 ok, 0 FAIL |
| `ghcjvm.rts.SchedCheck` | rc=0 — 151 lines, 150 ok + `sched-cases 150`, 0 FAIL |
| `ghcjvm.rts.AsyncCheck` | rc=0 — 111 lines, 110 ok + `async-cases 110`, 0 FAIL |
| `ghcjvm.rts.StmCheck` | rc=0 — 200 lines, 199 ok + `stm-cases 199`, 0 FAIL |
| `ghcjvm.rts.LitmusCheck` | rc=0 — 12 lines, 12 ok, 0 FAIL |
| `nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v` | rc=1 — Ran 4, FAILED (failures=1): `RtsIfaceCheck` ungated |
| `…test_normative_documents_frozen` (worktree, `nix develop`) | rc=1 — Ran 4, FAILED (failures=1): freeze document unpinned |
| `…test_spdx_headers` (worktree, `nix develop`) | rc=0 — Ran 4, OK |
| `…test_document_arithmetic` (worktree, `nix develop`) | rc=0 — Ran 1, OK |
| `…test_no_test_hides_after_main` (worktree, `nix develop`) | rc=0 — Ran 1, OK |
| `tests.goal0005.test_order` | INCONCLUSIVE — 1 error from the export lacking a `.git` (needs `git ls-files`); trailers verified directly instead |

No run timed out. `make jvm`, `make check`, `make ready`, `make check-report` were not run
(preamble; and `make jvm` would write into the tree under review).

Mutation runs, in throwaway copies of the export only:

| Mutation | Effect |
|---|---|
| M1 `MessageHandOffComplete.payloadSlot`: `Object` → `int` | compiles clean; `RtsIfaceCheck` 68/68 green — the pin is blind (F7R-4) |
| M2 all three `drainAtSafePoint(f);` call sites deleted | compiles clean; all six harnesses green, including the drain check (F7R-5) |

Reviewer probes (one class, package `ghcjvm.rts`, in the scratchpad, compiled against the export;
never added to any repository): double park and the missing `RUNNING` writer; deferred-`LOST` mask
bypass with and without the harness; `WaitEdge` state after cancel; `NOT_INTERRUPTIBLE` queue
order and cancel count; `Scheduler.throwTo` ack accounting; `Thread.holdsLock` at `park`; a legacy
`BLOCK` after a park in checking mode. Outputs are quoted inline in F7R-1, F7R-2, F7R-3, F7R-7,
F7R-8 and F7R-10.

### 9. Metadata

Seven commits, each one concern, each compiling: `dc3a7127` + `110329c9` (the two recreated
commits), `aa63212b` (the first review as evidence), `f7fa85dd` (`ReEnter.refArgs`), `b5c677cf`
(message vocabulary + edge kinds), `96ff9707` (park protocol + `CancelResult` delivery),
`00e525e7` (`RtsIfaceCheck` + F7-6 obligations). Author **and** committer on all seven are exactly
`Moritz Angermann <moritz@zw3rk.com>`. All seven carry `Goal-0005-Category: none`. No
`Co-authored-by`, `cursoragent`, "generated by" or tool attribution anywhere in `git log -p`; the
only hits for `claude`/`gpt`/`anthropic`/`assistant` are inside the committed first review, which
quotes its own check names. No `MANIFEST.json` / `SHA256SUMS` touch. No `goals/`, `state/`,
`docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, threshold, allowlist or
`NORMATIVE_DOCS` touch. `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` is a normative root
but not a denylisted path, and the task confirms `docs/architecture` is acceptable for the freeze.

The committed first review is **byte-identical** to the scratch original —
sha256 `617ed537…b264e3` for both
`oracle/0000/evidence/2026-09-22-w0.7-independent-review/REVIEW.md` and
`scratchpad/wave0-reviews/W0.7-REVIEW.md`. The scratch file's mtime is 12:07:41 and the commit is
12:32:59, so the scratch original was not appended after the copy (the W0.3-r2 failure mode does
not recur). It does carry `/Users/angerman/…` worktree paths, which matches the established
convention — 834 files under `oracle/` already contain such paths.

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all 7 commits | PASS |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | PASS — only self-referential hits inside the committed review text |
| (b) no `MANIFEST.json` / `SHA256SUMS` / `goals/` / `state/` / `docs/adr/` / `docs/testing/*FREEZE*` / AC-STATUS / `oracle/*/expected` / threshold / allowlist / `NORMATIVE_DOCS` touch | PASS |
| (c) SPDX on every new `.java` | PASS — `test_spdx_headers` green (4 tests); all 17 new production files, the test, and the three new `.md` carry it |
| (c) SPDX comment on new `.md` | PASS — `<!-- SPDX-License-Identifier: Apache-2.0 -->` line 1 on all three |
| (d) every new Java test class run by a gate reachable from `check` | **FAIL** — `RtsIfaceCheck` ungated at this tip (F7R-6); closed by W0.3-r3, verified counter-factually; obligation recorded but mis-worded |
| (d) no test skips silently when a build product is missing | PASS — `test_runtime.py` asserts the class directories exist before running |
| (e) no test hooks in production classes | PASS — no `beforeX`/`duringX` in `jvm/rts/src` (only a Javadoc mention in `Waker`); no mutable static; `RtsLock.LOCK` is `static final`; `Capability.drainInbox` now has a production call site; `Fiber.state` / `deferredAsync` are written by production code |
| (e) case counts are distinct behaviours, not loop-padded | PASS with a note — 68 named checks from 14 case functions, no loops; two cannot fail and one is over-named (F7R-9) |
| (f) commits small, coherent, buildable, one concern each | PASS — 7 commits, each compiles `-Werror` clean |
| (g) `Goal-0005-Category:` trailer on every commit touching `jvm/rts` | PASS — `Goal-0005-Category: none` on all 7 |
| (h) no absolute machine paths or secrets in committed content beyond convention | PASS with a note — `/Users/angerman/…` appears only in the verbatim first review, per the verdict's instruction to copy it unchanged, and matches 834 existing files under `oracle/` |
| (i) stayed inside the W0.7 allowlist; did not do another WP's work | **PARTIAL** — owns `Fiber.java`, `Dispatcher.java`, `Info.java` (`Abi.java` untouched, correct) plus new `jvm/rts` files and its freeze document; additionally edits `Makefile` (W0.3's file, redundant with W0.3-r3, and ineffective — drop it) and `tests/e2e/test_runtime.py` (one deliberate count pin). No other WP's substantive work was done. |
| INV-TEST-001 / INV-TEST-002 / INV-TEST-003 | INV-TEST-001 and INV-TEST-003 intact — no oracle expectation, threshold, normalizer or acceptance criterion touched or weakened. INV-TEST-002: one lapse — the obligation record states a `check` reachability as fact that the gate refutes (F7R-6). |

---

## Goal 0023 acceptance criteria — effect of this freeze

| AC | Effect |
|---|---|
| 2. "*every cross-capability effect is a `postToOwner` message applied at a semantic safe point; no direct mutation of another capability's fiber wait state*" | **Set up.** `Waker` is the single funnel; the complete message vocabulary exists; the drain is capability-addressed with the forwarding rule and three named safe points. No implementor yet, by scope. The safe points are unpinned (F7R-5). |
| 3. "*One object lock guards all shared objects named in D2*" | **Now frozen** — `RtsLock.LOCK` with the D2 rationale and the WE-2 release/acquire edge stated. Not enforced at any call site (F7R-10). |
| 4. "*`Blocker.cancel` returns removed / lost / notInterruptible exactly once per armed edge (WE-5)*" | **Mostly met.** The three-way outcome is implemented and tested per arm. "Exactly once per armed edge" is still unrepresentable and now actively contradicted: the dispatcher re-cancels at every safe point while `NOT_INTERRUPTIBLE` (F7R-3). |
| 5. "*no fiber left blocked after its wake condition is satisfied; no double-ready; no ready-of-DONE*" | **Neutral to positive.** The table now permits the wake writer, and the `DONE` refusal rules are written into the message contracts. The `READY → RUNNING` gap (F7R-1) and the unsettled `WaitEdge` (F7R-8) are the two places a downstream WP must still choose. |
| WE-1 park | Four actions present (token, transition, link, return). Guard not enforced. |
| WE-9 edge kinds and token | `BLACK_HOLE` and `THROWTO_SENDER` added; the `long cancelToken` documented dead for new paths; the token is edge identity on `Fiber.waitToken`. Met. |
| WE-17 no production hooks | Met. |
| Prohibition: "*no single-threaded test as the sole evidence of a concurrency property*" | Met by disclaimer — no concurrency property is claimed anywhere in this WP, and both the harness and the document say so. Real concurrency evidence is W1.1's. |

---

## Downstream reliance — item by item

**W1.2 (ownership core) may rely on:**

- `Waker.postToOwner(fiber, message)` as the only cross-fiber funnel, and the six-variant sealed
  `Message` vocabulary — it will not have to add a variant for W1.3/W1.6/W1.7.
- `RtsLock.LOCK` as *the* lock identity, and the stated release/acquire edge (unlock of `LOCK`, or
  acquisition of the `Message` published under it). It owns making that enforceable.
- `Capability.drainInbox()` as the drain shape, with the `capId`-mismatch forwarding rule in the
  contract, and the three dispatcher safe points as the frozen call sites.
- `FiberState`'s four names and `Fiber.state` as the storage; `park`'s `RUNNING` precondition.
- `Fiber.park(fiber, blocker, edge)` performing link + token bind + transition, returning the edge.
- The 34-row-plus ownership table as the classification baseline, including the `state`,
  `waitToken` and `deferredAsync` rows.

**W1.2 must still supply (and should be told so in its manifest):**

- The `READY`/`BLOCKED → RUNNING` transition and its permitted writer — absent, and the table
  forbids it as frozen (F7R-1). Expect to amend the ownership table, which by then is
  digest-pinned.
- The `Capability` inbox field itself (`drainInbox` has no queue) and the apply/forward body.
- A single owner-side unpark that clears `blockedOn` + `waitToken` + `state` together; nothing in
  production clears `waitToken` today, and a fiber that mixes park and legacy waits faults in
  checking mode (F7R-7).
- Whether the `WaitEdge.State` machine is used at all for park waits (F7R-8).
- Lock-holding enforcement at `park` if D2's lock is to be load-bearing (F7R-10).

**W1.3 (MVar) may rely on:** `park` + `ReEnter` with `refArgs=1` and `r[0]` as the normative
resume register, verified through `Dispatcher.run` in checking mode; `Blocker.link`/`cancel`;
`CancelResult` with the `LOST` "do not undo the wait" semantics actually implemented;
`MessageHandOffComplete(target, token, payloadSlot)`; `MessageWakeup(target, token)`;
`WaitEdge.Kind.MVAR`. **Must not rely on:** the `payloadSlot` lane convention (unstated — agree it
with W1.2 or add the sentence); `park` being callable twice on one fiber (F7R-1); the pin catching
a change to `MessageHandOffComplete`'s components (F7R-4). Migration note that still holds from
the first round: `park` refuses a plain `Abi.FUNCTION` `Info`, so moving `MVar.take` to `park` is a
rewrite, not a wrapper, and a half-migrated producer (park + `ReEnter`, wake path still assuming
re-execution) would silently consume a stale `r[0]` — per-producer failing-first tests are the only
guard.

**W1.6 (throwTo, masks, async unwind) may now start:** `MessageThrowTo` has `sender` and
`maskAware`; the sender ack is `MessageWakeup` on the sender under
`WaitEdge.Kind.THROWTO_SENDER`; `MessageShutdown` settles undrained senders. **Must not rely on:**
the pending-async queue being FIFO (`NOT_INTERRUPTIBLE` rotates it — F7R-3); `Scheduler.throwTo`'s
ack being attributable to the right sender once any blocker returns `LOST` (F7R-2); the mask being
honoured on a deferred delivery (F7R-2); `Blocker.cancel` being called at most once per armed edge
(F7R-3); `Interruptibility` being consulted anywhere in production (it is not — the outcome comes
only from what `cancel` returns).

**W1.7 (black holes and AP_STACK) may now start:** `MessageBlackHoleWake(target, token)` and
`WaitEdge.Kind.BLACK_HOLE` exist, so `WaitEdge.java` and `Message.java` are no longer shared-write
files. **Must not rely on:** anything about `ApStack` claim or `noDuplicate#` — untouched here;
the `WaitEdge` state machine meaning anything for park waits (F7R-8). `Thunk.java:262` is still a
direct `Abi.BLOCK`, so black-hole waits are an unmigrated producer at this tip.

**W1.10 (State# and reference-lane emission, Goal 0024) may rely on:** `ResumePoint` /
`Info.reEnter()` / `ReEnter.frame()` as the option-A runtime resume descriptor;
`Dispatcher.hasResumeNext` accepting a **compiler** `Abi.RETURN_POINT` with non-null code, which is
the seam option B needs; `Abi` and `Abi.RTS_ABI` unchanged (`"ghc-jvm-rts-0.2-draft"`), so nothing
generated-code-visible moved and no `Loader.RTS_ALLOWLIST` entry is needed yet; freeze §6's
statement that emitting a direct `Fiber.park` call would require `Blocker`/`WaitEdge` allowlist
entries plus an `RTS_ABI` bump. **Must not rely on:** `refArgs` being forgiving — a compiler
`RETURN_POINT` must declare its own `refArgs` exactly, or checking mode faults (that is what
`ReEnter`'s own `refArgs=0` bug was), and `Fiber.park`'s signature is not in the inventory pin
(F7R-4).

**All Wave-1 WPs:** every new `RtsIfaceCheck` case changes `SelfCheck`'s ok-line count and so
forces an edit to `tests/e2e/test_runtime.py` (F7R-12). Decide that coupling now, once.

---

## Retracted / considered and dismissed

- I suspected the `LOST` arm still destroys a handed-off value (WE-5's 48-per-6000 arm). It does
  not: the wait is never undone, `markDelivered` is not called on the `LOST` path, and the request
  is re-raised at the next safe point. The value's continuation is unwound by the async exception,
  which is the correct Haskell semantics for an async exception arriving after a completed
  hand-off, not the cancel-anyway loss. Retracted.
- I suspected `AsyncHarness.deliverable`'s new early return was dead code, since both internal
  callers test `deferredAsync` first. It is not dead: `Scheduler.java:164` calls it, and that is
  how F7R-2(b) becomes reachable through production code. Retracted in favour of F7R-2.
- I considered whether raising `EXPECTED_CHECKS` from 55 to 123 is a weakened threshold
  (INV-TEST-003). It is not: the assertion is an equality whose failure message asks for a
  deliberate update, and the new value matches measured output exactly. Dismissed, with the
  coupling noted as F7R-12.
- I considered whether `MessageBlockedIndefinitely` claims blocked-indefinitely behaviour
  (INV-HEAP-003). It does not — the Javadoc disclaims detection explicitly and no detector exists.
  Dismissed, as in the first round.
- I considered whether the second freeze-named document (`docs/architecture/…FREEZE.md` beside
  W0.1's `docs/testing/GOAL-0023-FREEZE.md`) is out of allowlist. It is not; the wave plan
  authorises W0.7 to write "a freeze document". The first round's F7-14 naming suggestion is
  unaddressed and remains the coordinator's call; I do not restate it as a finding.
