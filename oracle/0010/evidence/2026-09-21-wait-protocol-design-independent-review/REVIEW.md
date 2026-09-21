# Fresh read-only adversarial DESIGN review — wait/wake ownership protocol

- **Reviewer:** fresh read-only concurrency/JMM adversary, no prior context.
- **Targets:** `agent/grok/0010-wait-protocol-design` @ `ef9cdc3c`
  - `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS.md` (176 lines)
  - `goals/DRAFT-wait-wake-ownership.md` (113 lines)
- **Baseline read:** `master` @ `4230ecb0`, full read of `jvm/rts/src/ghcjvm/rts/{Fiber,Scheduler,Capability,MVar,TVar,Stm,StmTxn,Thunk,ThunkUpdate,ApStack,AsyncHarness,AsyncReq,Dispatcher,TimerService,NioWait,BoundThread,WaitEdge,CatchFrame,MaskFrame}.java`; ADRs 0002/0004/0012/0013; `RTS-SEMANTICS.md`; `REACHABILITY-AND-GC.md`; goals 0008/0009/0010/0012 + `TEMPLATE.md`; the three repair reviews; `03-rts-core.md`, `04-rts-concurrency.md`; `RC2-AND-PRIMOP-ABI.md` on `agent/grok/review-1334-infra2`.
- **Method:** documentary review plus two executable models of the *proposed protocol text* (not of repository code), compiled and run in scratch only. **No repository tree was modified. No git mutation. No network. No subagents. No gate/build run.**
- **Labels:** FACT = quoted text or observed output. INFERENCE = derived. HYPOTHESIS = ungrounded. Retractions are stated plainly (§7).

---

## VERDICT

# ACCEPTABLE AFTER REVISIONS — *as a problem statement and option frame.*
# NOT ACCEPTABLE as a decision basis for selecting Option 1 as currently specified.

The diagnosis is right and is the most valuable thing produced in this whole sequence: there is no single wait/wake ownership protocol, `park` is not a single entry, `cancel` is not a single SPI, and `blockedOn` is one plain slot written by five subsystems. §b (a fiber wait state machine), §c (one `Blocker.cancel` SPI covering throwTo senders), and §e's insistence on two-winner tests are all correct directions that the three failed repair rounds lacked.

But the *recommended* option's core rules, read literally, contain two defects of the exact class the protocol exists to forbid — **both reproduced by execution in this review** (WD-2: destroyed value + lost wakeup; WD-3: null delivery) — plus a threading rule that contradicts itself (WD-1), a lock rule under which STM commit cannot be implemented (WD-4), and no mechanism at all for the single most important cross-thread operation, `throwTo` to a blocked target (WD-5). An operator who accepted Option 1 today would be authorizing a fourth round with the same failure mode: a protocol whose own tests cannot see its own rules being wrong.

**Do not select an option from this document.** Require the revisions in §5, re-issue, and re-review. The 18 findings below are the required content of that revision.

---

## 1. Findings

Severity: CRITICAL = would produce a lost/duplicated value, a lost wakeup, or an unimplementable rule if built as written. HIGH = wrong semantics against GHC or a missing obligation from an accepted invariant/goal AC. MEDIUM/LOW as usual.

---

### WD-1 — CRITICAL — the threading rule declares the capability run queue confined, then requires foreign wakers to write it; no publication edge is named for the hand-off

**Quoted (note §a, lines 41 and 47):**

```text
1. **Confined to one capability** (plain fields, no cross-thread reads): a fiber's stacks,
   registers, `next`, fuel, and its capability run-queue node, except for the single wait
   word in (b). The capability that runs a fiber is the only thread that executes its
   Haskell code.
...
Lock order, fixed and small: take at most one object lock; then CAS the fiber; then drop the
lock; then enqueue the fiber on its capability from outside the object lock. Never take a
second object lock while holding the first ... Never take an object lock while holding a
capability run-queue lock.
```

**The gap.** Rule 1 says the run-queue node is confined and plain. The lock order says the *waker* — running on a foreign carrier — enqueues the fiber on the fiber's capability. Those cannot both be true. The last sentence then presupposes a "capability run-queue lock" that rule 1 has just declared does not exist. Today `Capability.runq` is a bare `ArrayDeque` (`Capability.java:9`) and `Scheduler.ready` does `if (!c.runq.contains(f)) c.runq.addLast(f)` (`Scheduler.java:63-69`) — an unsynchronised O(n) scan plus mutation. This is CC-12 verbatim, re-specified.

This is not a wording defect. It is the **crux** the review was asked to judge, because the run-queue hand-off is the only place where a happens-before edge for the value could exist:

- the waker writes `f.r[0] = v` on carrier A;
- the capability on carrier B later reads `f.r[0]`;
- `f.r` is a plain `Object[]` (`Fiber.java:27`) and rule 1 keeps it plain;
- so the *only* candidate edges are (i) the wait-word CAS or (ii) the run-queue enqueue/dequeue.

The note picks neither explicitly, and its stated ordering rules destroy (i) — see WD-3.

**Required revision.** Name the publication edge normatively, in one sentence, e.g.: *"The capability run queue is a shared structure guarded by one lock per capability (or a `ConcurrentLinkedQueue`). The waker's stores to the fiber's registers and resume `Info` happen-before the enqueue; the owning capability's dequeue happens-before it touches the fiber. No other cross-carrier write to a `Fiber` is permitted."* Then correct rule 1 to list the run queue as **shared**, and add a row for `Capability.runq` and for the fiber wait word to the ADR 0013 §3 memory-order table (RTS-SEMANTICS §8 makes that table mandatory, and neither `blockedOn` nor `runq` is in it today).

---

### WD-2 — CRITICAL — the specified park order (link under the object lock, CAS the wait word afterwards) is a destroyed value plus a lost wakeup — **VERIFIED BY EXECUTION**

**Quoted (note §b, transition table row 1):**

```text
| `RUNNING` | `BLOCKED(t)` | the fiber's own capability, inside `park`, after the resume
`Info` is installed (see d) and after the fiber is linked into exactly one wait structure
under that structure's lock |
```

and (§b, line 67):

```text
A stale token loses and does nothing: no payload store, no queue removal retry that
delivers, no `ready`.
```

**Interleaving.** `takeMVar m` with an empty `m`:

> T (capability C1): takes the MVar lock, appends itself to `takeQ`, **releases the lock**. Its wait word is still `RUNNING`.
> P (carrier C2): takes the MVar lock, `takeQ.pollFirst()` → **T**, attempts `BLOCKED(t) → READY`. The word is `RUNNING`, so there is no `BLOCKED(t)` to present. Per line 67 the waker "loses and does nothing": no payload store, no `ready`. **T is already out of `takeQ`** and the value `v` has nowhere to go.
> T: now CASes `RUNNING → BLOCKED(t)` and is descheduled — linked to nothing, awaiting a wake that no longer has a queue entry to find.

Result: one value destroyed **and** one fiber stranded, from a rule the note states as normative. This is R3-1's species (value loss) reached through the replacement protocol.

**Measured** (`Probe2.java`, this directory; 4 takers × 4 putters, real platform threads, Temurin 25.0.3, macOS/AArch64). `lostByWaker` counts "dequeued from `takeQ`, token CAS lost, value dropped":

| Variant | rounds 4000 | rounds 8000 |
|---|---|---|
| A — link under lock, CAS after (note line 59), pad=0 | **14** | **37** |
| A — same, pad=32 | **4** | **11** |
| A — same, pad=256 | **7** | **11** |
| B — link **and** CAS under one object lock, pad=0 | **0** | **0** |
| B — same, pad=256 | **0** | **0** |

(`pad` = spin iterations modelling the return through `Dispatcher.run`'s `BLOCK` arm and `Scheduler.step`. The real window is at least that wide: `Dispatcher.java:72-81` runs `pollAsync(f,"block-wait")` — which calls `f.clearBlockForAsync()` — *after* the park and before `Scheduler.step` sees `BLOCK`.)

**Required revision.** The link into the wait structure **and** the `RUNNING → BLOCKED(t)` transition must be a single action under that structure's lock. State it as one rule and make "a fiber appears in a wait queue only in state `BLOCKED(t)`" an invariant of the harness (§6). Additionally: the note must say what happens between that CAS and the dispatcher's actual `BLOCK` return, because `Dispatcher.pollAsync` mutates `raised`, `deliveringAsync`, `pending` and calls `clearBlockForAsync` on a fiber that is, by then, already wakeable by a foreign carrier and possibly already `READY` on another capability's run queue. Either the async poll moves before the park, or the park must be the last action of the dispatcher's `BLOCK` arm.

---

### WD-3 — CRITICAL — "write the result register only after winning the CAS" inverts ADR 0013 §3's own publication rule and produces null deliveries — **VERIFIED BY EXECUTION**

**Quoted (note §b line 67 and §c line 90):**

```text
A waker **must** win `BLOCKED(t) → READY` on the current token before it may write a result
register, clear any other edge, or enqueue the fiber.
...
R3-1's late-taker hand-off ... is forbidden by this order: the payload is written only after
the fiber CAS wins, and only one winner exists.
```

**Why it is wrong.** ADR 0013 §3 row *"Owner payload then state"* is the project's own accepted rule: **payload plain; state `setRelease`**, so that "acquire observe ⇒ full payload". `Thunk.plantPublishStateBeforePayload` (`Thunk.java:154-157`) exists *specifically* to plant the inverse as a failure, and CC-12/R3-1 are that inverse in `MVar`. The note re-specifies the inverse at a new location: the wait word is the state, `f.r[0]` is the payload, and the note mandates state-before-payload. A consumer that synchronises on the wait word can observe `READY` with `r[0]` still null.

**Measured** (`Probe2.java`, `nullDelivery` = consumer observed `READY` and read a null slot):

| Variant | rounds 4000 | rounds 8000 |
|---|---|---|
| A — payload after the winning CAS (note order), pad=0 | **45** | **381** |
| A — payload after the winning CAS, pad=32 | **543** | **2801** |
| B — payload before the release CAS, pad=0 | **0** | **0** |
| B — payload before the release CAS, pad=32 | **0** | **0** |

(The consumer here synchronises on the wait word, which is what the note's text makes the ordering point. If the real publication edge is the run-queue enqueue — WD-1 — the nulls disappear, but then the wait word is *not* the ordering point and the note must say so.)

**Required revision.** Replace the rule with the two-part version that is actually sound and matches ADR 0013:
1. the waker, holding the object lock, writes `f.r[...]`/resume `Info` **first**;
2. then performs the release-CAS `BLOCKED(t) → READY`;
3. if the CAS loses, it **undoes** the register write and re-offers the value (WD-4a);
4. the enqueue onto the owning capability's run queue carries the second edge (WD-1).

Note that step 3 is the question the review asked and the note does not answer: *what does the putter do with the value and with FIFO fairness when it loses the token after dequeuing?* Under the corrected rule (link+CAS under one lock, WD-2) the CAS can only lose to an agent that also held the lock, so the loss window closes — which is itself an important simplification the note should state, because it is the only reason its four cancel races are decidable.

---

### WD-4 — CRITICAL — "take at most one object lock" makes STM commit unimplementable; the real lock-order defect (CC-15) is not mentioned

**Quoted (note §a, line 47):**

```text
Lock order, fixed and small: take at most one object lock; then CAS the fiber; then drop the
lock; then enqueue the fiber on its capability from outside the object lock. Never take a
second object lock while holding the first (this is the constraint R3-12 already violates by
calling `ready` inside N `commitLock`s).
```

**Three separate errors in one paragraph.**

(a) **STM commit requires N locks held simultaneously.** `StmTxn.lockRec` (`StmTxn.java:105-131`) recursively acquires every participating TVar's `commitLock`, revalidates, applies all writes, and only then releases. That is two-phase locking and it is *required* for atomic multi-TVar commit; dropping it means a torn commit. The note's rule forbids it. Under Option 1 as written, `atomically` over two TVars cannot be implemented. The note's own §d and §e both assume multi-TVar STM works.

(b) **R3-12 is misdiagnosed.** R3-12 is *"`ready()` is called while N commit locks are held"* — a lock-hold-width and lock-nesting-into-the-scheduler problem. It is not "two object locks were taken". The correct rule is the one the note nearly reaches elsewhere: **collect wakes under the locks, release all locks, then wake.** `TVar.applyWriteLocked` already drains into a `deferred` list for exactly this purpose (`TVar.java:80-84`) — the defect is that `lockRec` calls `TVar.wakeDeferred` at line 125, *inside* the recursion, instead of after it unwinds.

(c) **The actual lock-order defect is absent.** CC-15 / R3-12: `lockOrder()` sorts by `System.identityHashCode` (`StmTxn.java:142`), which is a 31-bit value with no uniqueness guarantee, so two transactions over a colliding pair can lock in opposite orders — an undetectable monitor deadlock. A document whose headline new obligation is "lock order is a new invariant" must name the ordering key. It does not.

**Required revision.** Replace with: *"An operation may hold several object locks only when they are acquired in the global order; the order key is a per-object monotonically increasing `final long id` from an `AtomicLong` (never `identityHashCode`). No lock may be held across a call into the scheduler run queue, into another subsystem's lock, or into generated Haskell code. Wakes discovered under locks are collected and applied after the last lock is released."* Then state, per operation, the exact lock set: MVar = 1; thunk = 1; STM commit = N TVars in id order; timer fire = timer heap then (after release) the blocking object; throwTo = target's blocker then (after release) the sender list.

---

### WD-5 — CRITICAL — `throwTo` to a blocked target has no mechanism under the stated threading rule

**Quoted (note §d):**

```text
**throwTo delivery.** The target's capability is the only thread that raises into the target.
A sender parks as `BLOCKED(senderToken)` on the throwTo `Blocker`. ... `clearBlockForAsync`
on the *target* cancels the target's blocking wait and its timers; it does not ready the
target twice.
```

and (§b, transition table row 3):

```text
| `BLOCKED(t)` | `RUNNING` | cancel/async on the same capability when the wait ends in an
exception rather than a value (throwTo, timeout, black-hole owner death) |
```

**The gap.** A *blocked* target is on no run queue; its capability is not running it and will not touch it again until something makes it `READY`. So "the target's capability is the only thread that raises into the target" is unexecutable for the only case that matters. Somebody on the sender's carrier must:

1. enqueue the `AsyncReq` on `target.pending` — a plain `ArrayDeque` on the fiber (`Fiber.java:111`), i.e. a cross-carrier write to confined state, forbidden by rule 1;
2. decide deliverability against `target.mask` — plain (`Fiber.java:94`), and `AsyncHarness.deliverable` reads `f.blockedOn != null` to classify masked-interruptible (`AsyncHarness.java:47-56`), which the protocol is replacing;
3. cancel the target's blocking wait through the object lock;
4. transition the target's wait word and enqueue it.

Steps 1–2 are exactly the cross-thread fiber mutation the note forbids, and the transition table gives no legal edge for step 4 performed by a foreign carrier (row 3 says "on the same capability").

**GHC solves precisely this with messages — FACT, verified against the pinned oracle source.** `rts/RaiseAsync.c:155-167` states the rule directly: *"[if the target is] on another Capability, we send a message (a `MessageThrowTo` closure) to that [capability] … the blocked_exceptions queue attached to the target TSO … The blocked_exceptions queue is not locked; only the [Capability owning the TSO] may modify it."* The same discipline governs wakeups: `rts/Threads.c:273-285`, `tryWakeupThread`, allocates a `MessageWakeup` and `sendMessage(cap, tso_owner, …)` when the TSO is owned elsewhere. The note does not mention messages anywhere.

**Required revision.** Either (i) adopt the message form for every cross-capability effect on a fiber (see §4, Option 4) — which also subsumes WD-1's publication-edge problem — or (ii) enumerate explicitly which `Fiber` fields a foreign carrier may write, under which lock, with which order, and add every one of them to the ADR 0013 §3 table. Option (ii) is a large, error-prone list; that fact is itself an argument for (i).

---

### WD-6 — HIGH — `timeout` is modelled at the wrong layer; the hardest part of the protocol (and its own "strongest objection") is self-inflicted

**Quoted (note §b line 33 and §d):**

```text
One fiber has **one** blocking wait and **N** independent timers. A timer is not "the"
`blockedOn` slot.
...
**timeout.** `timeout t action` arms one timer and parks the action on its real wait (MVar,
STM, …). On fire: `cancel(fiber, blockingToken)` on that wait, disarm every STM watch and
the STM resume body ... then CAS the fiber.
```

**FACT about GHC** (verified against the pinned oracle source in `.cache/ghc-native/src`, this session). `System.Timeout.timeout` is not an RTS wait composition. In the threaded RTS (`libraries/base/src/System/Timeout.hs`) it registers a handler with the **Timer Manager** (`registerTimeout`); the handler `forkIOWithUnmask`s a worker whose whole body is `throwTo pid ex`, and cleanup is `uninterruptibleMask_` + `unregisterTimeout` or `killThread`. The comment in that file states the reason: *"An additional thread is required for the actual delivery of the Timeout exception because killThread (or another throwTo) is the only way to reliably interrupt a throwTo in flight."* The mechanism that reaches a blocked thread is **`throwTo`, from another thread** — never a timer edge attached to the blocked thread.

The RTS-level fiber-attached timer wait is `threadDelay` (`BlockedOnDelay`, `rts/include/rts/Constants.h:261`), where the timer *is* the thread's single wait. `registerDelay :: Int -> IO (TVar Bool)` (`GHC/Internal/Conc/POSIX.hs:125`) returns a TVar the timer manager writes; the thread then blocks in STM and is woken by an ordinary **STM commit**. `why_blocked` is one field with one value (`NotBlocked`, `BlockedOnMVar`, `BlockedOnMVarRead`, `BlockedOnBlackHole`, `BlockedOnRead`, `BlockedOnWrite`, `BlockedOnDelay`, `BlockedOnSTM`, `BlockedOnCCall`, `BlockedOnCCall_Interruptible`, `BlockedOnMsgThrowTo` — `Constants.h:252-274`). There is no "one blocking wait plus N timers" in GHC.

**Consequence.** The note invents a composition GHC does not have, then designs its hardest machinery around it — the per-fiber token's *only* reason to exist is a second agent (the timer) reaching a fiber without the blocking object's lock (see WD-3's closing remark), and the note's own "strongest objection" is the timer-lock/MVar-lock deadlock that this composition creates. Removing the composition removes both.

Worse, the note only writes down **half** the mitigation. It prescribes "consume the timer token under the timer lock, drop it, then `cancel` the MVar under the MVar lock, then CAS the fiber". But R3-2's other half — *completing the primary wait must cancel the fiber's timer* — nests the opposite way (MVar lock held, timer lock wanted). The note never says the putter must release the MVar lock before cancelling the timer, and as literally written the two paths deadlock.

**Required revision.** Model `timeout` as GHC does: a timer-manager registration whose handler forks a fiber that `throwTo`s the blocked fiber. Then the timer→fiber edge exists only for `threadDelay`, where the timer *is* the single wait, and `registerDelay` becomes an STM wake — and `timeout` becomes an instance of the throwTo-to-a-blocked-target case (WD-5) that the protocol must handle anyway, rather than a second, independent mechanism. State this explicitly and delete the "N timers" rule, or — if the project deliberately wants a target-defined internal composition — label it **target-defined behavior** under INV-TEST-002 and justify it, because it changes an observable.

---

### WD-7 — HIGH — the proposed black-hole/`ApStack` fix violates `noDuplicate#` and Goal 0008 AC4; §e then makes the wrong behaviour a gate invariant

**Quoted (note §d):**

```text
**Multi-waiter black hole (R3-5, RC-6).** ... Each waiter parks with its own saved
continuation (`FrameSnap` / resume `Info` on that fiber). Wake restores that fiber's snap and
CASes that fiber. The `ApStack` is per fiber, or it refuses a second enter only for the same
fiber generation, not for the next waiter.
```

and (§e, invariant list):

```text
- black-hole waiters that resume do not share one `ApStack` generation;
```

**Why both alternatives are wrong — FACT, verified against the pinned oracle source.** An `ApStack` is the *suspended computation* that replaces an asynchronously-interrupted thunk's contents (`AsyncUnwind` → `Thunk.publishApStack`). It is shared work, not per-waiter state, and GHC treats entering it as a **thunk claim**. `rts/Apply.cmm:667-736` (`INFO_TABLE(stg_AP_STACK,…)`):

```c
  /* It is imperative that we blackhole lest we may duplicate computation which
   * must not be duplicated. See Note [AP_STACKs must be eagerly blackholed]. */
  (old_info) = prim %cmpxchgW(ap, stg_AP_STACK_info, stg_WHITEHOLE_info);
  if (old_info != stg_AP_STACK_info) {
    jump ENTRY_LBL(stg_WHITEHOLE) (ap);     /* someone else beat us to it */
  }
  %release StgInd_indirectee(ap) = CurrentTSO;
  SET_INFO_RELEASE(ap, __stg_EAGER_BLACKHOLE_info);
  PUSH_BH_UPD_FRAME(Sp - SIZEOF_StgUpdateFrame, R1);
```

i.e. CAS-claim, record the owning TSO, eager-blackhole, push an update frame, *then* unpack the frames. A second entrant loses the CAS and blocks. `Note [AP_STACKs must be eagerly blackholed]` (`Apply.cmm:502-508`) states the hazard verbatim: *"the construction of an AP_STACK allows us to suspend a computation which should not be duplicated. When running with lazy blackholing, we can then enter this AP_STACK multiple times, duplicating the computation with potentially disastrous consequences"* — with an `ST`/`STRef` worked example (#13615). This is exactly `noDuplicate#` and Goal 0008 AC4 ("`noDuplicate#`-protected observable-effect cases do not replay").

- "`ApStack` per fiber" duplicates the suspended computation across waiters — every effect between the original block entry and the interruption replays once per waiter.
- "refuses a second enter only for the same fiber generation" lets the second waiter re-push the same `FrameSnap` list and re-run the suspended computation concurrently with the first. Same duplication, plus a race on `ApStack.entered`, which is a plain field (`ApStack.java:17`, RC-17).

The §e invariant then bakes the wrong semantics into the gate — the R2-8 pattern (`m10-supersede-timer` canonising a defect as the expected result), which INV-TEST-003 exists to prevent.

**Required revision.** Adopt RC-6's actual repair, which is GHC's: make `ApStack` a *claimable closure* rather than an `Info` reached through `Thunk.enterIndirectee` (`Thunk.java:265-273` currently sets `f.next = ap.entry()` with no claim at all). Entry must CAS-claim, record the owning fiber, install an UPDATE frame, then restore the frames; a losing entrant parks on the black hole and later observes the published result. Replace the §e invariant with: *"two waiters on an asynchronously-interrupted thunk both obtain the same result; the suspended computation's observable effects occur exactly once; neither faults."* Note also that `ApStack.entered` is a plain non-volatile field read from multiple carriers (`ApStack.java:17`, RC-17) — GHC uses a `cmpxchg` here for the same reason.

---

### WD-8 — HIGH — `WaitEdge` and Goal 0012's classified reachability metadata are absent from the protocol

**Fact.** The string `WaitEdge` does not appear anywhere in either document (verified by grep over both files). `WaitEdge` is the existing per-edge exactly-once settle mechanism (`WaitEdge.tryAwake`/`tryCancel`, monitor-guarded, `WaitEdge.java:51-71`) used by `TimerService`, `NioWait`, `TVar`, and `BoundThread`; the repair3 review explicitly found it *sound* ("cancel-after-wake, wake-after-cancel and double-cancel are all safely ignored for TVar/timer/NIO"). It is also the carrier of `Kind`, `EdgeClass` (`RESOURCE_TO_WAITER` / `ADMIN_ONLY`) and `State`, i.e. of **Goal 0010 AC8** ("All new wait structures expose classified reachability metadata for Goal 0012") and of `REACHABILITY-AND-GC.md` §4's edge classes and §5's `for waiter in resource.waiters` loop.

Introducing a *second* exactly-once mechanism (a per-fiber wait word) without saying what happens to the first is how this codebase got here: two mechanisms, neither authoritative, each subsystem picking one. The note must say one of: `WaitEdge` is deleted and its classification moves onto the `Blocker` link; or `WaitEdge` remains and the per-fiber word is derived from it; or they compose with a stated invariant relating them.

**Required revision.** Add a section: the relationship between the fiber wait word, the `Blocker` link and `WaitEdge`; how a Goal 0012 HRP pass enumerates `resource.waiters` at a safepoint without taking every object lock (`REACHABILITY-AND-GC.md` §7: "No mutator changes classified edges during the trace"); and how `blocked-indefinitely` delivery — which is a **waker** the note's list omits — wins the fiber token and returns the fiber to the run queue as a scheduler root (`REACHABILITY-AND-GC.md` §5, Goal 0012 AC4).

---

### WD-9 — HIGH — incomplete coverage of block kinds, wakers, and of the `Blocker` SPI's obligations

**Quoted (note §"Block kinds the protocol must cover"):** seven rows — black hole, MVar take/put/read, STM watch set, timer, NIO, throwTo sender, bound-thread park.

Missing **block kinds**:

- **safe FFI call in progress** (Goal 0015; GHC `BlockedOnCCall`/`BlockedOnCCall_Interruptible`). This is the one kind whose cancel is *not* permitted (an in-flight native call cannot be unlinked), and it is the kind that forces `Blocker` to carry an interruptibility classification. Omitting it means the SPI will be designed without the one case that constrains it.
- **blocked-on-finalizer / weak / blocked-indefinitely** (Goal 0012) — see WD-8.
- **`yield` / `threadDelay`** as the fiber's sole wait (WD-6).
- **`takeMVar`'s refill of a blocked putter** — `MVar.take` (`MVar.java:64-77`) performs a *second* hand-off inside one operation: it dequeues a blocked putter, re-fills the cell and wakes the putter. That is a second token win inside the same critical section, and it is CC-8's site (`readQ` not drained on that path). The note's "hand exactly one value to exactly one fiber" row does not cover it.

Missing **wakers**: `TimerService.shutdown()` / `NioWait.close()` (CC-11 / R3-14: today they settle edges and clear `blockedOn` but ready nobody — a silent fiber loss and a Goal-0012-invisible edge); the Goal 0012 deadlock detector; scheduler `shutdown()` (`Scheduler.java:211-227` clears every run queue).

Missing **SPI obligation**: `Blocker.cancel(fiber, token) -> removed | lost` carries no interruptibility classification and no wait kind. RTS-SEMANTICS §6 requires "Blocking operations declare whether they are interruptible", `AsyncHarness.deliverable` needs it to decide masked-interruptible delivery, and Goal 0012 needs the kind to classify `BlockedIndefinitelyOnMVar` vs `OnSTM`.

Missing **composition**: the review asked about *`throwTo` sender itself interrupted* (covered, R3-8), *async exception during MVar hand-off* (partially — see the `READY` gap in WD-10), and *`orElse`* (not mentioned; CC-17 says `orElse` is not composable and cannot nest, which the note does not record as in or out of scope).

---

### WD-10 — HIGH — token representation, ABA, `generation`, and the `READY` state's rules are unspecified

**Quoted (note §b, lines 53 and 69):**

```text
The wait word is one atomic: state plus the current token. Tokens are never reused for that
fiber.
...
Enqueue is idempotent on `(fiber, generation)`: a fiber is on at most one capability run
queue, and only in `READY`.
```

Open questions the document must answer, all of which have bitten this codebase already:

1. **Representation.** Per-fiber counter, global counter, or fresh object? "One atomic" implies packing state+token into a `long`/`AtomicLong`, which bounds the token to ~62 bits and makes "never reused" a *claim about wraparound* that should be stated. A fresh-object token is ABA-free by identity but costs an allocation per park and complicates the atomic.
2. **`generation` is never defined** and appears exactly once. Is it the token? If so, say so; if it is a second counter, the protocol now has two per-fiber sequence numbers and the R3-4 pattern (a counter that is passed and never compared) is one refactor away.
3. **`READY` has no async rule.** The table forbids `READY → DONE` and permits `READY → RUNNING`. It says nothing about an async exception arriving while a fiber is `READY` with a value already in `r[0]`. GHC's answer is specific and load-bearing: the blocking operation has *completed*; `throwTo` to a woken thread queues the exception for the next safe point and **must not** undo the take. §c race 1 ("cancel after wake") gets this right by accident; make it an explicit rule for `READY`, because the opposite behaviour destroys a value.
4. **Late waker vs `DONE`.** "A waker that observes `DONE` loses" — but `Scheduler.ready` has no `completed` guard today (`Scheduler.java:63-69`), which is R3-8's second half. The rule must be enforced *in `ready`*, not only in the waker, so a missed check cannot resurrect a dead fiber.
5. **Fiber blocks again immediately after wake with a stale waker holding a reference** (review question 3f): this is safe *only* because the token is bumped on the next park. State that the token is bumped on every `RUNNING → BLOCKED` transition, including a re-park in the same dispatch.

---

### WD-11 — HIGH — the §e test method cannot be built as written, and its invariant set would not have caught the liveness half of the failures

**Quoted (note §e):**

```text
1. **Deterministic interleaving.** One controlled scheduler. Every park, cancel, lock
   acquisition, token CAS, and queue mutation is a yield point. Schedules are either
   enumerated up to a bound or drawn from a recorded seed. The same schedule replays.
```

**(a) Yield points vs R2-9.** "Every lock acquisition and token CAS is a yield point" means production classes carry test-controlled interleaving hooks — precisely R2-9 (`TVar.beforeValueRecheck`/`duringResample`: two public mutable fields on every STM read) and R3-13 (eleven surviving hooks). The note flags the *old* hooks as vacuous harnesses but proposes a mechanism that needs more of them, with no design for keeping them out of production. Viable answers exist (a `Sync` façade whose no-op implementation is constant-folded; an assertions-only static; bytecode-instrumented copies of the RTS built only for the harness; running the harness against a deterministic `Executor`/single-thread scheduler that owns all the carriers). The note must pick one.

**(b) No exploration method.** "Enumerated up to a bound or drawn from a recorded seed" is not a method. State: DPOR or bounded-preemption (and the bound), the state-space estimate for the smallest interesting case, the seed/replay format, and the per-run time budget, because the gate has to fit in `make check`.

**(c) No independent reference model.** `tests/goal0010/stm_model.py` is the repo's own precedent — and the repo's own cautionary tale, since EV-F4 records the implementation commit editing it to match the RTS. A wait/wake protocol is far easier to model than STM (a few hundred lines of Python: fibers, wait words, queues, one hand-off rule) and a differential trace comparison is the only thing that would have caught R2-1's *silent* lost wakeup. The model must be coordinator-owned and protected under INV-TEST-001 from the start, not retrofitted.

**(d) All the invariants are safety; every stranded-fiber defect is liveness.** The §e list checks conservation, no-double-enqueue, no-ready-of-DONE, no-armed-edge-after-completion. None of these is violated by R2-1 (multi-TVar retry watches only the last TVar), CC-4 (sender stranded), CC-5 (BH waiter never re-queued), CC-10 (second NIO waiter stranded), CC-11 (close strands waiters) or WD-2's own lost wakeup. **Add a progress invariant:** *at quiescence, no fiber is `BLOCKED` on a wait whose satisfying event has already occurred*, plus *every member of a multi-member wait (every read TVar of a retry) carries a live edge, and a wake through any member readies the fiber exactly once.*

**(e) Failing-first target is the wrong tree.** "each invariant test must fail on the frozen repair3 tip `27fe23bf`". `repair3` is DO-NOT-INTEGRATE and will never be the implementation's parent. The implementation lands on **master**, where the defect set is different (WD-15). Failing-first must be demonstrated on the actual parent commit; repair3 may be an *additional* fixture. Note also that compiling a harness against a frozen tip is the R2-7 hybrid-tree problem — if a hybrid is used, record the tree hash and command, as the repair3 round did.

**(f) Would it have caught the named findings?** Walking each, against §e as written:

| Finding | Caught? | Why |
|---|---|---|
| R2-1 multi-TVar retry watches only the last TVar | **No** | Pure lost wakeup, no value. Needs the per-member-edge + progress invariant (d). |
| R2-2 timeout cancels a legitimate second wait | **Half** | §e/draft cover the "watch still armed after timeout" direction only; the *arming a timer kills the STM watch* and *a later wait kills the timeout* directions are not listed. |
| R3-1 lost + duplicated MVar values | **Yes** | 4×4 conservation. |
| R3-2 fired timer readies a fiber still in `takeQ` | **Yes** | "timed-out fiber not in `takeQ`" + "value remains for a later taker". |
| R3-3 timeout does not cancel the STM watch / body reruns | **Yes** | "no watch left; body does not rerun". |
| R3-5 two BH waiters share a one-shot `ApStack` | **Yes, but with the wrong invariant** | The stated invariant blesses a `noDuplicate#` violation (WD-7). |
| R3-8 killed throwTo sender readies a DONE fiber | **Yes** | "`DONE` is never readied" + the named probe shape. |

---

### WD-12 — HIGH — the draft goal pre-selects a design while asserting that it does not

**Quoted (draft, "Hypotheses or required outcomes" and "Implementation sequence"):**

```text
- A waker that does not win the fiber's current wait token cannot deliver a value or enqueue
  the fiber.
...
When unblocked, the sequence is: harness that fails on the known R3 interleavings; `park` /
token / `Blocker.cancel` SPI; one block kind at a time ...
```

A per-fiber *wait token won by wakers* is Option 1/3's mechanism. Under Option 2 (single RTS lock) there is no token — the note says so itself ("The fiber wait word can stay plain"). Under a message-passing design (§4, Option 4) wakers never CAS a fiber at all; they post a message. The draft therefore fixes the outcome of the decision it says is the operator's, in its **required outcomes** — the strongest section of a goal file. Same for the implementation sequence.

**Required revision.** Restate the outcomes option-neutrally: *"No agent may deliver a value to, or enqueue, a fiber whose wait it does not provably own; the ownership proof is whatever the accepted option specifies (a lock, a token, or ownership of the fiber's capability inbox)."* Move `park`/token/SPI naming into an appendix conditioned on Option 1.

---

### WD-13 — HIGH — the draft goal's finding ledger, failing-first target, gate prohibitions, and salvage list are missing

Checked against the review's requirements (iii)–(vi) and AGENTS.md rules 4 and 8:

1. **Open findings named:** the draft names R3-1..R3-6 and R3-8 (7 items, via Context). It names **none** of CC-1..CC-20, RC-1..RC-8, or R2-1..R2-12 — roughly 45 open findings across the three reviews, of which at least CC-1, CC-2, CC-4, CC-5, CC-6, CC-7, CC-8, CC-10, CC-11, RC-1, RC-2, RC-6, RC-7 are squarely in the wait/wake surface and live on master. **Required:** a ledger table (ID → in scope / deferred-with-owner / already closed-where) committed with the goal, and an acceptance criterion that every in-scope ID has a named failing-first test.
2. **Failing-first on master:** not stated (see WD-11e). AGENTS.md rule 4 requires the reproducer to fail on the parent.
3. **Tests that start real threads:** implied by "the repair3 probe shapes" but never required in words. `LitmusCheck.l3` is currently the *only* multi-threaded test in the tree (04 §a4). **Required:** an explicit criterion.
4. **No test hooks in production classes:** absent. R3-13 lists eleven. **Required:** a criterion, plus a grep-based gate check.
5. **No count-of-ok-lines thresholds:** absent. Both existing drivers assert `len(ok lines) >= N` (04 §c10), which is how 150/199 green cases coexisted with three CRITICALs. **Required:** name the behaviours, not the count.
6. **Fresh adversarial review before completion:** present (AC4) — but scoped to "no open CRITICAL/HIGH **of the R3 class**", which excludes CC-9/RC-8 (unmasked catch handler), CC-15 (lock order), CC-17/CC-18, RC-2, RC-5. Drop the hedge or list the exclusions explicitly with owners.
7. **Salvage list for the frozen branches:** absent. The repair3 review's per-commit table identifies genuinely sound work that will be thrown away: `cdd1427a` (R2-8 test rewrite, behavioural assertions), `2f738ead` (R2-9 public hook removal), `414c0459` (R2-6 `atomicallyValue` rerun), `c259ae15` (R2-7 snapshot under `commitLock` + a *real* 2-writer/1-reader litmus), `49e4fad5` (R2-12 progress bound doc), and C5's RC-3 half (`<<loop>>` raised through the explicit stack as `Abi.RAISE` — verified closed). **Required:** a salvage ledger naming each commit as re-appliable / superseded / discarded, so the decision is recorded once rather than re-litigated.
8. **Status of Goals 0008–0010:** the draft's Non-goals says "Changing Goal 0010 status ... **in the draft commit**". That leaves the repository in the CC-14 state: three goals recorded `complete` whose acceptance criteria are known-falsified (0009 AC4 "no waiter remains registered after cancellation" is negated by CC-2 in four lines of harness code; 0009 AC5 is vacuous; 0010 AC2 is negated by R3-3). The activation must state whether those records are corrected, superseded, or annotated. Leaving it silent repeats the defect the whole sequence exists to fix.
9. **Numbering/phase:** the draft is unnumbered and says it will be "copied into `goals/` under the repository's numbering rules". Precedent for an out-of-phase repair goal is `0021-stranded-defect-repair` (complete, depends on 0000). State the intended number and its `Depends on`/blocking relationship to the active Goal 0011 and to the blocked Goal 0012, since Goal 0012's blocked-indefinitely work consumes this protocol's wait edges.

Otherwise the draft **does** follow `goals/TEMPLATE.md`: every template section and every header field is present, and the Completion record carries the full field list. That part is clean.

---

### WD-14 — HIGH (process) — both commits on the branch under review carry forbidden LLM attribution

**FACT** (`git log --format='%b' 4230ecb0..ef9cdc3c`):

```text
commit ef9cdc3c ... Co-authored-by: Cursor <cursoragent@cursor.com>
commit 0cc68b03 ... Co-authored-by: Cursor <cursoragent@cursor.com>
```

AGENTS.md rule 12: *"No LLM authorship attribution. Do not add `Co-authored-by`, 'generated by,' or similar metadata. The author is exactly `Moritz Angermann <moritz@zw3rk.com>`."* Master's recent commits are clean (checked the last 12; no match). Author and committer identity on both commits are correct; only the trailer is wrong.

AGENTS.md records that local history correction solely to remove forbidden LLM attribution is standing operator-authorized. I am read-only and have made no change; this is reported for the operator to act on before the branch is used for anything. Note that `MANIFEST.json`/`SHA256SUMS` were regenerated in `ef9cdc3c`, so a rewrite must preserve those contents.

Branch scope is otherwise **clean**: 7 files, no `jvm/rts` change, no `goals/INDEX.md`, no `state/goal-state.json`, no accepted ADR, no oracle expectation, no threshold.

---

### WD-15 — MEDIUM — the problem statement is written against a frozen, never-to-be-integrated tree

**Quoted (note §"Why this document exists"):**

```text
`Fiber.blockedOn` is one plain slot written by several subsystems. Wakers clear it without
proof they own the wait. `MVar` mixes a CAS state word with plain fields and plain
`ArrayDeque`s. `Blocker` is implemented by exactly one type (`MVar`). `Fiber.clearBlockForAsync`
is still an `instanceof` chain, has no arm for a throwTo sender, and cancels only the single
`blockedOn` slot.
```

**FACT, on master `4230ecb0`:** `grep -rn "Blocker\|throwToSenders\|retryConflict" jvm/` → **no hits**. `Blocker`, `Scheduler.throwToSenders` and the `orElse` rerun recursion (R3-4) exist only on the repair branches. On master, `clearBlockForAsync` (`Fiber.java:345-364`) has **no MVar arm at all** — the original CC-2 CRITICAL, worse than what the note describes — and `Scheduler.ackThrowers` (`Scheduler.java:183-188`) is still the empty loop of CC-4.

Three of the four sentences quoted are true only of `27fe23bf`. The protocol will be built on master. **Required revision:** state the baseline commit explicitly, and derive the "current state" column from it; add the master-only items (CC-1 duplication, CC-2 no MVar arm, CC-4 empty `ackThrowers`, CC-5/RC-1 thunk wake never readies, CC-7 parked fiber dispatched, RC-2 no BLOCK resume) to the obligations table.

---

### WD-16 — MEDIUM — the draft's gate criterion is not currently satisfiable

**Quoted (draft, Acceptance criteria):** `make check` and `make ready` pass on the implementation tip.

The repair3 review §5 established (FACT) that `make check` fails at the **3rd of 27** prerequisites in a fresh worktree, because `patches/ghc/sentinel/test_observe.py::test_real_evidence_passes` reads untracked, gitignored build products that exist only in the main tree — and that this is the same class the project memory records as "four other-goal tests read untracked files, operator decision". A goal whose completion depends on `make check` passing must either resolve that first or record it as a prerequisite with an owner. Otherwise the implementation round ends the way repair3 did: the 24 targets that actually cover `MVar`, `Thunk`, `Scheduler`, `Stm`, `TVar`, `TimerService` and `NioWait` never run.

---

### WD-17 — MEDIUM — masking/interruptibility is absent from the protocol

Neither document mentions `mask`, `MaskFrame`, interruptible vs uninterruptible blocking, or `CatchFrame`. But the wait protocol cannot be specified without them:

- a fiber in an **uninterruptible** mask must not have its wait cancelled by `throwTo` — the cancel path must consult the mask, which is confined fiber state a foreign sender cannot read (WD-5);
- `AsyncHarness.deliverable` classifies masked-interruptible delivery by `f.blockedOn != null` (`AsyncHarness.java:52-54`) — a field the protocol replaces;
- CC-9 / RC-8 is open on master: `CatchFrame.unwind` restores the saved mask (`CatchFrame.java:41`) where GHC raises it, so `bracket`/`finally` cleanup is interruptible. That is a wait-protocol-adjacent semantic the implementation will trip over.

**Required revision.** One paragraph: which block kinds are interruptible, where the mask is read on the cancel path, and whether CC-9 is in scope or deferred with an owner.

---

### WD-18 — MEDIUM — `throwTo` senders as a global list rather than a per-target queue

The note keeps `Scheduler.throwToSenders` (a global `ArrayList` introduced on the repair branches; R2-11 notes it is only pruned on a successful ack, so stale entries retain strong `Fiber` references indefinitely). GHC keeps a per-TSO `blocked_exceptions` queue on the **target**, which makes "release every sender blocked on this target" an O(k) walk of an owned list rather than an O(n) scan of a global one, gives the sender an obvious `Blocker` identity, and makes the Goal 0012 edge (`sender → target`) explicit. **Required revision:** justify the global list or adopt the per-target queue.

---

### WD-19 — MEDIUM — the option set omits GHC's own answer, and Option 3's rebuttal rests on a false analogy

**Quoted (note, Option 3 "For"):**

```text
| For | No lock-order design. Looks like the ADR 0013 thunk table, which does use CAS for claim
and release for publish. |
```

The rebuttal given ("that table was accepted for thunks under a written confinement contract") is correct but understates the point: ADR 0013 §3's thunk rows are CAS-for-*claim* and release-for-*publish* of an **immutable-once-written payload**, with no queue and no cross-thread mutation of another fiber. An MVar queue is a different problem in kind, not in degree. More importantly, the missing option is not a variant of these three:

**Option 4 (not in the note) — GHC-style ownership + messages.** Every fiber is owned by exactly one capability. All cross-capability effects on a fiber — wake, `throwTo`, blocked-indefinitely delivery, black-hole wake — are *messages* posted to the owner's MPSC inbox and applied by the owner at a safe point (`MessageWakeup`, `MessageThrowTo`, `MessageBlackHole`; `tryWakeupThread`/`throwToMsg`/`sendMessage` in `rts/Threads.c`, `rts/RaiseAsync.c`, `rts/Messages.c` — quoted in WD-5). Shared objects (MVar, TVar) have a small lock. The reason GHC does this is exactly the question this review was asked: *what happens-before edge makes a foreign carrier's write to a fiber visible to the capability that later runs it?* The answer is "none is needed — the foreign carrier never writes the fiber." Note also that GHC's own `why_blocked` has a dedicated value, `BlockedOnMsgThrowTo`, for a thread blocked *on a message it has posted* — i.e. the throwTo-sender block kind the note is trying to model is, in GHC, itself part of the message protocol.

See §4 for the full comparison and my recommendation.

---

### WD-20 — MEDIUM — no position on differential native-GHC evidence, for features unreachable from Haskell

**FACT** (04 §a2): `jvm/compiler/.../Primops.java` emits arithmetic/bit primops only; there is no `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, `mask*#`, `delay#`, `par#`, and no Haskell test program in the repo uses `Control.Concurrent`. Every AC in 0008–0010 is evidenced by Java harness calls; Goal 0008's own deliverable list asks for a "differential corpus for `throwTo`-relevant outcomes" and there is none.

The draft says nothing. It should, because the alternative is a fourth round that again signs "semantics hold under real concurrency" on self-referential Java-harness evidence. **Required revision:** explicitly defer differential native-GHC evidence to the primop goal (0013) with a named owner and a recorded cross-reference, *and* add the one thing available today — an independent reference model of the wait protocol (WD-11c) — so the round has at least one oracle it did not write itself.

---

### WD-21 — LOW — locking primitive, pinning, and uncontended cost are not discussed

The review asked whether `synchronized` is acceptable under virtual-thread pinning concerns. **Answer: yes, and for two independent reasons.** ADR 0004 fixes capabilities as *Java platform carrier threads* ("Loom may be used internally for isolated blocking helpers only if it does not define `ThreadId`, masking, `throwTo`, interruptibility, scheduling, or reachability semantics"), so INV-RTS-001 keeps the carriers platform threads; and the pinned toolchain is Temurin **25**, where JEP 491 removed carrier pinning on `synchronized` anyway.

The real arguments for `ReentrantLock` are different and worth stating: `tryLock(timeout)` gives the Goal 0012 safepoint handshake a bounded way to inspect wait structures without risking an unbreakable monitor deadlock (RTS-SEMANTICS §4: "A timeout in the handshake is a runtime incident"); lock-order violations are debuggable; and a lock object can carry its order key (WD-4c). Against: monitors are cheaper uncontended and biased-lock-free JIT handling of `synchronized` is excellent. Either is defensible — the note should choose and say why, and should state the expected cost on the uncontended single-capability path (today's only path), since that is the only performance claim anyone can currently make honestly.

---

### WD-22 — LOW — the note is not an ADR and does not draft the ADR text it will require

The note correctly refuses to amend ADR 0013. But ADR 0013 §1 explicitly requires "re-derivation under INV-RTS-004 and an ADR if an observable promise changes", and *every* option here changes it (Option 1 and 4 add cross-carrier structures; Option 2 widens confinement "by exactly one lock", which is still a change). The operator's decision would be easier if the note carried a skeleton of the ADR: the §3 table rows to be added (`Fiber` wait word, `Capability.runq`, `MVar` payload/queues, `TVar.watchers`, the throwTo sender queue, `ApStack.entered`), and the one-sentence promise change.

---

## 2. Attempted breaks of the §b state machine (review question 3)

Explicit interleavings against the note's rules as written. (a)–(i) as asked.

| # | Case | Result under the note as written |
|---|---|---|
| a | **Cancel vs wake** | **Safe, but only after WD-2's fix.** With link+CAS under one object lock, both agents serialize on that lock, so §c's four races reduce to "whoever holds the lock". As literally written (CAS outside the lock) there is a third outcome: the waker dequeues a `RUNNING` fiber and drops the value (WD-2). |
| b | **Timer fire vs MVar hand-off for `timeout t (takeMVar m)`** | **Broken twice.** (i) The composition does not exist in GHC (WD-6). (ii) If kept, the two paths nest locks in opposite orders (timer→MVar on fire; MVar→timer on completion) and the note writes only the first mitigation — deadlock. (iii) The note never answers the value question: if the putter loses the token after dequeuing, where does `v` go and who becomes the head of `takeQ`? Required rule: *the putter, still holding the MVar lock, restores the value to the cell (or re-offers it to the next queued taker in FIFO order) and re-links nothing that it removed under a lost CAS.* |
| c | **throwTo delivery vs the target's own wake** | **No mechanism** (WD-5). The transition table has no edge a foreign carrier may take on a blocked target. |
| d | **STM commit waking a fiber whose retry watch set is torn down by a timeout** | **Underspecified.** Cancel spans N TVars (N locks), which the note's "at most one object lock" forbids (WD-4). The commit must win the fiber token; the timeout must drop *every* watch and the resume body (R3-3 — correctly identified); but the order between "commit holds N locks" and "timeout takes N locks to cancel" is exactly CC-15's non-total order, unaddressed. |
| e | **Two wakers; stale token reuse / ABA** | **Unspecified** (WD-10.1/.2). No representation, no wrap analysis, `generation` undefined. |
| f | **Re-park immediately after wake with a stale waker holding a reference** | **Safe if** the token is bumped on every `RUNNING → BLOCKED`. The note implies it ("tokens are never reused") but does not state the bump point. |
| g | **The "fiber decides to block" → "fiber is descheduled with state saved" window** | **Broken, measured** (WD-2). Additionally, `Dispatcher.run`'s `BLOCK` arm calls `pollAsync` — hence `clearBlockForAsync` — *after* the park, on a fiber another carrier may already have made `READY` and enqueued. GHC avoids all of this because only the owning capability wakes a TSO. |
| h | **`DONE` vs late wakers** | **Rule stated, enforcement point missing** (WD-10.4). Must be enforced inside `ready`, not only in wakers. |
| i | **Multi-waiter black hole (R3-5) and owner identity under async unwind (R3-6)** | **R3-6 correct** (pass the unwinding fiber as the token at `ThunkUpdate.java:31`; delete the token-free overload). **R3-5 wrong** (WD-7): both proposed fixes duplicate the suspended computation, and §e makes the wrong behaviour an invariant. |

---

## 3. Lock design assessment (review question 4)

| Question | Finding |
|---|---|
| Lock ordering for N objects | **Unspecified and contradicted.** "At most one object lock" forbids STM commit (WD-4a). No order key is given; the existing key (`identityHashCode`) is not a total order (CC-15) and is unmentioned. |
| Is any lock held while calling the run queue? | The note says no ("enqueue from outside the object lock") — **correct and important**, and it is the actual repair for R3-12. But it is stated as a consequence of the wrong rule (WD-4b). The right framing is *collect-under-lock, wake-after-release*, which `TVar.applyWriteLocked`'s `deferred` list already implements; `lockRec` simply calls `wakeDeferred` one frame too early (`StmTxn.java:125`). |
| Does wake happen under the object lock? | The note requires dequeue+CAS atomic (good) but enqueue outside (good). Combined with WD-2's fix this is coherent. The register write must move **before** the CAS (WD-3). |
| Deadlock with opposite-order cancel paths | **Real and only half-mitigated** for the timer composition (WD-6); nonexistent if `timeout` is modelled as GHC does. |
| `synchronized` vs `ReentrantLock`, pinning | See WD-21. Pinning is a non-issue (platform carriers per ADR 0004; JDK 25/JEP 491). Choose `ReentrantLock` for `tryLock` + order-key carriage, or `synchronized` for cost — but *state the choice*. |
| Uncontended single-capability cost | Not discussed. Today there is exactly one scheduler thread (`Scheduler.step` round-robins capabilities on one caller thread) plus `BoundThread` carriers, so every lock in the design is uncontended in every current test. That is an argument for choosing the simplest correct option now and deferring the cost question to Goal 0018 — and an argument that any performance claim made today would be unmeasurable. |

---

## 4. Option comparison and recommendation

### The four options

| | Mechanism | Who may mutate a `Fiber` | Cross-carrier publication edge | Cost of getting it wrong |
|---|---|---|---|---|
| **1** (note's pick) | one lock per shared object + per-fiber wait-word CAS | any waker, after winning the CAS | *unnamed* (WD-1); CAS as written is unsound (WD-3) | a lock-order proof per operation; five CRITICAL gaps today |
| **2** | one RTS-wide lock | any thread, under the lock | the lock | serialization; JMM problems hidden rather than solved |
| **3** (status quo) | CAS everything | anyone | ad hoc | three rounds, three new CRITICALs |
| **4** (missing) | owner capability + MPSC inbox; small lock per shared object | **only the owning capability** | inbox publish/consume | inbox plumbing; latency for cross-cap wakes |

### Where the note's own argument actually lands

An observation the note does not make, and which changes the comparison: **under Option 1's own rules, the per-fiber token can only ever lose to an agent that did not hold the blocking object's lock.** Every path the note describes — hand-off, cancel, async cancel, throwTo cancel — goes through `Blocker.cancel` and therefore through that lock. The *only* exception is the timer, which holds a different lock. So the token's entire reason to exist is the fiber-attached timer composition — which GHC does not have (WD-6). Remove that composition and Option 1 collapses into "one lock per object; the wait word is state, not a race arbiter" — dramatically simpler, and much closer to both Option 2 and Option 4.

### Recommendation

**Adopt the *ownership model* (one `park` entry, one `Blocker.cancel` SPI over every kind, one fiber wait state machine, one `ready` chokepoint with a `DONE` guard) and implement it first under Option 2's single RTS lock, with the fiber wait word as a plain field guarded by that lock. Record Option 4 (owner capability + messages) as the target shape, and write the scaffold so that every cross-fiber effect already funnels through one `Waker`/`postToOwner` call. Reject Option 1 as the entry point. Defer finer-grained locking to Goal 0018 behind a measurement.**

Reasons, in the project's own terms:

1. **Correctness before performance; measure before cleverness.** There is one scheduler thread today and nothing is reachable from compiled Haskell. A per-object lock plus a per-fiber CAS is an optimization of a workload that does not exist and cannot be measured.
2. **The bugs are bookkeeping, not contention.** CC-2 (no MVar arm), CC-4 (empty `ackThrowers`), CC-5/RC-1 (thunk wake never `ready`s), CC-6/R3-8 (`ready` of a dead fiber), R2-1 (watch overwritten), R3-2/R3-3 (wake without cancel) are all "somebody forgot a case". They are fixed by the *SPI and the state machine*, not by the locking granularity. Option 2 keeps those fixes and deletes the JMM half of the problem entirely.
3. **It is the smallest thing that can be reviewed.** A reviewer can verify "no shared structure is touched without the RTS lock; no lock is held across generated code or the run queue" by grep. Verifying Option 1 requires a per-operation lock-order proof — and this review found five holes in that proof on first reading.
4. **Option 4 is the only one that answers the crux question.** "What happens-before edge makes the waker's `f.r[0] = v` visible?" — under Option 4 the question is void, because no foreign carrier writes a fiber. It is also what GHC does, and GHC is the oracle for every behaviour in scope (`throwTo` blocked-exceptions, `tryWakeupThread`, black-hole messages). Naming it as the target now means the Option-2 scaffold is written in a shape that can evolve rather than be rewritten.
5. **Option 1 as specified would authorize a fourth round.** Two of its core rules are measurably wrong (WD-2, WD-3), one is unimplementable (WD-4), one is self-contradictory (WD-1), and one operation has no mechanism (WD-5).

### The strongest objection to my own recommendation

**A single RTS lock makes the JMM problems invisible rather than solved, and this project has already been burned by exactly that.** RC-4 is the precedent: the ADR 0013 litmus suite — the pinned memory-order authority — still passed twelve checks after `setRelease`/`getAcquire` were replaced with plain accesses. Under a global lock, every ordering invariant is trivially satisfied, so the harness built for Goal 0009/0010 semantics will again be unable to fail for a concurrency reason, and the eventual fine-grained implementation (Goal 0018, or whenever multi-capability becomes real) inherits no test pressure at all. Worse, the "single capability" premise is not quite true today: `BoundThread` already runs a foreign platform carrier, and ADR 0004 fixes capabilities as platform threads, so the multi-carrier regime is a configuration change away.

The mitigation is real but is itself extra design surface, and I state it as a cost, not a rebuttal: **specify the protocol independently of the locking** — states, ownership, publication edges, the `Blocker` contract, the invariant set — so the same harness and the same reference model can be run against a finer-grained backend later behind one interface; and keep the ADR 0013 §3 table rows for the *intended final* modes even while the scaffold satisfies them with a lock. If the operator is not willing to pay for that indirection, then Option 4 directly (skipping Option 2) is the better trade, because it is the only other option whose correctness argument is a structural one rather than a case analysis.

---

## 5. Required changes to the draft goal — checklist

Must all be satisfied before activation:

- [ ] **Option-neutral outcomes.** Remove the token mechanism from "Hypotheses or required outcomes" and from "Implementation sequence" (WD-12).
- [ ] **Finding ledger.** Table of every open ID from the three reviews and the two research docs (CC-1..CC-20, RC-1..RC-8, R2-1..R2-12, R3-1..R3-14), each marked in-scope / deferred-with-named-owner / already-closed-with-evidence (WD-13.1).
- [ ] **Failing-first on the real parent (master), not on `27fe23bf`**; repair3 may be an additional fixture, with tree hash and command recorded if a hybrid tree is used (WD-11e, WD-13.2).
- [ ] **Real-thread criterion.** At least one test per block kind that starts ≥2 platform threads and asserts a conservation or progress invariant (WD-13.3).
- [ ] **Interleaving-harness criterion** with a named exploration method, bound, seed/replay format and per-run time budget (WD-11b).
- [ ] **Independent, coordinator-owned reference model** of the wait protocol, protected under INV-TEST-001, with a differential trace comparison; explicitly not editable by the implementation slice (WD-11c, WD-20).
- [ ] **Progress invariants**, not only safety ones (WD-11d).
- [ ] **No test hooks in production classes** — criterion plus a mechanical check; state the interleaving-hook mechanism that replaces them (WD-11a, WD-13.4).
- [ ] **No count-of-ok-lines thresholds**; name behaviours (WD-13.5).
- [ ] **Unhedged review criterion**: no open CRITICAL/HIGH on the wait/wake surface, with explicit deferrals listed (WD-13.6).
- [ ] **Salvage ledger** for `repair2`/`repair3`: each commit re-appliable / superseded / discarded (WD-13.7).
- [ ] **Disposition of Goals 0008–0010 completion records** — corrected, superseded, or annotated; not silent (WD-13.8).
- [ ] **Goal number, phase and dependency** stated, including the relationship to active Goal 0011 and blocked Goal 0012 (WD-13.9).
- [ ] **`make check` prerequisite** resolved or recorded with an owner, so the gate can actually run the RTS suites (WD-16).
- [ ] **Differential-evidence position**: deferred to Goal 0013 with a named owner, recorded as a known evidence gap (WD-20).
- [ ] **ADR skeleton** listing the ADR 0013 §3 rows to be added and the one-sentence promise change (WD-22).
- [ ] **Attribution** corrected on both branch commits (WD-14).

---

## 6. Proposed minimal invariant list and schedule-exploration method

### Invariants (checked after every step of a deterministic schedule and at quiescence)

**Safety**

1. **Value conservation.** multiset(successful puts) = multiset(successful takes) ⊎ cell contents ⊎ values in flight; no duplicate delivery; no successful take observing `null`.
2. **Queue/state agreement.** A fiber appears in a wait structure **iff** its wait word is `BLOCKED(t)` and `t` matches that structure's link (closes WD-2 by construction).
3. **At most one wait.** A fiber is linked into at most one blocking structure at a time.
4. **Run-queue uniqueness.** A fiber is on at most one capability run queue, at most once, and only in `READY`.
5. **No ready of `DONE`**, enforced at the `ready` chokepoint, not only at call sites.
6. **No armed edge after completion.** After a fiber reaches `DONE` (or after its wait completes), no timer, STM watch, MVar link, NIO registration, black-hole waiter entry, or throwTo-sender entry names it.
7. **Exactly-once throwTo ack.** Each `(sender, target, request)` is acked exactly once, with `delivered` only after the target has begun unwinding.
8. **FIFO fairness.** MVar `takeQ`/`putQ` hand-offs occur in enqueue order; `readQ` is drained on *every* transition into FULL (closes CC-8).
9. **At-most-once suspended work.** An interrupted thunk's suspended computation produces its observable effects exactly once regardless of the number of waiters; all waiters observe the same result (replaces the §e `ApStack` invariant, WD-7).
10. **Ordering.** Every register/resume-`Info` write by a waker happens-before the state publication that makes the fiber runnable; assertable by a plant that reverses the order and must be observed failing (ADR 0013 §5's plant convention).
11. **Bounds are Haskell-visible.** Any exhausted budget (STM rerun, stack) surfaces as a Haskell exception on the explicit stack, never as `StackOverflowError`/`IllegalStateException` (INV-STACK-005).

**Progress (the half §e omits)**

12. **No stranded fiber.** At quiescence, no fiber is `BLOCKED` on a wait whose satisfying event has already occurred.
13. **Complete watch sets.** A fiber parked on a multi-member wait (an N-TVar retry) carries one live edge per member, and a wake through **any** member readies it exactly once (closes R2-1).
14. **Composition survives.** Arming a second, independent edge (or whatever replaces it after WD-6) never cancels the first, in either registration order (closes R2-2 both directions).
15. **Shutdown/close ready their waiters** with a defined outcome rather than clearing state silently (closes CC-11 / R3-14).

### Schedule exploration

- **Layer 1 — deterministic model checker over the protocol only.** A single-threaded executable model (fibers, wait words, queues, one hand-off rule, one cancel rule) with **stateless DPOR** over the interleavings of a fixed small scenario set (2 putters × 2 takers × 1 MVar; 1 timer + 1 wait; 2 BH waiters; 1 throwTo sender + 1 target). Report the state count per scenario so the bound is auditable. This layer is where R2-1-class silent lost wakeups die.
- **Layer 2 — controlled-schedule execution of the real RTS.** A deterministic scheduler owning all carriers, with **bounded preemption** (start at 2 preemptions; state the bound) at a small, *named* set of yield points — park, cancel, lock acquire/release, state publication, enqueue — exposed through one seam that is a no-op in production builds (WD-11a). Seeded, replayable from a recorded schedule id.
- **Layer 3 — real-thread stress.** The repair3 probe shapes plus the WD-2/WD-3 shapes, N rounds with N recorded, asserting invariants 1–15. Stress supplements, never replaces, layers 1–2.
- **Layer 4 — differential against the independent model** on traces including abort, retry, wake, cancel and timeout — not commit-only, which is the EV-F4 failure.
- **Gate.** One `make rts-wait-litmus` target added to `CHECKS` in the same commit as the harness, with a stated wall-clock budget; layers 1, 2 and 4 in the gate, layer 3 with a bounded round count in the gate and a longer soak outside it.
- **Failing-first.** Each invariant has at least one named schedule that fails on master, recorded with the command and the parent hash.

---

## 7. Probes, retractions, and uncertainty

**Probe sources and outputs (scratch only, never written into a repository tree):**

- `Probe.java`, `probe-run1.txt` — first model. **Its P1 column is retracted**: the bounded wait used a crude timeout that left fibers linked in `takeQ` with live tokens, so `lostByWaker > 0` appeared in the *fixed* variant too. That was a probe artefact, not a protocol defect. The P2 (null-delivery) column of that run is consistent with the corrected probe.
- `Probe2.java`, `probe2-run1.txt` (4000 rounds), `probe2-run2.txt` (8000 rounds) — corrected model with an exact cancel path (unlink under the object lock, retire the token). Results quoted in WD-2 and WD-3. Reproduced at two sizes; the "fixed" variants are **0** in every cell at both sizes.

**Scope of the probes.** They model the *note's stated rules*, not the repository's code; they are evidence about the specification, not about `jvm/rts`. They use real platform threads on Temurin 25.0.3 / macOS AArch64. The `pad` parameter widens a window that the real system widens anyway (`Dispatcher.run`'s `BLOCK` arm plus the return into `Scheduler.step`); rates are not predictions of a real-system rate, only demonstrations that the window is reachable.

**Retracted hypotheses.**

- I hypothesised that the timer/MVar lock-order deadlock in the note's "strongest objection" would also appear between the STM commit locks and the MVar lock. **Refuted by reading:** no STM path takes an MVar lock and no MVar path takes a `commitLock`; the STM problem is WD-4 (an unimplementable rule and a non-total order), not a cross-subsystem deadlock.
- I hypothesised that the per-fiber token might be load-bearing for the MVar hand-off independently of timers. **Refuted by analysis** (§4): under the note's own rule that every wait transition goes through the blocking object's `Blocker` under its lock, the token can only lose to the timer path. I did not find a counterexample; this is INFERENCE from the note's text, not a proof about an implementation.

**Confidence.**

- **VERIFIED-BY-EXECUTION** (against the specification, not against `jvm/rts`): WD-2, WD-3.
- **FACT, verified against the pinned oracle source** read-only under `.cache/ghc-native/src` (the Goal 0020 native-GHC source tree): WD-5's message discipline (`rts/RaiseAsync.c:155-167`, `rts/Threads.c:273-285`), WD-6's `timeout` mechanism and the single `why_blocked` field (`libraries/base/src/System/Timeout.hs`, `GHC/Internal/Conc/POSIX.hs:125`, `rts/include/rts/Constants.h:250-274`), WD-7's AP_STACK eager-blackhole claim (`rts/Apply.cmm:502-508, 667-736`). I initially labelled WD-6 and WD-7 INFERENCE from memory; both are now grounded in the pinned source and the labels are upgraded. One detail in my first draft was wrong and is corrected in WD-6: the threaded-RTS `timeout` uses the **Timer Manager plus a forked delivery worker**, not `forkIO` + `threadDelay`. The conclusion is unchanged — delivery reaches the blocked thread by `throwTo`, never by a fiber-attached timer edge.
- **FACT from `git`/`grep` over the repository:** WD-14 (attribution trailers), WD-15 (absence of `Blocker`/`throwToSenders`/`retryConflict` on master), WD-20 (no concurrency primops), and every quoted file:line.
- **CONFIRMED-BY-READING** of the two documents against the quoted code, accepted ADRs and goal ACs: WD-1, WD-4, WD-8, WD-9, WD-10, WD-11, WD-12, WD-13, WD-16, WD-17, WD-18, WD-19, WD-21, WD-22.

I ran no gate, no build, and no repository test, and make no claim about any gate outcome. I did not attempt to falsify the note's Option 2 or Option 4 by execution; §4's recommendation is an argument, not a measurement, and the objection in §4 is the honest cost of it.

**Concurrent activity in the trees during this review (reported, not caused by me).** I made **zero** writes into any repository tree; every file I created is under the scratch directory. However, `git status` in the main tree changed during the session: `docs/research/review-2026-09-21/07-pipeline-test-integrity.md`, `docs/research/review-2026-09-21/repro/R3RecFun.hs` and `docs/research/review-2026-09-21/repro/Repro.java` became modified (mtime 20:26, i.e. during this review; the session-start snapshot showed no modified files), new untracked evidence directories appeared (`oracle/0000/evidence/2026-09-21-periodic-review-1334/infra2-delta-independent-review/`, mtime 20:19), and `oracle/0000/.../RESUME-STATE.md` in the design worktree became modified (mtime 20:22). Another agent or process is writing to these trees concurrently. This matters for two reasons: (i) any hash or `make check` evidence captured around this window is untrustworthy; (ii) a review of a moving tree is a review of no tree. The operator should establish which process is writing and whether the multi-agent concurrency bound (AGENTS.md: two write agents plus one read-only reviewer) is being observed.
