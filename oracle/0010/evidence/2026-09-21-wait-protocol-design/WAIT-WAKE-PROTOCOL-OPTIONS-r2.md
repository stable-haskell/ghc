<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wait/wake ownership protocol — revision 2

- **Status:** options only. Not a decision. Not an ADR.
- **Date:** 2026-09-21
- **Supersedes for review:** nothing. Revision 1 stays the reviewed record, byte-unchanged: `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS.md`.
- **Answers:** `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review/REVIEW.md` (WD-1 through WD-22). That review is committed unchanged beside this file's commit.
- **Baseline the protocol would be built on:** `master` at the design branch's parent `4230ecb0`. On that tree `Blocker`, `Scheduler.throwToSenders`, and `retryConflict` do not occur under `jvm/` (WD-15). `Fiber.clearBlockForAsync` has no MVar arm (CC-2). `Scheduler.ackThrowers` is an empty loop (CC-4). Repair3 `27fe23bf` is a frozen, never-integrated tree. It is not the parent.
- **Does not authorize:** edits to `jvm/rts`, a repair4 branch, integration of repair3, activation of either draft goal, or an edit to accepted ADR 0013.

This note still chooses nothing. The reviewer's recommendation in that review's §4 is recorded below as the reviewer's input. It is not adopted here.

GHC citations below were read on 2026-09-21 from the local Goal 0020 source tree `.cache/ghc-native/src`, which corresponds to flake input `ghc-src` `github:stable-haskell/ghc/2c2ebfa8a18a017f023d3681efc98e6731281abd` (`flake.nix`).

## What revision 1 got right

One park entry. One `Blocker.cancel` SPI. One fiber wait state machine. Tests that have two winners. Those four points stand. The rules that implemented them in revision 1 do not. Two of those rules are the defect class the protocol exists to forbid, and the design review executed them (WD-2, WD-3).

## WD-1 — publication edge, and the run queue is shared

Rule 1 of revision 1 confined the capability run-queue node and then required a foreign waker to enqueue onto it. Those two sentences cannot both hold. The run queue is a shared structure.

Normative publication rule, independent of which option is later chosen:

> Every cross-carrier store that a later carrier must observe is ordered by one named release/acquire edge. The edge is either the unlock of the lock that guards the store, or the publication of a message into the owning capability's inbox. A foreign carrier does not write a fiber's registers, stacks, `next`, fuel, mask, or pending-async queue.

The hand-off of a value into a blocked fiber is that edge:

1. The waker writes the result registers and the resume `Info` **before** the release that publishes "this fiber is runnable".
2. The owning capability's acquire of that same edge happens-before it reads those registers or enters the resume `Info`.
3. Under an ownership-plus-messages option, the foreign carrier never performs step 1 on the `Fiber`. It publishes a message. The owner performs the register write on its own carrier, then enqueues on its own run queue. The happens-before edge is the inbox publish/consume. No separate edge from a foreign store to `f.r` is required, because that store does not exist.
4. Under a single-RTS-lock option, the register write and the state change both happen while the RTS lock is held, and the owner's later acquisition of that lock is the acquire.
5. The capability run queue is shared. Its guard is one lock per capability, taken only by the owner when the owner enqueues, except where an option explicitly allows a foreign enqueue **after** the release in step 1 and **under** that capability's run-queue lock. Revision 1's "plain run-queue node" sentence is withdrawn.

`Capability.runq` today is a bare `ArrayDeque` (`Capability.java` on master) and `Scheduler.ready` mutates it without a lock. That is CC-12. The ADR 0013 §3 table does not yet list `blockedOn` or `runq`. A future ADR adds those rows. This note does not edit the ADR. The skeleton is at the end.

## WD-2 — link and the block transition are one action under the wait's lock

Revision 1 said: link under the lock, CAS the wait word afterwards. The review's `Probe2` (real platform threads, Temurin 25.0.3, macOS/AArch64) measured destroyed values and stranded fibers for that order: 14/4/7 per 4000 rounds and 37/11/11 per 8000, depending on pad. The same probe with link and CAS under one lock measured 0.

Normative:

> A fiber is linked into a wait structure only while its wait word is `BLOCKED(t)` for that structure's token, and both the link and the `RUNNING → BLOCKED(t)` transition happen under that structure's lock before the lock is released. A waker that does not find `BLOCKED(t)` does not dequeue a value and does not drop it.

Invariant for the harness: a fiber appears in a wait queue if and only if its wait word is `BLOCKED(t)` and `t` is that queue's link.

Between the transition and the dispatcher's return, `Dispatcher.run`'s `BLOCK` arm must not be the place that calls `pollAsync` / `clearBlockForAsync`. Those run **before** `park`, while the fiber is still `RUNNING` on its own capability. `park` is the last action of the `BLOCK` arm. A fiber that is already `READY` on another capability's queue is not mutated by the capability that just parked it.

## WD-3 — payload before the release, and a lost hand-off puts the value back

Revision 1 said the waker writes the result register only after winning the CAS. That is the inverse of ADR 0013 §3 "Owner payload then state" (payload plain, state `setRelease`, acquire-observe implies the payload). `Thunk.plantPublishStateBeforePayload` plants that inverse as a failure. The review's probe measured null deliveries for payload-after-CAS: 45 and 543 per 4000 rounds; 381 and 2801 per 8000. Payload before the release CAS measured 0.

Normative, for any option that publishes a wait word:

1. While holding the wait's lock, write `f.r[...]` and the resume `Info` first. Under Option 4 the owner does this when applying the message, still before the release that makes the fiber runnable.
2. Then publish runnable with a release: the release-CAS `BLOCKED(t) → READY`, or the unlock of the single RTS lock, or the inbox consume's subsequent enqueue by the owner.
3. If the publication loses, undo the register write and re-offer the value to the cell or to the next FIFO waiter, still under the same lock. Do not drop it.
4. The run-queue enqueue is a second edge only when a foreign carrier enqueues. It happens after step 1.

Under WD-2, a CAS can lose only to another agent that held the same lock. The loss window revision 1 left between unlock and CAS is closed. That is why the four cancel races are decidable: both agents serialize on the wait's lock.

## WD-4 — lock order, STM's N locks, and the order key

"Take at most one object lock" is withdrawn. An STM commit holds every participating `TVar` `commitLock` together (`StmTxn.lockRec`). That is two-phase locking. Dropping it tears the commit.

R3-12 is `ready()` called while those locks are held. It is not "two locks were taken". The rule is: collect wakes under the locks, release every lock, then wake. `TVar.applyWriteLocked` already drains into a deferred list. `lockRec` calls `wakeDeferred` inside the recursion, before the locks unwind.

The order key is a per-object `final long id` taken from one `AtomicLong` at construction. `System.identityHashCode` is not a total order (CC-15) and is not the key.

Normative:

> An operation may hold several object locks only when they are acquired in increasing `id`. No lock is held across a call into a capability run queue, into another subsystem's lock, or into generated Haskell code. Wakes discovered under locks are collected and applied after the last of those locks is released.

Lock sets, stated so a later option can use them or collapse them under one RTS lock:

| Operation | Locks, in `id` order |
|---|---|
| MVar take, put, read | that MVar |
| MVar take that refills from a blocked putter | that same MVar, still one lock; the putter's wake is collected and applied after release |
| Thunk black-hole wake | that thunk's waiter-list lock |
| STM commit | the N participating TVars, increasing `id` |
| Timer fire (`threadDelay` / timer-manager queue) | the timer heap; after release, the wake is a message or a throwTo, not a second lock nested inside the heap lock |
| throwTo | no target-fiber lock. Post a message to the owner. The owner, on its carrier, takes the target's current blocker lock if it cancels a wait |
| NIO | the NIO table |

## WD-5 — throwTo to a blocked target is a message to the owner

A blocked target is on no run queue. Its capability is not running it. "Only the target's capability may raise" is true, and it is executable only if some other carrier can make the target runnable without writing the target's confined fields.

GHC states the rule in the pinned source. `rts/RaiseAsync.c:153-167`:

> The underlying scheme when multiple Capabilities are in use is message passing: when the target of a throwTo is on another Capability, we send a message (a MessageThrowTo closure) to that Capability. … The blocked_exceptions queue is not locked; only the Capability owning the TSO may modify it.

`rts/Threads.c:273-285`, `tryWakeupThread`: if `tso->cap` is a different capability, allocate `MessageWakeup` and `sendMessage(cap, tso_owner, …)`.

Normative for every option:

> Every cross-fiber effect — wake, throwTo, blocked-indefinitely delivery, black-hole wake — enters through one function, `postToOwner(fiber, message)`. A foreign carrier may publish the message. Only the owning capability applies it. Applying a message is what cancels a wait, writes registers, and enqueues.

The sender of throwTo parks as `BLOCKED` on the **target's** blocked-exceptions queue (one queue per target, WD-18), not on a global `throwToSenders` list. `BlockedOnMsgThrowTo` in `rts/include/rts/Constants.h:272-273` is GHC's block kind for a thread blocked on a message it has posted. The global list in revision 1 is withdrawn. A global list retains every sender for the life of the process (R2-11) and makes "release the senders of this target" an O(n) scan.

Mask is confined. The owner reads it when applying the message. A foreign sender does not.

## WD-6 — timeout is a throwTo from a timer-manager worker

Revision 1's "one blocking wait and N independent timers" is not GHC. It is the composition that creates the timer-lock versus MVar-lock deadlock revision 1 called its strongest objection.

Pinned source:

- `libraries/base/src/System/Timeout.hs:105-135`. In the threaded RTS, `timeout` registers a Timer Manager handler (`registerTimeout`). The handler `forkIOWithUnmask`s a worker whose body is `throwTo pid ex`. Cleanup is `uninterruptibleMask_` plus `unregisterTimeout` or `killThread`. The comment at lines 109-111: an additional thread is required because throwTo is the only way to reliably interrupt a throwTo in flight.
- `rts/include/rts/Constants.h:252-273`. `why_blocked` is one field. Values include `NotBlocked`, `BlockedOnMVar`, `BlockedOnMVarRead`, `BlockedOnBlackHole`, `BlockedOnRead`, `BlockedOnWrite`, `BlockedOnDelay`, `BlockedOnSTM`, `BlockedOnCCall`, `BlockedOnCCall_Interruptible`, `BlockedOnMsgThrowTo`. There is no second timer slot.
- `libraries/ghc-internal/src/GHC/Internal/Conc/POSIX.hs:125-128` and `:141-147`, `:284-285`. `registerDelay` returns a `TVar Bool`. The service thread later does `atomically $ writeTVar t True`. The waiting thread blocks in STM and is woken by that commit.

Normative:

> `timeout` is a timer-manager registration plus a worker fiber that calls throwTo. It is an instance of WD-5, not a second edge on the blocked fiber. `threadDelay` is `BlockedOnDelay`: the timer **is** the single wait. `registerDelay` is an STM wake. The sentence "one blocking wait and N independent timers" is deleted. RTS-level timer waits are `threadDelay` and `registerDelay` only.

This is GHC's layer, labelled as such. It is not target-defined behavior.

## WD-7 — ApStack is a claimable closure

Revision 1's "ApStack per fiber" and "refuse a second enter only for the same fiber generation" both duplicate a computation that `noDuplicate#` and Goal 0008 AC4 forbid. Pinned source, `rts/Apply.cmm:502-508` (Note [AP_STACKs must be eagerly blackholed]) and `:667-702`:

> the construction of an AP_STACK allows us to suspend a computation which should not be duplicated.

Entry CAS-claims (`cmpxchgW` of `stg_AP_STACK_info` to `stg_WHITEHOLE_info` at lines 690-694), stores the owning TSO with a release (line 697), sets the eager blackhole info (line 698), and pushes an update frame (`PUSH_BH_UPD_FRAME`, line 702) before unpacking the payload. A loser jumps to `stg_WHITEHOLE` and blocks.

Normative:

> An `ApStack` is the suspended computation, shared. Entry CAS-claims it, records the owning fiber, installs an UPDATE frame, then restores the frames. A losing entrant parks on that black hole and later observes the published result. Observable effects of the suspended computation occur once. Every waiter observes that result. Neither waiter faults with "entered twice".

The revision 1 harness line "black-hole waiters that resume do not share one ApStack generation" is withdrawn. It would have made the wrong behaviour a gate invariant (the R2-8 pattern). `ApStack.entered` on master is a plain field (RC-17). The claim is the CAS, which is why GHC uses `cmpxchg` here.

## WD-8 — WaitEdge stays the classified edge

`WaitEdge` (`jvm/rts/src/ghcjvm/rts/WaitEdge.java`) is the existing exactly-once settle (`tryAwake` / `tryCancel`, lines 51-64) and the carrier of `Kind`, `EdgeClass` (`RESOURCE_TO_WAITER` / `ADMIN_ONLY`), and `State`. Goal 0010 AC8 and Goal 0012's HRP consume it. `docs/architecture/REACHABILITY-AND-GC.md:78-83` enumerates `resource.waiters`. Line 91: a blocked fiber that is not justified becomes a scheduler root with the blocked-indefinitely exception. Lines 148-150: no mutator changes classified edges during the trace unless a snapshot protocol is later designed.

Normative relationship. One exactly-once mechanism, not two racing ones:

> `WaitEdge` is the classified reachability edge. A fiber's single blocking wait has one unsettled `WaitEdge`. `tryAwake` / `tryCancel` settle that edge and do not by themselves enqueue the fiber. Enqueue happens only through `postToOwner` after the edge settles. The fiber wait word, when an option has one, agrees with the edge: `BLOCKED(t)` iff the edge is `BLOCKED` and its cancel token is `t`. Goal 0012's deadlock detector is a waker: it settles the edge and `postToOwner`s a blocked-indefinitely message, which returns the fiber as a scheduler root. An HRP pass enumerates `resource.waiters` at a safepoint and does not take every object lock to do it.

Deleting `WaitEdge` in favour of a private per-fiber word would drop Goal 0010 AC8. Keeping both without this agreement is how the tree grew two mechanisms.

## WD-9 — block kinds, wakers, interruptibility

Block kinds the protocol covers:

| Kind | Single wait | Interruptible | Who wakes |
|---|---|---|---|
| Black hole | waiter list + `WaitEdge` | yes, when the mask allows | owner publish, via `postToOwner` |
| MVar take / put / read | `takeQ` / `putQ` / `readQ` | yes | the MVar operation, after releasing the MVar lock |
| MVar take's refill of a blocked putter (CC-8) | same MVar lock; second hand-off in the same critical section; `readQ` drained on every transition to FULL | yes | collected, applied after release |
| STM retry | one `WaitEdge` per watched TVar, all live (R2-1) | yes | STM commit, after all commit locks are released; any watched TVar wakes once |
| `threadDelay` | the timer is the wait | yes | timer heap, then `postToOwner` |
| `registerDelay` | the thread waits in STM on the returned TVar | yes | STM commit of that TVar |
| `timeout` | not a fiber edge | the worker's throwTo follows the target's mask | timer-manager worker calls throwTo |
| NIO | one credit, one waiter | yes | poll; `close` wakes every remaining waiter with a defined outcome |
| throwTo sender | per-target blocked-exceptions queue | the sender's own wait is cancelable; the target's wait is canceled only when the target's mask says the target is interruptible | owner applies `MessageThrowTo` |
| Bound-thread park | one park token | yes | the same `postToOwner` transition; the carrier is not a second scheduler |
| Safe FFI call in progress (Goal 0015; `BlockedOnCCall` / `BlockedOnCCall_Interruptible`) | the native call is the wait and cannot be unlinked | `BlockedOnCCall` is not interruptible; `BlockedOnCCall_Interruptible` defers the exception to call return | call return, on the owner |
| Blocked-indefinitely (Goal 0012) | the wait the detector found | delivery is the detector's message, not a foreign write | deadlock detector via `postToOwner` |
| `yield` | not a blocking resource | n/a | the owner re-enqueues itself |

Wakers that revision 1 omitted: `TimerService.shutdown`, `NioWait.close` (CC-11 / R3-14: they must ready waiters, not only clear `blockedOn`), the Goal 0012 deadlock detector, and `Scheduler.shutdown` (it must not drop a runnable fiber on the floor without a defined outcome).

`orElse` (CC-17) is out of this protocol's scope except for one obligation already in WD-4's STM row: abandoning a branch drops that branch's watches by the same cancel the throwTo path uses, so a torn watch set cannot remain. Nesting `orElse` inside an enclosing transaction stays CC-17 and is deferred to the STM semantics goal named in the draft.

SPI:

```text
Blocker.interruptibility() -> UNINTERRUPTIBLE | INTERRUPTIBLE | DEFERRED_TO_CALL_RETURN
Blocker.cancel(fiber, token) -> removed | lost | notInterruptible
```

`notInterruptible` is returned when the mask or the kind forbids unlinking (uninterruptible mask, or a safe FFI call still in flight). The owner is the only caller of `cancel` on a target fiber. RTS-SEMANTICS §6 (`docs/architecture/RTS-SEMANTICS.md:81`): blocking operations declare whether they are interruptible. `AsyncHarness.deliverable` must read that classification from the `Blocker`, not `f.blockedOn != null`.

## WD-10 — token, generation, READY, DONE

`generation` in revision 1 was undefined. It is not a second counter.

When an option uses a token:

> The wait word is an `AtomicReference` to an immutable pair `(state, token)`. The token is a fresh object allocated at each `RUNNING → BLOCKED`, including a re-park in the same dispatch. It is never reused. ABA does not arise from wrap of a counter, because the token is identity. There is no packed `long` and no second sequence number. `generation` means this token.

When the accepted option is the single RTS lock, the wait word is a plain field guarded by that lock, and there is no cross-carrier CAS. When the accepted option is messages, a foreign carrier does not CAS the fiber at all.

`READY` means the blocking operation has completed and a value or an exception is already committed. An async exception that arrives while the fiber is `READY` is queued for the next safe point. It does not undo a take and does not null a register. That is the explicit form of revision 1's "cancel after wake".

`DONE`: `ready` itself refuses a fiber whose state is `DONE` or whose thread has finished. A missed check at a call site cannot resurrect it. A waker that observes `DONE` loses, and the chokepoint enforces the same rule.

A stale waker that still holds a token after the fiber has run and blocked again loses, because the next `RUNNING → BLOCKED` allocated a new token.

## WD-11 — harness

No yield point is a field on a production class. R2-9 and R3-13 are the pattern this forbids.

The only seams are `park` and `postToOwner`. The production implementations do not consult a test scheduler. The harness builds a second runtime whose scheduler is a controlled scheduler living under the test tree. That scheduler is the only place a schedule can preempt, and only at those two seams. Production `TVar`, `MVar`, `Thunk`, and `Fiber` gain no `beforeX` or `duringX` fields.

Exploration, both of the following, both replayable:

- Bounded preemption. The bound starts at 2 preemptions per scenario. The schedule id is the scenario name, the preemption bound, and the list of seam crossings where a preemption was taken.
- Seeded random. The schedule id is a 64-bit seed plus the recorded list of preemption points. Replay runs that list and does not draw again.

Each deterministic scenario has a wall budget of 2 seconds. Layers 1, 2, and 4 together have a wall budget of 120 seconds inside `make rts-wait-litmus`. Layer 3 stress runs 4000 rounds in that target. A longer soak is outside the gate.

Independent reference model: a single-threaded executable model of fibers, wait words, queues, one hand-off rule, and one cancel rule. Its home, once written, is `oracle/0010/model/wait_wake_ref.py`. The implementation slice may not edit it (INV-TEST-001). The coordinator owns it. Differential comparison is on traces that include abort, retry, wake, cancel, and throwTo, not commit-only.

Layers:

1. The reference model, explored by bounded preemption and by seeded random, on a fixed scenario set: 2 putters × 2 takers × 1 MVar; one throwTo against one blocked target; two black-hole waiters; one NIO close with two waiters; an STM retry on two TVars woken through either TVar.
2. The real RTS classes under the test-only scheduler, same scenarios, same schedule ids.
3. Real platform threads, the repair3 probe shapes plus the review's WD-2 and WD-3 shapes, asserting the invariants below.
4. Trace differential of layer 2 against layer 1.

Failing-first is on the implementation's parent, which is master, not `27fe23bf`. Repair3 may be an additional fixture only with the tree hash and the command recorded. A hybrid tree without that record is R2-7.

### Invariants

Safety:

1. Value conservation. The multiset of successful puts equals the multiset of successful takes, the cell contents, and values in flight. No duplicate delivery. No successful take observes null.
2. Queue and state agree. A fiber is in a wait structure iff it is `BLOCKED(t)` for that structure.
3. At most one blocking wait.
4. A fiber is on at most one run queue, at most once, and only in `READY`.
5. `ready` refuses `DONE`.
6. After `DONE`, or after the wait completes, no `WaitEdge`, MVar link, STM watch, NIO registration, black-hole waiter entry, or blocked-exceptions entry names the fiber.
7. Each throwTo request is acked once, and `delivered` is true only after the target has begun unwinding.
8. MVar hand-offs are FIFO. `readQ` is drained on every transition to FULL.
9. An interrupted thunk's suspended computation runs its observable effects once. All waiters observe the same result. Neither faults.
10. Register and resume-`Info` writes happen-before the release that makes the fiber runnable. A plant that reverses the order must fail, in the ADR 0013 §5 sense.
11. An exhausted budget surfaces as a Haskell exception on the explicit stack, never as `StackOverflowError` or an unchecked Java exception (INV-STACK-005).

Liveness. These are what revision 1's list could not see:

12. Every parked fiber whose wake condition is already satisfied becomes `READY` within a bounded number of steps. The bound is the number of messages already in the owner's inbox at the moment the satisfying message is published, plus one.
13. A fiber parked on an N-member wait has one live edge per member, and a wake through any member readies it once.
14. Registering a throwTo, a delay, or a second wait does not cancel a wait that the registration was not aimed at, in either order.
15. `shutdown` and `close` ready every waiter they drop, with a defined outcome.

At quiescence, invariant 12 is: no fiber is `BLOCKED` on a wait whose satisfying event has already occurred.

### How the harness catches the named findings

| Finding | What fails |
|---|---|
| R2-1, multi-TVar retry watches only the last TVar | Invariant 13. Scenario: retry on TVars `a` and `b`, commit a write to `a` only. The fiber must become `READY`. A model that watches only `b` is still `BLOCKED` at quiescence. Value conservation does not see this. |
| R2-2, a second registration cancels a legitimate wait, both orders | Invariant 14. Two schedule ids: arm the timer-manager throwTo and then the MVar wait; arm the MVar wait and then a later unrelated wait. Neither registration cancels the other. The throwTo cancels the wait it names, and that is a different schedule, checked by invariant 6 (no watch left, body not rerun). |
| R3-1, lost and duplicated MVar values | Invariant 1 on 2×2 and 4×4. The WD-2 shape is a named schedule: the putter's hand-off loses, and the value is in the cell or with the next FIFO taker, never dropped. |
| R3-2, a fired timer readies a fiber that remains in `takeQ` | Invariants 2 and 3. `threadDelay` is the single wait, so the fiber is not in `takeQ`. A schedule that marks the fiber `READY` while its MVar link remains fails invariant 2. |
| R3-3, timeout does not cancel the STM retry | Invariants 6 and 14. The worker's throwTo is delivered; every watch is gone; the resume body does not run when a watched TVar is later committed. |
| R3-5, two black-hole waiters share one one-shot `ApStack` | Invariant 9. One observable effect inside the suspended computation, two waiters. The effect count is 1, both waiters see the same result, and neither faults. A per-fiber copy fails the count. A second enter that faults fails the result clause. |
| R3-8, a killed throwTo sender is readied after `DONE` | Invariants 5 and 7. The sender is removed from the target's queue. `ready` on that sender after `DONE` is refused at the chokepoint. |
| CC-4, `ackThrowers` is an empty loop | Invariant 12. A sender `BLOCKED` on a target that has finished is `READY` within the bound. Still `BLOCKED` at quiescence fails. |
| CC-5, black-hole publish never readies the waiter | Invariant 12. After publish, each waiter is `READY` within the bound. Still `BLOCKED` at quiescence fails. No MVar value moves, so invariant 1 does not catch it. |
| CC-10, the second NIO waiter stays stranded | Invariant 12. Two waiters, two signals, both `READY`. One signal left the second `BLOCKED` fails. |
| CC-11, `close` clears edges and readies nobody | Invariant 15. After `close`, every waiter is `READY` with the defined close outcome. A waiter left `BLOCKED`, or an edge cleared with no message, fails. |

## WD-12 through WD-22 — positions this note records, still without choosing

- **WD-12.** This note does not put a token in the required outcome. Ownership is "the agent that the accepted option says owns the wait": the holder of the guard lock, or the owner of the capability inbox. The draft's revision 2 says the same.
- **WD-14.** The two design commits the review saw (`0cc68b03`, `ef9cdc3c`) carried a `Co-authored-by` trailer. They were rewritten in place before this revision, trees unchanged, trailers gone (`fccbd4d3`, `7e5027ec`). Backup ref: `refs/backup/attribution-2026-09-21/wait-protocol-design`.
- **WD-15.** The "current state" column is master `4230ecb0`, not repair3. Obligations that exist only as master defects include CC-1 (duplicated put), CC-2 (no MVar arm in `clearBlockForAsync`), CC-4 (empty `ackThrowers`), CC-5 / RC-1 (thunk wake never readies), CC-7 (a parked fiber still dispatched), and RC-2 (`Abi.BLOCK` has no resume point).
- **WD-16.** `make check` in a fresh worktree fails on gitignored evidence (sentinel build products, `.cache/forensics`, gitignored `*.o`). That is an environment prerequisite with the operator as owner. This note does not weaken those tests.
- **WD-17.** Interruptibility is in the SPI above. CC-9 / RC-8 (`CatchFrame.unwind` restores the saved mask where GHC masks the handler) is adjacent and is deferred to the Goal 0008 disposition. The cancel path still reads the mask, on the owner, before it unlinks.
- **WD-18.** Per-target blocked-exceptions queue, above.
- **WD-19.** Option 4 is below. Option 3's "looks like the ADR 0013 thunk table" analogy is rejected: that table is CAS-for-claim and release-for-publish of a payload written once, with no queue and no cross-carrier write of another fiber.
- **WD-20.** Reachability from compiled Haskell is deferred. There is no `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, or `delay#` in the compiler's primop set today. The owner goal for that differential is Goal 0013. This protocol's oracle until then is the reference model, which the implementation slice does not edit.
- **WD-21.** Carriers are platform threads (ADR 0004). The pinned JDK is Temurin 25. `synchronized` does not pin a virtual carrier under JEP 491, and INV-RTS-001 does not schedule Haskell on virtual threads anyway. The note does not choose `synchronized` versus `ReentrantLock`. Either can implement the lock sets above. `ReentrantLock` can carry the `id` and supports `tryLock` for the Goal 0012 handshake timeout (RTS-SEMANTICS: a handshake timeout is an incident). The uncontended single-capability cost is not measurable as a concurrency win today: `Scheduler.step` round-robins capabilities on one caller, and `BoundThread` is the foreign platform carrier that already exists. Finer lock granularity is Goal 0018's question, after a measurement.
- **WD-22.** ADR skeleton, not an amendment, at the end of this note.

## Options

Still unchosen.

### Option 1 — one lock per shared object, and a per-fiber wait word

The corrected rules above: link and the block transition under the object's lock; payload before the release; `postToOwner` for every cross-fiber effect; `timeout` is throwTo. The per-fiber CAS is then a second publication of a fact the object lock already decided.

The design review's observation, labelled as the reviewer's inference: once the N-timer composition is removed, that CAS can lose only to the timer path, and the timer path is no longer a second agent on the fiber. Option 1 then collapses into "the wait word is state under the object lock", which is Option 2's discipline with more locks. This note does not adopt that inference as a decision. It records it so the operator can see it.

Revision 1's recommendation of Option 1 is withdrawn. The review measured two of its published rules as lost updates.

### Option 2 — one RTS lock

Every shared structure in the lock-set table is guarded by one lock. The wait word is plain under that lock. There is no per-fiber CAS. `postToOwner` is still the single entry for cross-fiber effects, so a later backend can replace the lock without a second protocol.

The reviewer's objection, recorded and not answered away: a global lock hides JMM failures. RC-4 is the precedent: the ADR 0013 litmus suite passed after `setRelease` / `getAcquire` were replaced with plain accesses. Under one lock every ordering invariant holds trivially, so the harness will not fail for a concurrency reason, and Goal 0018 inherits no pressure. `BoundThread` already runs a foreign platform carrier, so "one capability thread today" is already false.

Mitigation the review stated as a cost: specify the protocol independently of the locking, which is what the publication rule, the SPI, and the invariants above are for. The same harness and the same reference model run against a finer backend later. The ADR 0013 §3 rows for the intended final modes are written even while a scaffold satisfies them with one lock.

### Option 3 — CAS on every shared field

Not a candidate. Three repair rounds shipped a new critical defect each time. R3-1 is this option. ADR 0013's thunk table does not license it for MVar queues.

### Option 4 — owner capability plus messages

Every fiber has one owning capability. Cross-capability effects are messages applied by the owner at a safe point (`MessageWakeup`, `MessageThrowTo`, and the black-hole wake). Shared objects keep the small locks in the table above, ordered by `id`. The foreign carrier does not write the fiber. The publication edge is the inbox.

This is GHC's design, cited in WD-5 and WD-6. It is the only option whose answer to WD-1 is structural: the foreign store does not exist.

The reviewer's recommendation, input and not a decision of this note: keep the ownership model (one `park`, one `Blocker.cancel`, one state machine, one `ready` that refuses `DONE`); implement first under Option 2 with `postToOwner` as the seam; record Option 4 as the target; reject Option 1 as the entry point; defer lock granularity to Goal 0018. The strongest objection to that recommendation is the RC-4 objection under Option 2, quoted above.

## ADR skeleton (not an ADR, not adopted)

A future ADR, if the operator opens one, would re-derive ADR 0013 §1 because every option above changes the confinement promise. Promise change, one sentence: mutable fiber state stays confined to the owning capability, and every cross-capability effect is a message or a store ordered by the guard named in the §3 row.

Rows to add to the §3 table when that ADR is written:

| Location | Plain under the guard | Release / acquire |
|---|---|---|
| Fiber wait word | the pair `(state, token)` while the guard is held | the publication that makes the fiber runnable |
| Capability run queue | the deque, under the capability lock, mutated by the owner | enqueue after the payload release |
| Owner inbox | the message nodes | publish release, consume acquire |
| MVar payload and queues | under the MVar lock | unlock is the release for a waiter that was not given the value through `postToOwner` |
| TVar watchers | under `commitLock`, in `id` order | wakes applied after the last unlock |
| Per-target blocked-exceptions queue | mutated only by the owner | the message that linked the sender |
| `ApStack` claim | the CAS from AP_STACK info to the eager blackhole, owner stored with a release | the same CAS |
| `WaitEdge.state` | under the edge's monitor, as today | settle happens-before `postToOwner` |

## What this note does not do

- It does not choose an option.
- It does not amend ADR 0013, register a goal, or patch `jvm/rts`.
- It does not treat the design review's recommendation as an operator decision.
