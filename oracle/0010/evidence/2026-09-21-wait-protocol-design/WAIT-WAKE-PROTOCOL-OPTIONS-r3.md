<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wait/wake ownership protocol — revision 3

- **Status:** options only. Not a decision. Not an ADR.
- **Date:** 2026-09-21
- **Supersedes for review:** nothing. Revision 1 and revision 2 stay byte-unchanged.
- **Answers:** `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review-r2/REVIEW.md` (WE-1 through WE-18). That review is committed unchanged beside this file's commit. Verdict of that review: ready after minor revisions. This note is those revisions. It does not choose an option.
- **Baseline:** `master` at the design branch's parent `4230ecb0`. Repair3 `27fe23bf` is not the parent.
- **Does not authorize:** edits to `jvm/rts`, a repair4 branch, integration of repair3, activation of the draft, or an edit to accepted ADR 0013.

Where this note restates a rule, that restatement replaces the named sentence in revision 2. Every other normative sentence in revision 2 stands, including WD-7, the SPI return values other than the `lost` obligation below, and the option frame (Option 1 withdrawn by its author, Option 3 not a candidate, Options 2 and 4 still unchosen).

GHC citations were re-read on 2026-09-21 from `.cache/ghc-native/src`, flake input `ghc-src` `github:stable-haskell/ghc/2c2ebfa8a18a017f023d3681efc98e6731281abd`.

## What was checked and not copied from the review

The review supplies replacement text. These points differ from that text, after reading the source:

- `PerformTake` is `PrimOps.cmm:1910`, not line 1906. Line 1906 is the stack local. `tryWakeupThread` is line 1915. The unlock after the one taker is line 1924.
- Take's refill does not write into the woken putter. `PerformPut` (`PrimOps.cmm:1637-1645`, call at `:1732`) assigns `StgMVar_value` from the putter's stack, so the MVar stays FULL. The taker returns the value it captured at `:1692`. The review's phrase "writes into the woken putter" reverses that macro. The put path is the one that writes into the waiter: `PerformTake` (`:1630-1634`) stores the payload and `stg_ret_p_info` into the waiter's stack.
- `RaiseAsync.c`'s `NotBlocked` arm (`:274-284`) does not always queue. If the target is not masking it calls `raiseAsync` and returns `THROWTO_SUCCESS`. If the target is masking it calls `blockedThrowTo`. `removeFromQueues` (`:672-674`) returns immediately for `NotBlocked` and does not revoke the MVar operation. The obligation that matters is "do not undo a completed hand-off". Queue-for-the-next-safe-point is WD-10's rule for a `READY` fiber, and it is the masked arm, not the whole switch.
- The symmetry-break comment starts at `RaiseAsync.c:300`, which is 133 lines below line 167, the end of the passage revision 2 quotes. The comment text matches the review.
- `inv2` in the review's run 1 is zero on every Option 2 row, and zero on every Option 4 row that has no canceller. It is non-zero on every Option 4 row that has a canceller (`OPT4_DROP` 702499, `OPT4_RETURN` 1210750, `OPT4_GHC` 2862431). The window is structural once a canceller exists. It is not non-zero on every Option 4 row.
- `OPT2_PLAIN` matches `OPT2` on put, taken, null, duplicate, lost, ready-of-DONE, and stranded, all zero defects, over 8000 hand-offs, with and without a canceller. The double-enqueue column is not the same number. The RC-4 claim is the conservation result: removing the publication order did not make the harness fail.
- GHC's capability inbox prepends (`Messages.c:44-45`: `msg->link = inbox; inbox = msg`), which is LIFO. Goal 0008 / R2-5 require FIFO async delivery, so this protocol appends. That is a stated difference, not a citation of GHC's list direction.
- `executeMessage` re-checks the owner capability and forwards on the black-hole paths (`Messages.c:218-219` and `:288-289`). That is the migration precedent used below.

## WE-1 — `park`

Revision 2's sentence "`park` is the last action of the `BLOCK` arm" is withdrawn. The link and the `RUNNING → BLOCKED(t)` transition happen inside the blocking operation, under that structure's lock (`MVar.take` returns `Abi.BLOCK` several frames below `Dispatcher.run`). Those two placements cannot both be the definition of `park`.

> `park(fiber, blocker, edge)` is called by the fiber's own capability while it holds the blocker's guard. Before the call, the fiber is `RUNNING`, and its registers, explicit stack, and `f.next` already hold every live Haskell value (INV-STACK-003). `park` allocates the token, performs `RUNNING → BLOCKED(t)`, links the fiber into the blocker, and settles the `WaitEdge` to `BLOCKED` with that token. It returns while the guard is still held. The caller releases the guard after `park` returns, and does not hold it across the unwind to the dispatcher or across generated Haskell code (WD-4). From the return of `park` until `Dispatcher.run` returns `BLOCK` to the scheduler, the parking carrier performs no read and no write of any `Fiber` field.

Harness invariant: no `Fiber` field is touched by the parking carrier after `park` returns. A layer-2 ownership epoch can check it. `pollAsync` / `clearBlockForAsync` still run before `park`, while the fiber is `RUNNING`.

## WE-2 — what a foreign carrier may write

Revision 2 §WD-1 point 3, and the Option 4 sentence "the foreign carrier never writes the fiber", are withdrawn. `RaiseAsync.c:162-163` ("only the Capability owning the TSO may modify it") is about the `blocked_exceptions` queue, not about every field of the TSO.

> Under an ownership-plus-messages option the foreign carrier, while holding the shared object's lock, writes the target's result registers and resume `Info`, exactly as WD-3 step 1, and then posts a scheduling message. The owner applies only the state transition and the enqueue. There is no value sitting between the object lock and the owner's apply. The happens-before edge from that register write to the owner's read is the same named edge as Option 2's: the unlock of the object's lock, or the owner's later acquisition of the message that was published under that lock. Option 4's answer to WD-1 is that edge plus the inbox for scheduling. It is not "the foreign store does not exist".

Option 2 is unchanged: the register write and the state change both happen while the RTS lock is held, and the later acquisition of that lock is the acquire.

## WE-10 — resume and enqueue are one action

Revision 2 §WD-3 steps 2 and 4, left as two actions, are withdrawn as a pair. Run 2 of the review's model: when the fiber resumes by observing its own wait word, 3 double-enqueues per 6000 hand-offs; when the resume holds the guard, 0 (`model2-run1.txt`, `OPT2_RESUME_FREE` / `OPT2_RESUME_LOCKED`).

> A fiber becomes eligible to run only by being dequeued from a capability run queue. A fiber never resumes by observing its own wait word. The `READY` publication and the run-queue enqueue are one action under the guard that published `READY`.

## WE-4 — MVar hand-off

Revision 2's MVar rows that say the waker acts "after releasing the MVar lock", and invariant 8 ("`readQ` is drained on every transition to FULL"), are withdrawn. Payload and enqueue are different steps. GHC's put into an empty MVar with waiters does not transition to FULL, so invariant 8 as written never fires and would treat stranded readers as success.

> Settle the payload under the MVar lock. Enqueue after the unlock. The unlock is not the payload write.
>
> `putMVar` into an empty MVar serves every queued reader, then exactly one taker, before the lock is released. Each payload is written directly into that waiter (`PerformTake` at `PrimOps.cmm:1910`). Readers are inserted at the front of the queue (`:2041-2048`) and are served by looping (`:1919-1920`). The cell stays empty when a taker was served. The cell is filled only when no taker is queued.
>
> `takeMVar` on a full MVar with queued putters returns the current value (`:1692`) and refills the cell from the oldest putter's stack (`PerformPut` at `:1732`), so the MVar stays FULL. The putter is woken (`tryWakeupThread` at `:1739`) after that write, still before the unlock (`:1741`).
>
> Queue population: `putQ` non-empty implies FULL; `takeQ` or `readQ` non-empty implies EMPTY.

Invariant 8, replacement:

> Every `putMVar` into an empty MVar with queued waiters serves all queued readers and then exactly one taker before the lock is released. The cell is filled only if no taker is queued. `putQ` non-empty implies FULL. `takeQ` or `readQ` non-empty implies EMPTY. Hand-off among takers is FIFO.

## WE-5 — `Blocker.cancel` returning `lost`

`removed` means the fiber was unlinked and the wait did not complete. `notInterruptible` means the mask or the kind forbids unlinking. `lost` had no obligation in revision 2. Run 2: do-not-cancel lost 0 values over 6000 puts; cancel-anyway destroyed 48 (`OPT4_LOST_KEEP` / `OPT4_LOST_KILL`).

> `lost` means the blocking operation has already completed. The owner must not cancel and must not undo the hand-off. It delivers the exception as WD-10 delivers one to a `READY` fiber: queued for the next safe point. The hand-off lands. A completed hand-off is never undone.

That is `PerformTake` making the take irrevocable before `tryWakeupThread`, and `removeFromQueues`'s `NotBlocked` arm refusing to revoke the MVar operation. The unmasked `NotBlocked` arm of `throwTo` raises now; the masked arm queues. Neither undoes the take.

Harness invariant: a `cancel` that returns `lost` is followed by delivery of the value that caused the loss. One named schedule fails if the implementation cancels anyway.

## WE-3 — `postToOwner`: drain, migration, order, DONE, shutdown

Revision 2 names `postToOwner` and does not say when the owner applies a message. This section is that rule, for whichever option has an inbox. Under Option 2, `postToOwner` is a direct call under the one RTS lock and the inbox paragraphs do not apply; the DONE and shutdown obligations still do.

> The owner drains its inbox at a semantic safe point: the dispatcher loop between two blocks (ADR 0012 §5), where no unique live Haskell state exists only in Java locals or Java frames (INV-STACK-003). The drain does not run inside a block and does not run while an object lock is held (WD-4). A long-running fiber reaches that point because fuel and the block boundary already force a bounce; an owner that never reaches a drain point is a liveness failure (WE-13).
>
> If, when the message is dequeued, `Scheduler.migrate` has changed the fiber's capability (`Scheduler.java:71-76` on master), the draining capability forwards the message to the new owner and does not apply it. The precedent is `Messages.c:218-219`.
>
> The capability inbox is a FIFO append. GHC prepends (`Messages.c:44-45`); this protocol does not, because R2-5 requires FIFO async delivery. Two messages published to the same owner are applied in publish order, including a wakeup and a throwTo for the same target. The per-target blocked-exceptions queue is also FIFO and is mutated only by the owner (`RaiseAsync.c:162-163`).
>
> A `MessageWakeup` whose target is `DONE` is refused by `ready` and does not resurrect the fiber. A `MessageThrowTo` whose target is `DONE` still releases its sender (CC-4 / R3-8) and does not enqueue the target.
>
> `Scheduler.shutdown` applies or explicitly fails every undrained message before the capability stops. Dropping the inbox is not a defined outcome. A sender blocked on a throwTo is released.
>
> A queued message holds a strong `Fiber` reference. It is a scheduler root owned by the capability, classified before an inbox exists (Goal 0012, `REACHABILITY-AND-GC.md` §4). It is not `WaitEdge.EdgeClass.ADMIN_ONLY`, because dropping it would lose the wake. It is not `RESOURCE_TO_WAITER`, because the semantic wait already settled when the hand-off completed.

The layer-1 reference model includes the inbox, the forward-on-migrate rule, and the in-flight unlinked window, in the mode that corresponds to Option 4.

## WE-6 — mutual throwTo

Revision 2 has no rule for two fibers throwing to each other. GHC breaks the symmetry by message address (`RaiseAsync.c:300-308`) because both sides may lock both `MessageThrowTo` closures.

> An owner applying a message takes at most the target's current blocker lock. It does not wait on another owner's inbox, and it does not hold its own fiber's blocker lock across that call (`park` has already released it). A cycle of throwTo therefore cannot deadlock on owner locks, and GHC's address-order spin is not adopted. The blocked-exceptions queue of a target is ordered by that target's `id` if it is ever locked together with another object in the WD-4 set.

Harness scenario: two fibers, mutual throwTo, both masked, both interruptible. At quiescence each has received exactly one exception, neither is `BLOCKED`, and neither was readied after `DONE`.

## WE-7 — `threadDelay` in the threaded RTS

Revision 2's citation `GHC/Internal/Conc/POSIX.hs:125-128` and the sentence "`threadDelay` is `BlockedOnDelay`" are withdrawn for the threaded RTS. That file's header at lines 16-18 says it is the Windows I/O manager. The lines themselves do describe `registerDelay` writing a `TVar`; the conclusion for `registerDelay` stands, the source path does not.

> In the threaded RTS, `threadDelay` is a timer-manager registration plus a `takeMVar` (`GHC/Internal/Event/Thread.hs:74-79`). `why_blocked` is `BlockedOnMVar`, not `BlockedOnDelay`. `registerDelay` (`:87-92`) is a timer-manager registration plus `atomically $ writeTVar t True`. `BlockedOnDelay` is the non-threaded `delay#` path; `RaiseAsync.c:714-716` handles it with `syncDelayCancel` and comments that it is only used by some I/O managers. The JVM RTS has no threaded/non-threaded split. It implements the threaded shape: one wait, and that wait is an ordinary MVar or STM wait. There is no fiber-attached timer edge. `timeout` remains a timer-manager worker that calls throwTo (WD-5), on both of base's paths.

## WE-8 — who carries `id`

The `AtomicLong` order key is a sound total order. It is not required on every lockable.

> `id` is required on `TVar`, because an STM commit holds N `commitLock`s together and those are the locks that can be held simultaneously (WD-4). A single lock that is never held with another lock in the table does not need an order key against the TVars. One shared `AtomicLong` may still mint every `id`; that is one contended increment on the allocation path. Goal 0018 may stripe it with per-capability high bits. This note does not require the stripe now.

## WE-9 — one token

`WaitEdge.cancelToken` is a `final long` (`WaitEdge.java:35`). Revision 2's wait-word token is object identity. They cannot be compared.

> The `WaitEdge` is the sole carrier of the token. When an option has a wait word, `BLOCKED(t)` stores that edge (object identity). The `long` field is not the protocol token; an implementation removes it or stops comparing it. Edge kinds this protocol adds, tied to Goal 0010 AC8: `MVAR` (the enum value exists and is commented reserved), `BLACK_HOLE`, and `THROWTO_SENDER`. `STM_RETRY`, `TIMER`, `NIO`, and `BOUND_PARK` already exist. `STABLE_PTR` is unchanged and is not given a new meaning here.

## WE-11 — lock-interior properties are not layer-2 seams

`park` and `postToOwner` remain the only preemption seams. A scheduler that preempts only there cannot interleave two threads inside a locked region. CC-15, CC-16, and R3-12 live there (`StmTxn.lockRec` on master locks in `identityHashCode` order; `wakeDeferred` runs before those locks unwind). They are not layer-2 tests.

> Lock order and lock-hold width are a static check plus a targeted stress, not a third production seam. The check asserts that locks in the WD-4 set are acquired in increasing `id`, and that `ready` and `postToOwner` are not invoked while an object lock is held. The stress uses the memory-order plants ADR 0013 §5 already defines (invariant 10). Layer 1 has a scenario of two transactions over a shared TVar pair. A green run under one global lock does not discharge RC-4: `OPT2_PLAIN` produced the same conservation zeros as the ordered Option 2 run.

Whoever writes the harness re-reads WE-5 and WE-11 before the first harness commit. The draft's pre-execution gate says so.

## WE-12 — `advanceVirtual` and NIO ingress

Timer fire and NIO readiness are not preemption seams. They are ingress the harness calls directly: `TimerService.advanceVirtual` (`TimerService.java:73-78`, already in production for Goal 0010 AC5) and `NioWait.signal` / `poll`. The prohibition on `beforeX` / `duringX` test hooks does not delete `advanceVirtual`. CC-10's two-signal scenario drives `signal` / `poll`. It does not require a new production field.

## Invariants replaced

These replace revision 2's invariants 2, 8, and 12. Invariant 8's text is in WE-4.

2. A fiber linked into a wait structure is `BLOCKED(t)` for that structure. A fiber in `READY`, `RUNNING`, or `DONE` is not linked. Under Option 4 a fiber may be `BLOCKED(t)` and unlinked only while the scheduling message for that hand-off has not yet been applied. That window is not "readied while still linked". Revision 2's biconditional ("in a wait structure iff `BLOCKED`") is false in that window and is withdrawn. The R3-2 schedule still fails a fiber marked `READY` while its MVar link remains.

12. At quiescence, no fiber is `BLOCKED` on a wait whose satisfying event has already occurred. This is the option-neutral liveness bound, and it is the one a bounded-preemption schedule can check. It assumes a fair schedule only for the Option 4 strengthening: under a fair scheduler that reaches a drain point, a parked fiber becomes `READY` within the number of messages already in the owner's inbox when the satisfying message is published, plus one. Bounded-preemption exploration does not use that strengthening, because its schedule is adversarial. The fair-schedule assumption is this sentence and no other.

## WE-13 through WE-18

- **WE-14.** The id-to-invariant map is the third column of the revision 3 draft's ledger, one row per id, including deferred ids. The eleven-row table in revision 2 is not that map.
- **WE-15.** The draft's required outcomes and AC2 are quote-fixed in revision 3 of the draft. This note does not make an owner, an inbox, or the inbox bound a required outcome.
- **WE-16.** `docs/research/review-2026-09-21/03-rts-core.md` defines RC-1 through RC-22. RC-20, RC-21, and RC-22 are in the revision 3 ledger. None of the three is a wait/wake defect. RC-21 is a `Fiber.grow` defect and stays deferred.
- **WE-17.** The grep for `beforeX` / `duringX` stays a tripwire. The rule is structural: no production class has a mutable static, or a public mutable instance field, whose only writer is a test. The fresh adversarial review of the implementation is responsible for that rule. `advanceVirtual` is not such a field (WE-12).
- **WE-18.** Goal 0008's deliverable "Differential corpus for `throwTo`-relevant outcomes, noDuplicate/unsafePerformIO, black holes, stack capture, competing requests, and non-allocating loops" is named in the draft's pre-execution gate. It is unmet. Deferring the differential to Goal 0013 does not erase the deliverable line.

Layer 1 compares traces by inclusion: a layer-2 trace for a schedule id must be one of the traces the reference model allows for that id, including abort, retry, wake, cancel, and throwTo. That is not linearizability against a commit-only sequential spec. Each deterministic scenario reports how many seam crossings the preemption bound explored. DPOR is optional and is not an activation requirement.

## Reviewer inputs, not a decision

Two recommendations exist. This note adopts neither.

- Reviewer 1, recorded in revision 2: keep the ownership model; implement under Option 2 first; record Option 4 as the target; one `postToOwner` funnel; defer lock granularity to Goal 0018. That reviewer's strongest objection to its own recommendation is that a global lock hides JMM failures (RC-4).
- Reviewer 2, the revision 2 review §6: keep the ownership model; use Option 4's fiber rules from the start (one owning capability, cross-capability scheduling by message); permit Option 2's single lock only as the first implementation of the object locks in the WD-4 table. The reason it gives is that the `BLOCKED`-but-unlinked window and the `lost` obligation are invisible under Option 2 and change the state machine, and that ledger row RC-4 says a global lock is not accepted as the publication proof, which Goal 0009 AC5 also says ("without Java monitor behavior becoming an accidental public guarantee"). That reviewer's strongest objection to its own recommendation is that an inbox adds message allocation, message lifetime, a drain point, migration forwarding, and a shutdown rule, five surfaces that fix no current ledger defect, in a runtime whose scheduler is one thread plus `BoundThread`.

Option 1 stays withdrawn by its author. Option 3 stays not a candidate. Choosing Option 2 as the whole protocol would leave RC-4 open unless the operator strikes that row, in writing, before activation. Choosing reviewer 2's split does not strike RC-4, and it requires WE-3 to be implemented, not only written.

## What this note does not do

- It does not choose an option.
- It does not amend ADR 0013, register a goal, or patch `jvm/rts`.
- It does not treat either reviewer's recommendation as an operator decision.
