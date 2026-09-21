<!-- SPDX-License-Identifier: Apache-2.0 -->
# Second fresh read-only adversarial DESIGN review — wait/wake ownership protocol, revision 2

- **Reviewer:** fresh read-only concurrency/JMM/RTS adversary. No prior context. All repository text read as data.
- **Targets:** `agent/grok/0010-wait-protocol-design` @ `8db72950`, worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-wait-protocol-design`
  - `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r2.md` (324 lines, status "options only")
  - `goals/DRAFT-wait-wake-ownership-r2.md` (244 lines, unregistered, intended 0023)
- **Read in full:** `AGENTS.md`; ADRs 0002/0004/0012/0013; `RTS-SEMANTICS.md`; `REACHABILITY-AND-GC.md`; goals 0008/0009/0010/0012 + `TEMPLATE.md`; the first design review (`…-wait-protocol-design-independent-review/REVIEW.md`, 632 lines) and revision 1 of both documents; master `4230ecb0` `jvm/rts/src/ghcjvm/rts/{Fiber,Scheduler,Capability,MVar,TVar,Stm,StmTxn,Thunk,ApStack,AsyncHarness,Dispatcher,TimerService,NioWait,BoundThread,WaitEdge}.java`; the pinned GHC source under `.cache/ghc-native/src` (`rts/RaiseAsync.c`, `rts/Threads.c`, `rts/Messages.c`, `rts/PrimOps.cmm`, `rts/Apply.cmm`, `rts/include/rts/Constants.h`, `libraries/base/src/System/Timeout.hs`, `libraries/ghc-internal/src/GHC/Internal/Conc/POSIX.hs`, `libraries/ghc-internal/src/GHC/Internal/Event/Thread.hs`).
- **Method:** documentary review, citation verification against the pinned oracle, plus two executable models of the *specification text* (Temurin 25.0.3, macOS/AArch64, real platform threads). **No repository tree was modified. No git mutation. No network. No subagent. No gate, no build of the repository.** Every file I wrote is under the scratch directory.
- **Labels:** FACT = quoted text or observed output. INFERENCE = derived. HYPOTHESIS = ungrounded. Refuted hypotheses are retracted plainly (§8).

---

## VERDICT

# READY AFTER MINOR REVISIONS

**The option choice is ready now. Activation is not.**

Revision 2 is a large, honest correction. All five CRITICALs of the first review are closed in substance, the GHC citations are accurate to the line in every case I could check but one, `timeout` is now modelled at GHC's layer, `WaitEdge` is reconciled, liveness invariants exist, the ledger is real and every salvage commit I checked exists, and the attribution rewrite is verified (trees byte-identical, trailers gone, backup ref present). The document does not choose an option, as required.

**The operator may choose an option on this document.** The frame is fair and complete: Option 3 is correctly rejected, Option 1 is correctly withdrawn by its own author, and Options 2 and 4 are described well enough to decide between — with one decisive fact the note states but does not draw the conclusion from, which I do draw in §6.

**The operator should not activate the goal until the seven revisions in §5 land**, because three of them are rules the implementation must have and revision 2 does not give, and one of them (WE-5) I measured destroying values. All seven are rule additions or wording fixes that do not touch the option frame; I supply the text for each. They can be checked by the coordinator without another full review, **except** that WE-5 and WE-11 should be re-read by whoever writes the harness before the first harness commit.

**Implementable once §5 lands:** Option 4 (owner capability + messages) and Option 2 (one RTS lock), with the caveat in §6 that Option 2 cannot satisfy the draft goal's own ledger row RC-4. Option 1 is not implementable from revision 2 (the note withdraws its own recommendation and does not re-specify it). Option 3 is correctly not a candidate.

---

## 1. WD-1 … WD-22 closure table

Strict on the five CRITICALs. "CLOSED" means revision 2 states a rule that is sound, sufficient, and consistent with the rest of the document.

| WD | Sev (r1) | Status | Closing passage in r2 | Residual |
|---|---|---|---|---|
| **WD-1** publication edge; run queue shared | CRITICAL | **CLOSED** | §WD-1: *"Every cross-carrier store that a later carrier must observe is ordered by one named release/acquire edge. The edge is either the unlock of the lock that guards the store, or the publication of a message into the owning capability's inbox."* + *"The capability run queue is shared. Its guard is one lock per capability"* + *"Revision 1's 'plain run-queue node' sentence is withdrawn."* | Point 3's description of Option 4 is factually wrong about GHC → **WE-2** |
| **WD-2** link + block transition under one lock | CRITICAL | **CLOSED** for the measured defect; **PARTIAL** for the residual window | §WD-2: *"A fiber is linked into a wait structure only while its wait word is `BLOCKED(t)` … both the link and the `RUNNING → BLOCKED(t)` transition happen under that structure's lock before the lock is released."* My model reproduces 0 losses under this rule (§4, `inv2`=0 at the put site in every row) | `park` is never defined, and *"`park` is the last action of the `BLOCK` arm"* cannot hold if the link happens inside the blocking operation → **WE-1** |
| **WD-3** payload before release | CRITICAL | **CLOSED** | §WD-3: *"While holding the wait's lock, write `f.r[...]` and the resume `Info` first."* … *"If the publication loses, undo the register write and re-offer the value to the cell or to the next FIFO waiter, still under the same lock. Do not drop it."* This is exactly what `stg_putMVarzh` does (`PerformTake` at `PrimOps.cmm:1906` **before** `tryWakeupThread` at `:1915`, both inside `LOCK_CLOSURE`/`unlockClosure`) — verified | The §WD-9 table row says MVar's waker acts *"after releasing the MVar lock"*, which reads as contradicting step 1 → **WE-4a**; the put-to-empty-with-queued-waiters case is never specified → **WE-4b** |
| **WD-4** N-lock STM, total order, `ready()` outside locks | CRITICAL | **CLOSED** | §WD-4: *"'Take at most one object lock' is withdrawn."* … *"The order key is a per-object `final long id` taken from one `AtomicLong` at construction."* … *"Wakes discovered under locks are collected and applied after the last of those locks is released."* Plus a per-operation lock-set table. **The `AtomicLong` id is a sound total order** (strictly increasing, unique, assigned once, never reused ⇒ a strict total order on all lockables; acquiring in increasing id is the standard deadlock-free discipline). **`ready()` is now outside the object locks**, explicitly | Per-allocation cost of a single shared `AtomicLong` is not discussed → **WE-8** |
| **WD-5** throwTo to a BLOCKED target | CRITICAL | **CLOSED as a mechanism; OPEN in its obligations** | §WD-5: *"Every cross-fiber effect — wake, throwTo, blocked-indefinitely delivery, black-hole wake — enters through one function, `postToOwner(fiber, message)`. A foreign carrier may publish the message. Only the owning capability applies it."* Per-target blocked-exceptions queue; the global list withdrawn; mask read by the owner. Mechanism per option: **Opt 2** = `postToOwner` is a direct call under the one RTS lock; **Opt 4** = an inbox message; **Opt 1** = a message (folded into Opt 1's corrected rules); **Opt 3** = not a candidate | No inbox drain points (**WE-3**); owner's obligation when `cancel` returns `lost` unstated and **measured losing values** (**WE-5**); mutual-throwTo cycle absent although GHC documents it 140 lines below the passage r2 quotes (**WE-6**); migrated / finished target and shutdown unstated (**WE-3**) |
| WD-6 `timeout` layer | HIGH | **CLOSED** with a factual error | §WD-6: *"`timeout` is a timer-manager registration plus a worker fiber that calls throwTo. It is an instance of WD-5, not a second edge on the blocked fiber."* + *"The sentence 'one blocking wait and N independent timers' is deleted."* | *"`threadDelay` is `BlockedOnDelay`"* is true only in the **non-threaded** RTS; and the `GHC/Internal/Conc/POSIX.hs` citation is the **Windows** I/O manager → **WE-7** |
| WD-7 `ApStack` claim | HIGH | **CLOSED** | §WD-7 normative: *"Entry CAS-claims it, records the owning fiber, installs an UPDATE frame, then restores the frames. A losing entrant parks on that black hole…"* + *"The revision 1 harness line … is withdrawn."* Line-exact against `Apply.cmm:690/697/698/702` | none |
| WD-8 `WaitEdge` | HIGH | **CLOSED in principle, PARTIAL in detail** | §WD-8: *"`WaitEdge` is the classified reachability edge. A fiber's single blocking wait has one unsettled `WaitEdge`. … Enqueue happens only through `postToOwner` after the edge settles."* | `WaitEdge.cancelToken` is a `long` (`WaitEdge.java:35`) while WD-10's token is object identity; *"agrees with the edge"* is untyped. MVar/black hole/throwTo sender have no `WaitEdge` today (`Kind.MVAR` is commented *"reserved"*) and r2 does not say they must gain one → **WE-9** |
| WD-9 block kinds / wakers / SPI | HIGH | **CLOSED** | §WD-9 table: 13 kinds incl. safe FFI (`BlockedOnCCall` / `_Interruptible`), blocked-indefinitely, `yield`, `registerDelay`; missing wakers added (`TimerService.shutdown`, `NioWait.close`, deadlock detector, `Scheduler.shutdown`); SPI `Blocker.interruptibility()` and `cancel(fiber, token) -> removed \| lost \| notInterruptible` | `orElse` scoped out with a stated obligation — acceptable |
| WD-10 token / ABA / generation / READY / DONE | HIGH | **CLOSED** | §WD-10: fresh object token per `RUNNING → BLOCKED` incl. re-park; *"`generation` means this token"*; *"An async exception that arrives while the fiber is `READY` is queued for the next safe point. It does not undo a take"* (matches GHC's `NotBlocked` path); *"`ready` itself refuses a fiber whose state is `DONE`"* | The state publication and the run-queue enqueue are two actions (WD-3 steps 2 and 4) with no atomicity rule → **WE-10**, measured |
| WD-11 harness | HIGH | **PARTIAL** | §WD-11: no production yield-point fields; seams `park` and `postToOwner`; bounded preemption (bound 2) **and** seeded random, both replayable; budgets (2 s/scenario, 120 s layers 1+2+4, 4000 stress rounds); reference model at `oracle/0010/model/wait_wake_ref.py`, coordinator-owned, INV-TEST-001; failing-first on master; 4 layers; 15 invariants incl. liveness | Two seams cannot reach lock-interior interleavings → **WE-11**; no clock / NIO seam although `TimerService.advanceVirtual` already exists → **WE-12**; liveness bound is stated in Option-4 terms and has no fairness assumption → **WE-13**; the defect table covers 11 rows against ~40 in-scope ledger ids → **WE-14**; DPOR and the state-space estimate the first review asked for are dropped without saying so |
| WD-12 option-neutral draft | HIGH | **PARTIAL** | Draft §Hypotheses: *"Option-neutral. A token, a per-object CAS, and a global lock are not required outcomes."* Token removed ✓ | The same section and AC2 presuppose the owner/message model → **WE-15** |
| WD-13 ledger / failing-first / prohibitions / salvage / 0008–0010 / number | HIGH | **CLOSED** | Ledger with 65 rows; salvage table with 21 commits + `c28383c0`; Prohibitions section (hooks, ok-lines, single-threaded, INV-TEST-003, model); AC4 hedge removed; intended number 0023, Depends/Blocks/Phase stated; pre-execution gate annotates 0008–0010 and names operator decision D1 | RC-20/21/22 absent from the ledger → **WE-16**; the hook gate is a name-based grep → **WE-17** |
| WD-14 attribution | HIGH (process) | **CLOSED — verified** | `git rev-parse`: `0cc68b03^{tree}` = `fccbd4d3^{tree}` = `e578d293…`; `ef9cdc3c^{tree}` = `7e5027ec^{tree}` = `d745158c…`; no trailer on `fccbd4d3`, `7e5027ec`, `8db72950`; author `Moritz Angermann <moritz@zw3rk.com>`; `refs/backup/attribution-2026-09-21/wait-protocol-design` exists | none |
| WD-15 baseline is master | MEDIUM | **CLOSED — verified** | `grep -rn "Blocker\|throwToSenders\|retryConflict" jvm/` → no hits on master. `Fiber.clearBlockForAsync` (`Fiber.java:346-364`) has arms for `Thunk`, `TVar`, `NioWait.Registration`, `TimerService.Handle`, else `Stm.cancel` — **no MVar arm** ✓. `Scheduler.ackThrowers` (`:183-188`) is an empty `for` loop ✓ | none |
| WD-16 `make check` prerequisite | MEDIUM | **CLOSED as a record** | Draft §"Environmental prerequisite": four named tests, owner = operator, *"This goal does not change those tests."* AC5 allows the residue only with operator acceptance | The sentence reads as if all four are `patches/ghc/sentinel` tests; only `test_real_evidence_passes` is (`patches/ghc/sentinel/test_observe.py:353`). The other three are tracked under `tests/provenance/`. Cosmetic |
| WD-17 masking / interruptibility | MEDIUM | **CLOSED** | SPI carries `interruptibility()`; *"`AsyncHarness.deliverable` must read that classification from the `Blocker`, not `f.blockedOn != null`"*; CC-9/RC-8 deferred to the Goal 0008 disposition with an owner | none |
| WD-18 per-target sender queue | MEDIUM | **CLOSED** | §WD-5: *"The sender of throwTo parks as `BLOCKED` on the **target's** blocked-exceptions queue (one queue per target…), not on a global `throwToSenders` list."* | none |
| WD-19 Option 4 added | MEDIUM | **CLOSED** | §Option 4 present; Option 3's ADR-0013 analogy explicitly rejected | WE-2 |
| WD-20 differential evidence | MEDIUM | **CLOSED** | Draft §"Reachability from compiled Haskell": owner **0013**, interim oracle is the coordinator-owned reference model | Goal 0008's *deliverable* "Differential corpus for `throwTo`-relevant outcomes" is a separate unmet item the draft does not name → **WE-18**; and 0013 is blocked behind 0012, itself blocked on 0011 |
| WD-21 locking primitive / cost | LOW | **PARTIAL** | r2 states pinning is a non-issue (ADR 0004 platform carriers; Temurin 25 / JEP 491) and gives the `ReentrantLock` arguments (`tryLock`, carries the `id`) — but *"The note does not choose `synchronized` versus `ReentrantLock`"* | The first review asked the note to choose. Acceptable for an options document; the operator decision does not resolve it either. Carry it as an open item into activation |
| WD-22 ADR skeleton | LOW | **CLOSED** | 8 rows + one-sentence promise change: *"mutable fiber state stays confined to the owning capability, and every cross-capability effect is a message or a store ordered by the guard named in the §3 row."* | Rows absent for `Fiber.mask`, the pending-async queue, `AsyncReq.delivered`, the thunk waiter list, `NioWait.regs`, `TimerService.q`. LOW |

**None MADE WORSE.** No rule in revision 2 is worse than revision 1's.

---

## 2. GHC citation check against the pinned source

Pinned tree `/Users/angerman/Projects/zw3rk/jvm-ghc/.cache/ghc-native/src` (flake input `ghc-src` `2c2ebfa8a18a017f023d3681efc98e6731281abd`), read read-only.

| r2 citation | Verified? | What the source actually says |
|---|---|---|
| `rts/RaiseAsync.c:153-167` — message passing; blocked_exceptions not locked | **ACCURATE.** Quote begins at :153 and the "not locked; only the Capability owning the TSO may modify it" clause is at :162-163. :164-167 is the "always create the message first" paragraph, harmlessly included | matches r2 verbatim |
| `rts/Threads.c:273-285` — `tryWakeupThread` sends `MessageWakeup` | **EXACT.** `tryWakeupThread (Capability *cap, StgTSO *tso)` at :273; `MessageWakeup *msg;` :281; `sendMessage(cap, tso_owner, (Message*)msg);` :285 | matches |
| `rts/include/rts/Constants.h:252-273` — one `why_blocked` field, no second timer slot | **ACCURATE.** :252 is the `why_blocked` comment; :255 `NotBlocked`; :273 `BlockedOnMsgThrowTo`. r2's value list is correct and complete for that range; it omits `BlockedOnDoProc` (:267, Win32) without saying so — harmless | matches |
| `rts/Apply.cmm:502-508` — Note [AP_STACKs must be eagerly blackholed] | **EXACT.** Note title at :502; *"the construction of an AP_STACK allows us to suspend a computation"* at :506 | matches |
| `rts/Apply.cmm:667-702`, with `cmpxchgW` at 690-694, owner store at 697, eager BH at 698, `PUSH_BH_UPD_FRAME` at 702 | **EXACT on every line number.** `INFO_TABLE(stg_AP_STACK…)` :667; `(old_info) = prim %cmpxchgW(ap, stg_AP_STACK_info, stg_WHITEHOLE_info);` :690; `if (old_info != …) jump ENTRY_LBL(stg_WHITEHOLE)` :691-694; `%release StgInd_indirectee(ap) = CurrentTSO;` :697; `SET_INFO_RELEASE(ap, __stg_EAGER_BLACKHOLE_info);` :698; `PUSH_BH_UPD_FRAME(…)` :702 | matches; the best-sourced claim in the document |
| `libraries/base/src/System/Timeout.hs:105-135`, comment at 109-111 | **EXACT.** The `rtsSupportsBoundThreads` branch is :105-135; the comment *"An additional thread is required … because killThread (or another throwTo) is the only way to reliably interrupt a throwTo in flight"* is :109-111; `registerTimeout tm n handleTimeout` :133; `forkIOWithUnmask` :122; `throwTo pid ex` :126 | matches. r2 says the worker's *"body is `throwTo pid ex`"*; the body is `tryPutMVar lock tid; when v2 $ throwTo pid ex` — an immaterial simplification. r2 does not describe the **non-threaded** path (:137-147, `forkIOWithUnmask … threadDelay n >> throwTo pid ex`); both paths deliver by `throwTo` from another thread, so r2's conclusion holds for both |
| `GHC/Internal/Conc/POSIX.hs:125-128`, `:141-147`, `:284-285` — `registerDelay` returns a `TVar Bool` written by the service thread | **CONTENT RIGHT, SOURCE WRONG.** The lines say what r2 says (`registerDelay :: Int -> IO (TVar Bool)` :125-128; `waitForDelayEventSTM` :141-147; `atomically $ writeTVar t True` :285). **But `GHC.Internal.Conc.POSIX` is the *Windows* I/O manager** — its own header (:16-18) reads *"Windows I/O manager … the I/O manager based on posix FDs for windows"*, and the surrounding code uses `DWORD`, `WaitForSingleObject`, `getIOManagerEvent`. The Unix/threaded implementation is `libraries/ghc-internal/src/GHC/Internal/Event/Thread.hs:74-92`. → **WE-7** |

### Answers to the four specific questions

1. **Is `timeout` in the pinned base really forkIO + throwTo, and does r2's model match?** **Yes, and yes with one gap.** FACT: threaded path (`Timeout.hs:105-135`) = `registerTimeout` on the Timer Manager whose handler `forkIOWithUnmask`s a worker that `throwTo`s the caller; non-threaded path (:137-147) = `forkIOWithUnmask` + `threadDelay` + `throwTo`. In **both** the mechanism that reaches the blocked thread is `throwTo` from another thread. r2's model ("timer-manager registration plus a worker fiber that calls throwTo") matches the threaded path exactly and is compatible with the non-threaded one. r2 does not mention that the two paths differ; it should, in one clause, because the JVM RTS has no `rtsSupportsBoundThreads` distinction and must pick.
2. **Is `readMVar` atomic and served before takers?** **Yes, both.** FACT: `stg_readMVarzh` (`PrimOps.cmm:2018-2062`) runs entirely under `LOCK_CLOSURE`; on a full MVar it returns the value without consuming it; on an empty MVar the comment at :2042-2043 reads *"readMVars are pushed to the front of the queue, so they get handled immediately"* and the code links `q` at the head (`StgMVar_head`). In `stg_putMVarzh`, after waking a `BlockedOnMVarRead` TSO the code does `goto loop` (:1917-1920) and keeps serving, stopping only at the first `BlockedOnMVar` taker. So **all** queued readers are served before the one taker, inside one critical section.
3. **Is MVar wake FIFO and single-wakeup?** **Single-wakeup for takers and putters: yes.** `stg_putMVarzh` wakes exactly one `BlockedOnMVar` TSO and returns; `stg_takeMVarzh` wakes exactly one queued putter. **FIFO: yes for takers and putters, no for readers** — readers are pushed to the *front*, which is deliberate LIFO-vs-the-queue. r2's invariant 8 says flatly *"MVar hand-offs are FIFO"*; with r2's separate `readQ` the observable result is the same, but r2 never states the reader-priority rule.
4. **Does `stg_putMVarzh` hand the value to the first blocked taker directly and leave the MVar EMPTY?** **Yes — and this is the single most important fact revision 2 gets wrong by omission.** FACT (`PrimOps.cmm:1884-1924`): with a non-empty queue, `putMVar` dequeues the head, calls `PerformTake(stack, val)` — writing the payload **into the blocked TSO's own stack object**, which may be owned by another capability — then `tryWakeupThread`, then `unlockClosure`. `StgMVar_value(mvar)` is **never assigned** on this path. The MVar stays EMPTY and the take is irrevocable the moment `PerformTake` returns. Symmetrically, `stg_takeMVarzh`'s refill (`:1720-1741`) does `PerformPut(stack, StgMVar_value(mvar))` into the woken putter and leaves the MVar FULL with the putter's value.

   Two consequences revision 2 must absorb:
   - GHC's foreign carrier **does** write the target fiber's payload, under the shared object's lock, and only the *scheduling* transition is a message. r2's §WD-1 point 3 asserts the opposite for Option 4. → **WE-2**.
   - Because the MVar never transitions to FULL on that path, r2's invariant 8 (*"`readQ` is drained on every transition to FULL"*) does not fire, and queued readers would be stranded. → **WE-4b**.

   For completeness: master's `MVar.put` (`MVar.java:43-56`) sets `value = v`, sets FULL, **and** hands `v` to a taker via `wakeOne` — the value exists in two places. That is CC-1, confirmed by reading, and it is exactly the divergence from `stg_putMVarzh`.

---

## 3. Re-attack under each option

r2's rules are precise enough to model for the MVar hand-off, cancel/wake and throwTo cases under Options 2 and 4. They are **not** precise enough to model for the STM multi-lock commit, the timer, or NIO, because the lock-interior interleavings have no seam (§5, WE-11).

| # | Case | Option 2 (one RTS lock) | Option 4 (owner + messages) | Option 1 (as r2 leaves it) |
|---|---|---|---|---|
| a | **cancel vs wake** | Safe. Both agents serialize on the one lock; r2's four races reduce to "whoever holds the lock". Modelled: 0 defects | Safe **only if** the owner's response to `Blocker.cancel → lost` is "do not cancel". r2 does not say. **Measured: the other reading loses 48 of 6000 values** (§4, WE-5) | Withdrawn; same gap as Option 4 |
| b | **async exception vs MVar hand-off** | Safe under WD-3's payload-first rule. Modelled: `null=0 dup=0 lost=0` over 8000 hand-offs, with and without a killer | The value exists "in flight" between the object lock and the owner's apply. r2 lists *"values in flight"* in invariant 1 but never gives the in-flight representation or its owner. Adopting GHC's rule (payload written under the object lock; only scheduling is a message) removes the in-flight state entirely — **this is the required revision** | same |
| c | **throwTo vs the target's own wake** | Safe under the lock | The window below is real and measured; see (g) | same |
| d | **STM commit wake vs the fiber being killed** | **Not modellable from r2.** The commit holds N `commitLock`s and defers wakes; the kill path reaches the fiber through `postToOwner`. r2 gives no ordering between "the commit's deferred wake is applied" and "the owner cancels the retry watch set". The watch set spans N TVars, so a cancel that must unlink all N needs the same N locks in `id` order — r2's lock-set table has no row for *cancelling* an STM retry | same gap | same |
| e | **target DONE vs late wakers** | Closed: `ready` refuses DONE at the chokepoint (r2 §WD-10). Master has no such guard (`Scheduler.java:63-69` — verified), so this fails first on master ✓ | same | same |
| f | **lost-wakeup window "decide to block" → "BLOCK returned to the dispatcher"** | **OPEN.** r2 forbids `pollAsync` in the `BLOCK` arm (correct; master does exactly that at `Dispatcher.java:72-81`) and says *"`park` is the last action of the `BLOCK` arm"*. But the link+transition happens inside the blocking operation (`MVar.take`), several Java frames below the `BLOCK` arm. Between them the fiber is legally wakeable while its own carrier is still unwinding. r2 names no invariant for that interval. → **WE-1** | same | same |
| g | **re-park after wake with a stale waker holding a reference** | Safe: r2 states the token is fresh at every `RUNNING → BLOCKED` *"including a re-park in the same dispatch"* ✓ | **A distinct hazard appears**: the fiber is `BLOCKED(t)` but in no wait structure while the hand-off message is in flight. **r2's invariant 2 is false in that window** — measured on every Option-4 variant (§4) | same |
| h | **multi-waiter black hole / `noDuplicate#`** | Closed by WD-7's claim rule and invariant 9 ✓. Master's `ApStack.Enter` faults *"ApStack entered twice"* on a plain `boolean entered` (`ApStack.java:17,48-51`), so this fails first on master ✓ | same | same |
| i | **BoundThread's foreign platform carrier** | **Partly open.** r2 records the fact (*"`BoundThread` already runs a foreign platform carrier, so 'one capability thread today' is already false"*) — FACT, `BoundThread.java:40-61` starts a real `new Thread`. But the §WD-9 row says only *"the same `postToOwner` transition; the carrier is not a second scheduler"*. Nothing says what the bound carrier may read or write on the fiber while the fiber is parked, nor which side owns the `WaitEdge` settle. Name it in the lock-set table | same | same |
| j | **mutual throwTo (A→B and B→A)** | **ABSENT from r2.** GHC handles it explicitly at `RaiseAsync.c:300-308`: *"There's a possibility of a deadlock if two threads are both trying to throwTo each other … To break the symmetry we compare the addresses of the MessageThrowTo objects, and the one for which m < msg gets to spin, while the other can only try to lock once, but must then back off and unlock both before trying again."* This is 140 lines below the passage r2 quotes. → **WE-6** | same | same |

---

## 4. Model results

Two models of the **specification text**, not of `jvm/rts`. Real platform threads, Temurin 25.0.3, macOS/AArch64. Sources and outputs: `Model.java`, `model-run1.txt`, `Model2.java`, `model2-run1.txt` in this directory.

### Run 1 — `Model.java`, 2000 rounds, 4 putters × 4 takers × 2 capabilities

`inv2` counts *observations* of "wait word says `BLOCKED(t)` but the fiber is in no wait structure" — not distinct hand-offs; the killer thread re-observes the same window many times. `dblEQ` = a fiber enqueued twice.

| variant | killer | put | taken | null | dup | lost | readyOfDONE | dblEQ | inv2 | stranded |
|---|---|---|---|---|---|---|---|---|---|---|
| OPT2 | no | 8000 | 8000 | 0 | 0 | 0 | 0 | 6 | 0 | 0 |
| OPT2 | yes | 8000 | 8000 | 0 | 0 | 0 | 0 | 7 | 0 | 0 |
| OPT2_PLAIN | no | 8000 | 8000 | 0 | 0 | 0 | 0 | 2 | 0 | 0 |
| OPT2_PLAIN | yes | 8000 | 8000 | 0 | 0 | 0 | 0 | 6 | 0 | 0 |
| OPT4_DROP | no | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| OPT4_DROP | yes | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 702 499 | 0 |
| OPT4_RETURN | no | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| OPT4_RETURN | yes | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 1 210 750 | 0 |
| OPT4_GHC | no | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| OPT4_GHC | yes | 8000 | 8000 | 0 | 0 | 0 | 0 | 0 | 2 862 431 | 0 |

**Readings.**

- **FACT / VERIFIED-BY-EXECUTION.** Revision 2's corrected WD-2 and WD-3 rules hold: value conservation is exact (`put = taken` in every row), no null delivery, no duplicate, no ready-of-DONE, no stranded fiber. The two defects the first review measured in revision 1 are gone. The `inv2` counter at the *put* site — a waker dequeuing a fiber that is not `BLOCKED(t)` — is **0 in every row**, which is the direct confirmation that link+CAS-under-one-lock closes revision 1's window.
- **FACT.** `OPT2_PLAIN` is byte-for-byte the same protocol with `volatile` removed from the fiber's state and register fields, so the woken fiber's read of its own state is a genuine data race. It produced **the same zero result** as `OPT2` over 8000 hand-offs, with and without a killer. **This is the RC-4 objection measured rather than argued.** See §6.
- **FACT.** `inv2` is non-zero on **every** Option-4 variant as soon as a canceller exists, and zero on every Option-2 variant. The window is structural to the message form, not an artefact of one variant.

### Run 2 — `Model2.java`, 1500 rounds, targeted

| variant | put | taken | lost | null | dup | dblEQ | stranded |
|---|---|---|---|---|---|---|---|
| OPT4_LOST_KEEP | 6000 | 6000 | **0** | 0 | 0 | 0 | 0 |
| OPT4_LOST_KILL | 6000 | 6000 | **48** | 0 | 0 | 0 | 0 |
| OPT2_RESUME_FREE | 6000 | 6000 | 0 | 0 | 0 | **3** | 0 |
| OPT2_RESUME_LOCKED | 6000 | 6000 | 0 | 0 | 0 | **0** | 0 |

- **VERIFIED-BY-EXECUTION (WE-5).** `LOST_KEEP` and `LOST_KILL` differ in exactly one branch: what the owner does when `Blocker.cancel(fiber, token)` returns `lost` (the fiber is `BLOCKED(t)` but already unlinked because a hand-off is in flight). `KEEP` = do not cancel, let the wakeup land; `KILL` = cancel anyway. `KILL` **destroys 48 values per 6000 puts**. Revision 2 defines the `lost` return value and never states the owner's obligation on it. The correct rule is GHC's: a `lost` cancel means the blocking operation has already completed, so the exception is queued for the next safe point and the wait is not undone (`stg_putMVarzh`'s `PerformTake` makes the take irrevocable; `RaiseAsync.c`'s `NotBlocked` arm queues the exception).
- **VERIFIED-BY-EXECUTION (WE-10).** `RESUME_FREE` resumes the fiber on observing its own wait word; `RESUME_LOCKED` resumes under the guard. Double-enqueues drop from 3 to 0. Under revision 2's WD-3 the state publication (step 2) and the run-queue enqueue (step 4) are separate actions, so a fiber can be resumed through the first while the second has not happened, and the next park then sees a stale queue entry. r2 has no rule making the pair atomic with respect to a re-park. **Partial retraction:** I first read the run-1 `dblEQ` counts as a protocol defect in their own right. They are not, on their own — they are an artefact of a model in which the fiber polls its own state. Run 2 isolates the cause and shows the residual specification gap, which is what I report.
- **Scope of both models.** They model r2's *stated rules*, not `jvm/rts`. They are evidence about the specification. Rates are not predictions of a real-system rate — only demonstrations that the window is reachable.

---

## 5. New findings (WE-n)

Severity: **CRITICAL** = would produce a lost/duplicated value, a lost wakeup, or an unimplementable rule if built as written. **HIGH** = a missing mechanism, a wrong statement about the oracle, or a gate that cannot see the defect class it exists for. MEDIUM/LOW as usual.

### WE-1 — HIGH — `park` is never defined, and the one sentence that places it contradicts WD-2

> *"Between the transition and the dispatcher's return, `Dispatcher.run`'s `BLOCK` arm must not be the place that calls `pollAsync` / `clearBlockForAsync`. Those run **before** `park`, while the fiber is still `RUNNING` on its own capability. `park` is the last action of the `BLOCK` arm."* (§WD-2)

`park` is one of only two seams in the whole design (§WD-11, and the draft's required outcomes). It has no definition, no signature, no pre/postcondition. The sentence above places it in `Dispatcher.run`'s `BLOCK` arm, but §WD-2's normative rule puts the link and the `RUNNING → BLOCKED(t)` transition inside the blocking structure's lock — i.e. inside `MVar.take`, several Java frames below the `BLOCK` arm (`MVar.java:80-83` returns `Abi.BLOCK`, which reaches `Dispatcher.java:72` through the `CONTINUE` arm). The two statements cannot both be true.

The interval matters: from the moment the transition commits until `Dispatcher.run` returns to `Scheduler.step`, the fiber is legally wakeable by a foreign carrier and may already be `READY` on a run queue, while its own carrier is still unwinding Java frames that hold references to it. INV-STACK-003 is exactly about this interval.

**Required revision.** Define `park` as one operation with a signature and a contract, e.g.: *"`park(fiber, blocker, edge)` is executed by the fiber's own capability while it holds the blocker's guard. It allocates the token, performs the `RUNNING → BLOCKED(t)` transition, links the fiber into the blocker and settles the `WaitEdge`, and returns. From the return of `park` until `Dispatcher.run` returns `BLOCK` to the scheduler, the parking carrier performs no read and no write of any `Fiber` field."* Add the harness invariant: *"no `Fiber` field is touched by the parking carrier after `park` returns"*, checkable by an ownership epoch in the layer-2 runtime.

### WE-2 — HIGH — r2's description of Option 4 contradicts the GHC source it cites

> *"Under an ownership-plus-messages option, the foreign carrier never performs step 1 on the `Fiber`. It publishes a message. The owner performs the register write on its own carrier, then enqueues on its own run queue. … No separate edge from a foreign store to `f.r` is required, because that store does not exist."* (§WD-1, point 3)
>
> *"This is GHC's design, cited in WD-5 and WD-6. It is the only option whose answer to WD-1 is structural: the foreign store does not exist."* (§Option 4)

**FACT, pinned source.** It does exist. `stg_putMVarzh` (`PrimOps.cmm:1884-1924`) dequeues a blocked taker that may belong to another capability, calls `PerformTake(stack, val)` — a write into **that TSO's stack object** — and only then calls `tryWakeupThread`, all inside the MVar's `LOCK_CLOSURE`. GHC's rule is not "the foreign carrier never writes the fiber"; it is "the foreign carrier writes the target's *payload* under the shared object's lock, and the *scheduling* transition is a message". `RaiseAsync.c:162-163`'s "only the Capability owning the TSO may modify it" is scoped to the `blocked_exceptions` queue, not to the whole TSO.

This is not pedantry. Under r2's version the value must live somewhere between the object lock and the owner's apply — a "value in flight" that r2's invariant 1 names and never represents — and that is where WE-5's measured loss lives. Under GHC's version the take is irrevocable at `PerformTake` and the in-flight state does not exist.

**Required revision.** Replace point 3 with GHC's actual rule: *"Under an ownership-plus-messages option the foreign carrier writes the target's result registers and resume `Info` while holding the shared object's lock, exactly as in WD-3 step 1, and then posts a scheduling message. The owner applies only the state transition and the enqueue. There is no in-flight value."* Then delete the claim that Option 4's answer to WD-1 is "structural"; its answer is the same named edge as Option 2's, plus the inbox for scheduling.

### WE-3 — HIGH — `postToOwner` has no drain point, no migration rule, no shutdown rule

r2 names `postToOwner` as the single entry for every cross-fiber effect and says *"Only the owning capability applies it."* It never says **when** the owner applies it. There is no statement that the owner drains its inbox at a semantic safe point, no statement of what a safe point is for this purpose (ADR 0012 §2 says "between two blocks"; INV-STACK-003 constrains it), no rule for a message addressed to a fiber that has migrated to another capability (`Scheduler.migrate` exists on master, `Scheduler.java:71-76`), none for a message addressed to a `DONE` fiber beyond "`ready` refuses DONE", none for ordering between a wakeup message and a throwTo message for the same target (Goal 0008/R2-5 require FIFO async delivery — does the inbox preserve it across senders?), and none for undelivered messages at `Scheduler.shutdown`.

GHC answers all of these: `Messages.c` `executeMessage` re-checks `tso->cap` and forwards; `sendMessage` appends under the target capability's lock; the inbox is drained in `schedule()` before each run.

**Required revision.** One section: the drain point (named as a safe point, with the ADR 0012 §2 relation), the migration rule, the `DONE`-target rule per message kind (a `MessageThrowTo` to a finished target must still release its sender — CC-4/R3-8), the inbox ordering guarantee and its relation to FIFO async delivery, and the shutdown rule for an undrained inbox. Note also that a queued message holds a strong `Fiber` reference and is therefore a Goal 0012 classified edge (`REACHABILITY-AND-GC.md` §4); say which `EdgeClass` it is.

### WE-4 — HIGH — the MVar hand-off itself is unspecified in two places

**(a)** §WD-3 step 1 says the payload is written *"while holding the wait's lock"*. The §WD-9 table row for MVar says the waker is *"the MVar operation, **after releasing the MVar lock**"*. If "wake" means only the enqueue these are consistent; if it means the hand-off they are contradictory. The document never distinguishes *settle + payload* (under the lock) from *enqueue* (after the unlock). That distinction is the entire content of R3-1.

**(b)** Revision 2 never states what `putMVar` does when the MVar is empty and takers and/or readers are queued. GHC's answer (§2, question 4) is: serve every queued reader, then exactly one taker, by writing each one's payload directly, leaving the MVar **EMPTY**. Under that rule r2's invariant 8 — *"`readQ` is drained on every transition to FULL"* — **never fires**, because there is no transition to FULL, and every queued reader is stranded. Invariant 8 as written would bless that stranding as correct, which is the R2-8 / INV-TEST-003 pattern the document elsewhere forbids.

**Required revision.** (a) Split the MVar row into *"payload and settle under the MVar lock; enqueue after the unlock"*. (b) State the hand-off rule and restate invariant 8 as: *"every `putMVar` into an empty MVar with queued waiters serves all queued readers and then exactly one taker in enqueue order, before the lock is released; the cell is filled only if no taker is queued."* Add the queue-population invariant GHC gets structurally from a single queue and r2's three queues do not: *`putQ` non-empty ⇒ FULL; `takeQ`/`readQ` non-empty ⇒ EMPTY.*

### WE-5 — CRITICAL — the owner's obligation when `Blocker.cancel` returns `lost` is unstated, and the natural alternative destroys values — **VERIFIED BY EXECUTION**

> `Blocker.cancel(fiber, token) -> removed | lost | notInterruptible` (§WD-9)
>
> *"`notInterruptible` is returned when the mask or the kind forbids unlinking … The owner is the only caller of `cancel` on a target fiber."* (§WD-9)

`removed` and `notInterruptible` have stated meanings. **`lost` does not.** It is the state in which the fiber's wait word still says `BLOCKED(t)` but the fiber has already been unlinked by a waker whose effect has not yet been applied — the window §4 measures on every Option-4 variant. The owner, applying a `MessageThrowTo`, then has two readings:

- *do not cancel; the wake is in flight and will land* → 0 values lost over 6000 puts;
- *cancel anyway; the message said throwTo* → **48 values destroyed over 6000 puts** (`Model2.java`, `OPT4_LOST_KILL`).

Nothing in revision 2 chooses. The second reading is the one a reader gets from §WD-5's *"Applying a message is what cancels a wait, writes registers, and enqueues."*

**Required revision.** State it normatively and cite the oracle: *"`lost` means the blocking operation has already completed. The owner must not cancel: it queues the exception for the next safe point exactly as for a `READY` fiber (WD-10), and lets the hand-off land. A completed hand-off is never undone."* This is `stg_putMVarzh`'s `PerformTake` semantics and `RaiseAsync.c`'s `NotBlocked` arm. Add the harness invariant: *"a `cancel` that returns `lost` is followed by the delivery of the value that caused the loss"*, and a named schedule that fails without it.

### WE-6 — HIGH — a throwTo cycle has no rule, although the cited source documents one

r2 makes throwTo a message and the sender block on the target's queue, and its §"races" list covers a sender being interrupted. It has nothing on two fibers throwing to each other, or a longer cycle. GHC does, at `RaiseAsync.c:300-308`, 140 lines below the passage r2 quotes:

> *"There's a possibility of a deadlock if two threads are both trying to throwTo each other (or more generally, a cycle of threads). To break the symmetry we compare the addresses of the MessageThrowTo objects, and the one for which m < msg gets to spin, while the other can only try to lock once, but must then back off and unlock both before trying again."*

Under r2's WD-4 row for throwTo (*"the owner … takes the target's current blocker lock if it cancels a wait"*), whether a cycle deadlocks depends on facts r2 does not state: whether the owner's apply blocks waiting for anything owned by another owner, and whether the blocked-exceptions queues are lock-ordered by `id` like the other objects.

**Required revision.** Add a row to the lock-set table for the target's blocked-exceptions queue with its `id` order, and either adopt a symmetry-breaking rule or show that the cycle cannot arise because no owner ever waits on another owner. State which. Add a harness scenario: two fibers, mutual throwTo, both masked, both interruptible.

### WE-7 — MEDIUM — two GHC statements about timer waits are wrong for the threaded RTS

> *"`threadDelay` is `BlockedOnDelay`: the timer **is** the single wait."* (§WD-6 normative)
>
> *"`libraries/ghc-internal/src/GHC/Internal/Conc/POSIX.hs:125-128` and `:141-147`, `:284-285`."* (§WD-6)

**FACT.** `GHC.Internal.Conc.POSIX` is the **Windows** I/O manager — its header at :16-18 says so, and the file uses `DWORD`, `WaitForSingleObject` and `getIOManagerEvent`. The Unix/threaded implementations are `GHC/Internal/Event/Thread.hs:74-79` and `:87-92`:

```haskell
threadDelay usecs = mask_ $ do
  mgr <- getSystemTimerManager
  m <- newEmptyMVar
  reg <- TM.registerTimeout mgr usecs (putMVar m ())
  takeMVar m `onException` TM.unregisterTimeout mgr reg
```

So in the **threaded** RTS `threadDelay` is a timer-manager registration plus a `takeMVar` — `why_blocked` is `BlockedOnMVar`, not `BlockedOnDelay`. `BlockedOnDelay` is the non-threaded `delay#` path, and `RaiseAsync.c:714-716` confirms it is handled by `syncDelayCancel` and commented *"only used by some I/O managers"*. `registerDelay` is a timer-manager registration plus `atomically $ writeTVar t True` — r2's conclusion for it is right, from the wrong file.

The conclusion r2 draws — no fiber-attached timer edge, `timeout` is `throwTo` — survives and is strengthened: in the threaded RTS **every** RTS-level timer wait is expressed through an existing primitive (MVar or TVar), never through a timer edge on the fiber.

**Required revision.** Re-cite to `GHC/Internal/Event/Thread.hs:74-92`; replace the `threadDelay` sentence with *"`threadDelay` in the threaded RTS is a timer-manager registration plus a `takeMVar`; `BlockedOnDelay` is the non-threaded path. Either way the fiber has one wait and it is an ordinary MVar or STM wait."* Then say which the JVM RTS implements, since it has no threaded/non-threaded split.

### WE-8 — MEDIUM — the lock-order key's allocation cost is not discussed

> *"The order key is a per-object `final long id` taken from one `AtomicLong` at construction."* (§WD-4)

Sound as an order (see §1). But it puts a `getAndIncrement` on a single shared `AtomicLong` — one contended cache line — on the allocation path of every lockable: every `MVar`, every `TVar`, every thunk waiter lock, and whatever else the table grows. TVar allocation is a hot path in STM-heavy Haskell. **INFERENCE:** at multi-capability scale this is a global serialization point on object creation. It is also unnecessary: §WD-4's own rule *"No lock is held across a call into … another subsystem's lock"* means the only operation that ever holds two locks is the STM commit, so the total order is only needed **among TVars**.

**Required revision.** One sentence: which classes carry an `id`, from which counter, and that the order need only be total within the set that can be held simultaneously. If a single global counter is kept, note the striping option (per-capability high bits) so Goal 0018 has somewhere to go.

### WE-9 — MEDIUM — the two token types are not reconciled

§WD-10 makes the wait-word token an **object identity**. `WaitEdge.cancelToken` is a `final long` (`WaitEdge.java:35`). §WD-8 requires that they agree: *"`BLOCKED(t)` iff the edge is `BLOCKED` and its cancel token is `t`."* Two different types cannot be compared for equality. Separately, MVar, the black hole and the throwTo sender have no `WaitEdge` today — `WaitEdge.Kind.MVAR` is commented *"Goal 0009 structures may later adopt this; reserved"* — so §WD-8's rule that *"a fiber's single blocking wait has one unsettled `WaitEdge`"* silently requires three new edge kinds.

**Required revision.** Make the edge the sole carrier of the token (drop the second representation), or state the mapping. List the edge kinds that must be added and tie them to Goal 0010 AC8.

### WE-10 — MEDIUM — the state publication and the run-queue enqueue are not atomic with respect to a re-park — **VERIFIED BY EXECUTION**

> *"2. Then publish runnable with a release: the release-CAS `BLOCKED(t) → READY` … 4. The run-queue enqueue is a second edge only when a foreign carrier enqueues. It happens after step 1."* (§WD-3)

Two separate actions with no rule binding them. A fiber resumed through the first while the second has not happened can complete, re-park, and then receive the stale enqueue. Measured: 3 double-enqueues per 6000 hand-offs when the resume is not under the guard, 0 when it is (§4, run 2). Invariant 4 (*"a fiber is on at most one run queue, at most once, and only in `READY`"*) is the invariant that would catch it, so the harness is adequate here — but the *rule* is missing.

**Required revision.** *"A fiber becomes eligible to run only by being dequeued from a capability run queue. A fiber never resumes by observing its own wait word. The `READY` publication and the enqueue are one action under the guard that published `READY`."*

### WE-11 — HIGH — two seams cannot reach the lock-interior interleavings, which is where three of the in-scope defects live

> *"The only seams are `park` and `postToOwner`. The production implementations do not consult a test scheduler. The harness builds a second runtime whose scheduler is a controlled scheduler living under the test tree. That scheduler is the only place a schedule can preempt, and only at those two seams."* (§WD-11)

A scheduler that may preempt only at `park` and `postToOwner` can never interleave two threads *between* two lock acquisitions or *inside* a locked region. The following in-scope ledger ids live exactly there and are therefore **unreachable by layer 2**:

- **CC-15 / R3-12** — the lock order itself. Two transactions over a colliding `identityHashCode` pair locking in opposite orders (`StmTxn.java:142` on master) is an interleaving between two `synchronized` acquisitions in `lockRec`. No seam.
- **R3-12's other half** — `wakeDeferred` called with all N `commitLock`s held (`StmTxn.java:125`, inside the recursion — verified on master). Detecting it needs a preemption *inside* the lock set, or a lock-state assertion, not a seam.
- **CC-16** — `TVar.snapshot` torn read across a concurrent commit. Same.

Layer 3 (random real threads) may hit them by luck; that is exactly the evidence standard three rounds have already failed on. Layer 1 (the reference model) can model lock acquisition as a step, but r2 describes layer 1's scenarios as MVar/throwTo/black-hole/NIO/STM-retry — no lock-order scenario.

**Required revision.** Either add a third seam — *lock acquire/release through one `Sync` façade* — and say how it stays out of production (a façade whose production implementation is a direct `synchronized`/`ReentrantLock` call and whose test implementation is selected at runtime construction, not by a mutable static), or state plainly that lock-order and lock-hold-width defects are covered by a **static** check (a lock-ordering assertion compiled in under an assertions flag, plus a grep gate for `ready(`/`postToOwner(` textually inside a `synchronized` block) and add that check to the deliverables. Also add layer-1 scenarios for a two-transaction commit over a shared TVar pair.

### WE-12 — MEDIUM — no clock or I/O-readiness seam, although one already exists in production

Timer fire and NIO readiness are scheduling decisions that are neither `park` nor `postToOwner`. r2's own §WD-9 rows depend on them (`threadDelay`, `registerDelay`, NIO, `close`), and its harness table claims CC-10 and CC-11 are caught by scenarios that require two NIO signals to be interleaved against two waiters.

`TimerService` already carries a virtual clock in production (`TimerService.java:57-77`: `private long virtualNow`, `public void advanceVirtual(long deltaMs)`), added for Goal 0010 AC5 (*"Virtual-time timer tests are deterministic"*). So the seam exists; r2 neither lists it nor reconciles it with the draft's prohibition on production test hooks.

**Required revision.** List the virtual clock and the NIO `signal`/`poll` ingress as seams, or state that they are ingress points the harness drives directly rather than preemption points. Reconcile `advanceVirtual` with the hook prohibition explicitly, so the grep gate does not later delete a seam the harness needs.

### WE-13 — MEDIUM — the liveness bound is stated in one option's mechanism and assumes fairness silently

> *"12. Every parked fiber whose wake condition is already satisfied becomes `READY` within a bounded number of steps. The bound is the number of messages already in the owner's inbox at the moment the satisfying message is published, plus one."* (§WD-11)

Three problems. (i) It is not option-neutral: under Option 2 there is no inbox, so the bound is undefined. (ii) It counts messages, not scheduler steps; an owner that is running a long-lived fiber applies no messages at all, and nothing in r2 obliges an owner to reach a drain point (WE-3). (iii) It presumes a fair scheduler and never says so — under bounded-preemption exploration the schedule is adversarial by construction, so "at quiescence" is the only form that is actually checkable.

**Required revision.** State the fair-schedule assumption explicitly, and give the bound in the option-neutral form the note already uses one line later: *"at quiescence, no fiber is `BLOCKED` on a wait whose satisfying event has already occurred."* Keep the inbox bound as an Option-4-specific strengthening.

### WE-14 — MEDIUM — the harness table covers 11 findings; the ledger puts about 40 in scope

The draft's acceptance criterion is *"Every in-scope ledger id has a named test that failed on the parent master commit and passes on the implementation"*, and its Test and evidence matrix says *"Each in-scope id maps to one of those rows or to a prohibition row above."* That is an assertion, not a mapping, and it is false for at least CC-15, CC-16 and R3-12 (WE-11), and unclear for CC-2 (invariant 6 requires enumerating a wait structure's members; `MVar.waiters()` returns a count, not identities — `MVar.java:137-139`), CC-3, CC-6, CC-7, CC-8, RC-2, RC-3, RC-7, R3-4, R3-6, R3-10, R3-11, R2-4, R2-5, R2-6, R2-10, R2-11, R2-12.

**Required revision.** Extend the table to one row per in-scope id, or add a third column to the ledger naming the invariant and the scenario. This is mechanical and it is what turns the acceptance criterion from a promise into a checklist.

### WE-15 — MEDIUM — the draft's required outcomes and acceptance criteria are not option-neutral

> *"`park` and `postToOwner` are the only seams. `Blocker.cancel` is exactly-once, returns `removed`, `lost`, or `notInterruptible`, and is invoked on a target fiber **only by its owner**."* (draft, Hypotheses or required outcomes)
>
> *"Invariants 1–15 of the revision 2 note hold for the gated scenarios, including the liveness rows (a parked fiber whose wake condition is satisfied becomes `READY` **within the stated bound**)."* (draft, Acceptance criteria)

The first sentence presupposes an owner distinct from "whoever holds the guard" — under Option 2 there is exactly one lock and no per-fiber owner, so "only by its owner" is either vacuous or a different design. The second imports invariant 12's inbox-message bound (WE-13) into an acceptance criterion. The draft's own headline is *"Option-neutral. A token, a per-object CAS, and a global lock are not required outcomes."*

**Required revision.** *"`Blocker.cancel` is invoked on a target fiber only by the agent that the accepted option makes responsible for it: the holder of the RTS lock, or the target's owning capability."* And in AC2, replace "within the stated bound" with the quiescence form, keeping the inbox bound as an option-conditional strengthening.

### WE-16 — LOW — three finding ids are missing from the ledger

The ledger's source line names `03-rts-core.md` as the RC source and covers RC-1..RC-19. **FACT:** that document defines **RC-1..RC-22**. RC-20 (`Linker.java:131-136`, last-wins entry binding, open as `L-rts-4`), RC-21 (`Fiber.java:162,230-233`, `grow` can return an array smaller than the reservation — VERIFIED-BY-EXECUTION in that review) and RC-22 (`Loader.java:122-141`, verifier runs before the allowlist) are absent. All three are LOW and none is on the wait/wake surface; RC-21 is nevertheless a `Fiber` defect. The first review's checklist asked for "RC-1..RC-8", so the draft is a superset of what was asked and still short of what exists — which is why the range should be taken from the document, not from a review's paraphrase.

*(Note for the record: the first review's checklist range "CC-1..CC-20" is correct — `04-rts-concurrency.md` defines CC-1..CC-20, and the draft covers all twenty. R2-1..R2-12 and R3-1..R3-14 are also exactly right.)*

### WE-17 — LOW — the anti-hook gate is name-based

> *"A grep gate fails the build if those hook names appear under `jvm/rts/src`."* (draft, Prohibitions)

A grep for `beforeX`/`duringX` is defeated by renaming, and it may also catch legitimate seams (`TimerService.advanceVirtual`, WE-12). The property wanted is structural: *no production class has a mutable static or public mutable instance field whose only writer is a test*.

**Required revision.** Keep the grep as a cheap tripwire but state the structural rule and make the fresh adversarial review responsible for it.

### WE-18 — LOW — Goal 0008 has an unmet *deliverable*, not only falsified criteria

The draft's pre-execution gate annotates Goals 0008–0010's *acceptance criteria*. Goal 0008's **Deliverables** list separately contains *"Differential corpus for `throwTo`-relevant outcomes, noDuplicate/unsafePerformIO, black holes, stack capture, competing requests, and non-allocating loops"*, which does not exist (04 §a2: the compiler emits no concurrency primops — verified: `grep -rn "Blocker\|throwToSenders" jvm/` and the Primops set). Deferring it to Goal 0013 is defensible on the AC text — Goal 0008 AC8 says *"differential **or** state-machine cases"* and Goal 0010 AC1 accepts *"under the reference model"* — but the deliverable is unconditional.

**Required revision.** Name it in the pre-execution gate alongside the criteria, so the operator's annotation covers it.

---

## 6. Option comparison and recommendation

### Is r2's comparison fair?

**Yes, with one omission and one conclusion it declines to draw.**

Fair: Option 1's recommendation is withdrawn by its own author on measured evidence; Option 3 is correctly dismissed ("three repair rounds shipped a new critical defect each time. R3-1 is this option"); Option 4 is added with its real cost; and the reviewer's recommendation is recorded as input, not adopted. The lock-set table is the same for Options 1, 2 and 4, which is the right way to make them comparable.

**Option 2, examined as asked:**

- *What exactly is protected?* Everything in the §WD-4 lock-set table, collapsed to one lock: MVar payload and queues, thunk waiter lists, TVar values/versions/watchers, the timer heap, the NIO table, the per-target blocked-exceptions queues, the capability run queues, the fiber wait word. r2 says so: *"Every shared structure in the lock-set table is guarded by one lock. The wait word is plain under that lock."*
- *Is the lock held across `park`?* **r2 does not say, and this is the question that decides whether Option 2 closes the lost-wakeup window.** §WD-2 says link + transition happen under the structure's lock; under Option 2 that is the RTS lock. If the lock is released at the end of `park` and the carrier then unwinds to the dispatcher, the WE-1 interval is still open. If the lock is held until `Dispatcher.run` returns, the RTS lock is held across generated-code frames — which §WD-4 forbids (*"No lock is held across a call into … generated Haskell code"*). Option 2 therefore needs the WE-1 rule as much as Option 4 does.
- *Timers / NIO / BoundThread carriers?* They take the one RTS lock like anybody else, and `postToOwner` becomes a direct call under it. That is simple and correct. `BoundThread`'s carrier (`BoundThread.java:40-61`, a real `new Thread`) is a foreign carrier that will contend on the single lock for the whole RTS — acceptable today, and r2 correctly defers the cost question to Goal 0018.
- *Does it hide JMM defects?* **Yes, and I measured it.** `OPT2_PLAIN` in §4 is the same protocol with the fiber's state and register fields made plain, so the woken fiber's read is a genuine data race. Over 8000 hand-offs, with and without a canceller, it produced **exactly the same zero result** as the correctly-ordered version. This is RC-4 reproduced on the new protocol rather than argued about.
- *Is r2's mitigation concrete?* **Half.** *"specify the protocol independently of the locking … The same harness and the same reference model run against a finer backend later"* is concrete for the protocol, the SPI and the publication rule — those are indeed written option-independently. It is **not** concrete for the harness, because §4 shows an Option-2 harness cannot fail for an ordering reason, and because r2's invariant 2 is **false** under Option 4 (§4), so "the same invariant set runs against a finer backend later" does not hold as written.

**Option 4, examined as asked:** drain points — **absent** (WE-3), and therefore their relation to INV-STACK-003 is unstated. Migrated or finished target — **absent**. Ordering between wakeup and throwTo messages — **absent**, and Goal 0008/R2-5's FIFO async requirement depends on it. Shutdown — **absent**. Plus WE-2 (the mechanism is mis-described) and WE-5 (a measured value loss from an unstated obligation).

### The fact r2 states and does not draw a conclusion from

The draft goal's own ledger contains this row:

> `| RC-4 | in scope as a prohibition | the litmus must fail if the publication edge is removed; **a global lock is not accepted as that proof** |`

and the note's Option 2 section contains this:

> *"Under one lock every ordering invariant holds trivially, so the harness will not fail for a concurrency reason, and Goal 0018 inherits no pressure."*

**INFERENCE, and I think it is the decisive one: Option 2 cannot satisfy the draft goal's own ledger row RC-4.** Choosing Option 2 therefore requires either striking that row before activation, or accepting that RC-4 stays open at completion. Amending it *after* the harness fails to fail would be the INV-TEST-003 pattern the goal exists to prevent. Goal 0009 AC5 points the same way in the project's own words: *"Multi-capability stress passes JMM/race tests **without Java monitor behavior becoming an accidental public guarantee**."* Option 2 makes Java monitor behaviour the guarantee.

### My recommendation

**Adopt the ownership model exactly as revision 2 states it — one `park`, one `Blocker.cancel` SPI carrying interruptibility, one fiber state machine, one `ready` chokepoint refusing `DONE`, `WaitEdge` as the classified edge, one `postToOwner` funnel — and implement it with Option 4's *fiber* rules from the start: one owning capability per fiber, cross-capability scheduling by message. Permit Option 2's single lock as the initial implementation of the *object* locks in the §WD-4 table, so the lock-order question is trivially reviewable now and Goal 0018 can split it later behind a measurement. Reject Option 1 as the entry point (its author has withdrawn it). Option 3 is not a candidate.**

Concretely: `postToOwner` is a real inbox from day one; the per-object locks are one lock from day one.

This differs from the first reviewer's recommendation ("Option 2 first, Option 4 as the recorded target") in one respect, and the reason is a measurement, not a preference. Option 4's two hard rules — the `BLOCKED`-but-unlinked window (§4: present in every Option-4 variant, absent in every Option-2 variant) and the `cancel → lost` obligation (§4: 48 values destroyed by the wrong reading) — are **invisible under Option 2** and they change the state machine and the SPI contract. Writing the harness against an Option-2 state machine and then moving to Option 4 would mean re-deriving invariant 2 and re-auditing every cancel path, i.e. the rewrite the "record Option 4 as the target" advice was meant to avoid. Revision 2's own text shows why: its invariant 2 is already false under the option it names as the target shape.

Where I agree with the first reviewer entirely: the bugs on master are bookkeeping (CC-2's missing arm, CC-4's empty loop, CC-5's missing `ready`, CC-1's duplicated value — all four re-verified by reading this session), the SPI and the state machine fix them, one `postToOwner` funnel is right, and lock granularity belongs to Goal 0018 behind a measurement.

### The strongest objection to my own recommendation

**It front-loads mechanism into a round whose actual defects are all missing cases, and every one of the three failed rounds failed by adding mechanism.** An inbox brings message allocation, message lifetimes (a queued message holds a strong `Fiber` reference and is therefore a Goal 0012 classified edge that must be classified before it exists), drain-point placement against INV-STACK-003, migration forwarding, and a shutdown rule for undrained messages — five new surfaces, none of which is needed to fix a single defect on the ledger, in a runtime that has exactly one scheduler thread (`Scheduler.step` round-robins capabilities on one caller — verified) plus `BoundThread`'s carriers. The first reviewer's argument that Option 2 "deletes the JMM half of the problem entirely" is correct, and a fourth round that ships an inbox and a new class of message-lifetime defects would be the same failure in a new costume.

I do not have a rebuttal, only a mitigation, and I state it as a cost: **the inbox must be specified before it is written** — drain point, ordering, migration, `DONE`-target, shutdown, and its Goal 0012 `EdgeClass` (WE-3) — and the layer-1 reference model must model the inbox explicitly, so that the five new surfaces are covered by the oracle rather than by the implementation's own tests. If the operator is not willing to pay for that specification work now, then the first reviewer's Option-2-first path is the better trade — **provided** the operator simultaneously decides what happens to ledger row RC-4, in writing, before activation rather than after the harness fails to fail.

### Is r2 precise enough to implement Option 2 from?

**Not yet, and the gaps are the same ones that block Option 4.** Exactly: WE-1 (`park` undefined), WE-4 (the MVar hand-off and the reader rule), WE-10 (resume/enqueue atomicity), WE-11 and WE-12 (the seam set), WE-13 (the liveness bound), WE-14 (the id → invariant mapping). WE-5 and WE-3 are Option-4-specific but should be written anyway, because they are the rules that make the eventual move possible. With those seven closed, both options are implementable from the note.

---

## 7. Harness assessment

**Buildable?** The four-layer structure is buildable. Layer 1 (a single-threaded Python reference model of fibers, wait words, queues, one hand-off rule, one cancel rule) is a few hundred lines and is the right instrument. Layer 3 (real-thread stress on the repair3 + WD-2/WD-3 shapes) is buildable — I built a version of it this session in an afternoon. Layer 4 (trace differential on traces including abort, retry, wake, cancel, throwTo) is the right answer to EV-F4. **Layer 2 is the problem**: "the real RTS classes under a test-only scheduler whose only preemption points are `park` and `postToOwner`" is buildable but does not cover what it must (WE-11, WE-12).

**Are the seams production code paths or test hooks (R2-9)?** They are production code paths — `park` and `postToOwner` would exist in the RTS whether or not a harness existed, and r2 is explicit that *"The production implementations do not consult a test scheduler"* and that no `beforeX`/`duringX` field is added. **This is the right answer to R2-9 and R3-13** and it is a genuine improvement over revision 1. The residual risk is WE-12: a seam the harness needs (`advanceVirtual`) already exists in production and is not reconciled with the prohibition.

**Exploration, bound, replay, budget.** Bounded preemption starting at 2, plus seeded random, both with a stated schedule id and replay rule; 2 s per deterministic scenario, 120 s for layers 1+2+4 inside `make rts-wait-litmus`, 4000 stress rounds for layer 3, soak outside the gate. That is a real specification and it fits a gate. **Two regressions from the first review's request:** DPOR is dropped in favour of bounded preemption without saying why, and the per-scenario state-space estimate ("report the state count per scenario so the bound is auditable") is gone. A preemption bound of 2 with no state count is a number nobody can audit. Ask for the state count; DPOR can stay optional.

**The independent reference model.** Home named (`oracle/0010/model/wait_wake_ref.py`), coordinator-owned, INV-TEST-001, listed under Protected surfaces, and the draft's Prohibitions and Escalation sections both forbid the implementation slice editing it (*"Stop if the harness can be made green by weakening an invariant or by editing the reference model"*). That is a direct and adequate answer to the `tests/goal0010/stm_model.py` precedent. What it models is stated ("fibers, wait words, queues, one hand-off rule, one cancel rule") and the comparison form is stated ("differential comparison is on traces that include abort, retry, wake, cancel, and throwTo, not commit-only"). **Missing:** whether the comparison is trace refinement or linearizability against a sequential specification, and — per WE-3 — whether the model includes the inbox. Ask for one sentence on the comparison relation.

**Liveness under a bounded scheduler.** Invariant 12's bound is not checkable as written (WE-13); the quiescence form one line below it is, and under bounded preemption quiescence is the only form that is meaningful. The fair-schedule assumption must be written down.

### Per-defect walk-through

| Defect | Caught? | Invariant | Schedule shape | Notes |
|---|---|---|---|---|
| **R2-1** multi-TVar retry watches only the last TVar | **Yes** | 13 (one live edge per member) | layer 1 + 2: retry on `a` and `b`; commit a write to `a` only; fiber must be `READY` | Pure lost wakeup, no value moves; invariant 1 is blind to it. This is the row that justifies the whole liveness set |
| **R2-2** a second registration cancels a legitimate wait | **Yes, both directions** | 14 | two schedule ids: arm the timer-manager throwTo then the MVar wait, and the reverse | r2 correctly notes the original shape is gone with the N-timer composition; the replacement shape is right |
| **R3-1** lost + duplicated MVar values | **Yes** | 1 | 2×2 and 4×4, plus the named WD-2 shape | Confirmed by my model: conservation catches the class, and the corrected rules give 0 over 8000 hand-offs |
| **R3-2** fired timer readies a fiber still in `takeQ` | **Yes under Option 2; ambiguous under Option 4** | 2 + 3 | fiber `READY` while its MVar link remains | **Important:** invariant 2 is *false* under Option 4 in the in-flight window (§4). Either the harness produces false failures, or invariant 2 gets weakened after a failure — the INV-TEST-003 trap. Invariant 2 must be restated to distinguish "unlinked because a hand-off is in flight" from "readied while still linked" **before** the harness is written |
| **R3-3** timeout does not cancel the STM watch | **Yes** | 6 + 14 | worker throwTo delivered; every watch gone; resume body does not run on a later commit | |
| **R3-5** two BH waiters share a one-shot `ApStack` | **Yes, and now with the right invariant** | 9 | one observable effect inside the suspended computation, two waiters; effect count 1, same result, neither faults | Revision 1's inverted invariant is withdrawn. Fails first on master: `ApStack.Enter` faults *"ApStack entered twice"* on a plain `boolean` (`ApStack.java:17,48-51`) |
| **R3-8** killed throwTo sender readied after `DONE` | **Yes** | 5 + 7 | sender removed from the target's queue; `ready` after `DONE` refused at the chokepoint | Fails first on master: `Scheduler.ready` (`:63-69`) has no `DONE` guard |
| **CC-1** duplicated MVar put | **Yes** | 1 (duplicate delivery) | single deterministic schedule suffices | Fails first on master: `MVar.put` (`:43-56`) assigns `value = v` **and** hands `v` to a taker via `wakeOne` |
| **CC-2** async delivery leaves the MVar waiter queued | **Yes, with an API gap** | 6 (no structure names the fiber after completion) | throwTo a fiber blocked in `takeMVar`; then inspect `takeQ` | Fails first on master: `clearBlockForAsync` (`:346-364`) has no MVar arm. **But** invariant 6 needs identity-level enumeration of a wait structure and `MVar.waiters()` returns only a count (`:137-139`). Name the inspection mechanism (a package-private view for the harness, not a public hook) |
| **CC-4** empty `ackThrowers` | **Yes** | 12 (quiescence form) | sender blocked on a target that finishes | Fails first on master: `Scheduler.ackThrowers` (`:183-188`) is an empty loop |
| **CC-5** black-hole publish never readies the waiter | **Yes** | 12 | publish, then every waiter `READY` | Fails first on master: `Thunk.publish` (`:93-105`) clears `blockedOn` and sets `r[0]` and never calls `ready`. No value moves, so invariant 1 is blind — the liveness set is load-bearing here too |
| **CC-10** second NIO waiter stranded | **Yes, but needs a seam r2 does not list** | 12 | two waiters, two signals, both `READY` | Requires interleaving `NioWait.signal`/`poll` against the waiters. Neither is `park` nor `postToOwner` → WE-12 |
| **CC-11** `close` clears edges and readies nobody | **Yes** | 15 | after `close`, every waiter `READY` with the defined outcome | Fails first on master: `NioWait.close` (`:211-227`) and `TimerService.shutdown` (`:149-162`) settle edges, clear `blockedOn`, ready nobody |
| **CC-12** unsynchronised shared structures / the publication rule | **No under Option 2; yes under Option 4** | 10 (plant) | the ADR 0013 §5 plant convention | Invariant 10 asserts that a *plant* reversing the order fails. §4 measures that under one lock the plant does **not** fail: `OPT2_PLAIN` — the ordering removed entirely — produced the same zero result as the ordered version over 8000 hand-offs. This is exactly ledger row RC-4's prohibition (*"a global lock is not accepted as that proof"*) applied to CC-12, and it is the sharpest argument in §6 |

**Not covered by any row, and in scope:** CC-15, CC-16, R3-12 (WE-11), and the ~20 ids in WE-14.

---

## 8. Draft goal checklist, and retractions

### Against the first review's §5 activation checklist (17 items)

| # | Item | Status |
|---|---|---|
| 1 | Option-neutral outcomes | **PARTIAL** — token removed; owner/inbox language remains in outcomes and AC2 (WE-15) |
| 2 | Finding ledger | **PARTIAL** — 65 rows, CC-1..CC-20 ✓, R2-1..R2-12 ✓, R3-1..R3-14 ✓, RC-1..RC-19 (RC-20/21/22 missing, WE-16) |
| 3 | Failing-first on master, not `27fe23bf` | **DONE** — stated in Context, Implementation sequence and AC1; repair3 allowed only as a fixture with tree hash and command (R2-7) |
| 4 | Real-thread criterion | **DONE** — *"Each in-scope block kind has at least one test that starts two or more platform threads"* |
| 5 | Interleaving-harness criterion, method/bound/seed/budget | **DONE** in the note; DPOR and the state-count estimate dropped (see §7) |
| 6 | Independent coordinator-owned reference model | **DONE** — path, owner, INV-TEST-001, Protected surfaces, Escalation |
| 7 | Progress invariants | **DONE** — 12–15, with WE-13 on the bound |
| 8 | No test hooks in production + mechanical check | **DONE**, gate is name-based (WE-17) |
| 9 | No ok-line thresholds | **DONE** — *"No threshold of the form 'at least N ok-lines'"*; CC-20 in scope as a prohibition |
| 10 | Unhedged review criterion | **DONE** — *"no open CRITICAL or HIGH on the wait/wake surface. Deferrals are the ledger rows marked deferred, not a hedge inside this sentence."* |
| 11 | Salvage ledger | **DONE and verified** — all 21 repair commits plus `c28383c0` exist (`git cat-file -t`); the subjects match the verdict text in every case I spot-checked (`3ead4ba2` "hand off MVar puts and publish payload before FULL" → discarded as R3-1's source; `2f738ead` "drop public TVar snapshot hooks" → re-apply; `a8fd3668` "ready black-hole waiters and detect self-entry `<<loop>>`" → split verdict) |
| 12 | Disposition of Goals 0008–0010 | **DONE** — the activation commit *"annotates Goals 0008, 0009, and 0010: their concurrency acceptance criteria named in the ledger are known-falsified. It does not leave those records silently `complete`"*, and *"Voiding `9060cffe` remains operator decision D1"*. It does not change them and it does tell the operator the choice exists — exactly what was asked. Add WE-18 (Goal 0008's unmet deliverable) |
| 13 | Goal number, phase, dependency | **DONE** — 0023, out of phase on the Goal 0021 precedent, Depends/Blocks/Phase all stated; relation to active 0011 and blocked 0012 stated |
| 14 | `make check` prerequisite | **DONE** — recorded with the operator as owner; AC5 requires operator acceptance of the residue and forbids weakening the tests |
| 15 | Differential-evidence position | **DONE** — owner 0013, reference model as the interim oracle |
| 16 | ADR skeleton | **DONE** — 8 rows + the promise sentence; six rows still missing (§1, WD-22) |
| 17 | Attribution | **DONE and verified** |

**TEMPLATE compliance:** every `goals/TEMPLATE.md` section is present and in order (Context, Objective, Hypotheses, Pre-execution gate, Non-goals, Protected surfaces, Deliverables, Implementation sequence, Multi-agent decomposition, Acceptance criteria, Test and evidence matrix, Resource budget, Escalation and stop conditions, Commit plan, Completion record), with five additive sections (Reachability, Prohibitions, Environmental prerequisite, Finding ledger, Salvage list). Header fields complete. Resource budget and stop conditions present and specific (*"Stop if a second implementation of the accepted option fails the same ownership invariant. Do not open a repair of a repair."*). **Clean.**

### Is Goal 0013 the right owner for the differential evidence?

**Defensible but weak, and the draft should say so.** Goal 0013 is blocked on 0012, which is blocked on 0011 — so the protocol's only native oracle sits behind two blocked goals, and the round will sign "semantics hold under real concurrency" on evidence it wrote itself, for the fourth time. The goal texts do permit it: Goal 0008 AC8 reads *"differential **or** state-machine cases"* and Goal 0010 AC1 reads *"under the reference model"*. But the thing actually needed is far smaller than Goal 0013's scope: a minimal concurrency-primop path (`fork#`, `takeMVar#`, `putMVar#`, `throwTo#`, `atomically#`, `retry#`) sufficient for perhaps ten differential programs. **Recommendation:** keep 0013 as the owner of primop *completeness*, and either add a bounded spike deliverable to this goal, or state explicitly in the completion record that this goal's evidence is model-only and that the corresponding Goal 0008/0009/0010 claims remain unevidenced against native GHC. The draft has the second half of that already; adding the first sentence costs nothing and lets the operator choose.

### Factual errors about master code in revision 2

I checked every claim revision 2 makes about master `4230ecb0`. **All are accurate.** Specifically verified by reading this session: `Blocker`/`throwToSenders`/`retryConflict` absent under `jvm/`; `Capability.runq` a bare `ArrayDeque` (`Capability.java:9`) mutated by `Scheduler.ready` without a lock and without a `DONE` guard (`:63-69`); `ackThrowers` an empty loop (`:183-188`); `clearBlockForAsync` with no MVar arm (`Fiber.java:346-364`); `MVar.put` duplicating the value (`:43-56`, `:141-152`); `Thunk.publish` never calling `ready` (`:93-105`); `NioWait.close` and `TimerService.shutdown` readying nobody; `ApStack.entered` a plain `boolean` (`:17`); `StmTxn.lockOrder` sorting by `System.identityHashCode` (`:142`) and `lockRec` calling `TVar.wakeDeferred` at `:125` inside the recursion with all N locks held; `TVar.applyWriteLocked` already draining into a deferred list (`:69-84`); `WaitEdge.tryAwake`/`tryCancel` monitor-guarded (`:52`, `:63`) carrying `Kind`/`EdgeClass`/`State`; `Dispatcher.run`'s `BLOCK` arm calling `pollAsync` after the park (`:72-81`); `AsyncHarness.deliverable` classifying by `f.blockedOn != null` (`:41-54`); `BoundThread` starting a real foreign `Thread` (`:40-61`); `Thunk.plantPublishStateBeforePayload` at `:154`. **No factual error found about master.** This is a real improvement over revision 1, whose "current state" paragraph described a tree that will not be the parent (WD-15).

Two non-master accuracy notes, both cosmetic: the four `make check` tests are attributed loosely to `patches/ghc/sentinel` (only `test_real_evidence_passes` is there, at `test_observe.py:353`; the other three are tracked under `tests/provenance/`), and `WaitEdge`'s `tryAwake`/`tryCancel` are at lines 52 and 63 rather than "51-64".

### Retractions and confidence

**Retracted.**

- I hypothesised that r2's Option 4 as literally written (`OPT4_DROP`: the owner drops an undeliverable wakeup) would lose values by itself. **Refuted by execution.** It does not, provided the owner's response to `Blocker.cancel → lost` is "do not cancel" — which is what my first model implemented without my noticing that it was making a choice r2 never makes. The loss appears only when that unstated obligation is read the other way (`OPT4_LOST_KILL`, 48 losses per 6000 puts). The finding is therefore about the **unstated obligation** (WE-5), not about the drop rule.
- I first read run 1's `dblEQ` counts (2–7 per 8000) as a protocol defect. **Partially retracted.** They are an artefact of a model whose fiber polls its own wait word. Run 2 isolates the cause: 3 with a free resume, 0 with a guarded resume. What remains is a specification gap (WE-10), not a measured protocol defect.

**Confidence.**

- **VERIFIED-BY-EXECUTION** (against the specification, not `jvm/rts`): WE-5, WE-10, and the Option-2 JMM-blindness measurement in §6.
- **FACT, verified against the pinned oracle source** read-only under `.cache/ghc-native/src`: every row of §2, including the four answers; WE-2; WE-6; WE-7.
- **FACT from `git`/`grep`/reading over the repository:** WD-14's closure, WD-15's closure, the ledger ranges (CC-1..CC-20, RC-1..RC-22, R2-1..R2-12, R3-1..R3-14), the existence of all 22 salvage commits, and every `file:line` I quote from master.
- **CONFIRMED-BY-READING** of revision 2 against the quoted code, accepted ADRs and goal ACs: WE-1, WE-3, WE-4, WE-8, WE-9, WE-11, WE-12, WE-13, WE-14, WE-15, WE-16, WE-17, WE-18, and the whole of §1.
- **INFERENCE, labelled as such in place:** §6's conclusion that Option 2 cannot satisfy ledger row RC-4; WE-8's scalability reading; the recommendation in §6 and its objection.

I ran no gate, no repository build and no repository test, and I make no claim about any gate outcome. I did not attempt to falsify Option 4's inbox plumbing by execution beyond the hand-off and cancel paths modelled in §4.

**Trees during the review.** I made zero writes into any repository tree; every file I created is under the scratch directory, and the design worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-wait-protocol-design` is `git status`-clean at `8db72950`. Reported, not caused by me: one untracked directory appeared in the main tree during this review that was not in the session-start snapshot — `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra3-final-independent-review/`. Another agent or process is writing to the main tree. The first review reported the same pattern. The operator should confirm which process is writing and whether the AGENTS.md concurrency bound (two write agents plus one read-only reviewer) is being observed; any hash or gate evidence captured in this window is not trustworthy.
