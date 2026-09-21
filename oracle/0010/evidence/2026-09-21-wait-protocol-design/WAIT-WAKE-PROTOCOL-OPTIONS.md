<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wait/wake ownership protocol — options only

- **Status:** options only. Not a decision. Not an ADR.
- **Date:** 2026-09-21
- **Branch:** `agent/grok/0010-wait-protocol-design` (from `master` `4230ecb0`)
- **Does not authorize:** edits to `jvm/rts` concurrency code, a repair4 branch, integration of `agent/grok/0010-repair3`, activation of the draft goal, or an edit to accepted ADR 0013 / Goal 0010 status.

## Why this document exists

`GROK_HANDOFF.md` stop condition: "Two implementation attempts fail for the same architectural reason."

Three rounds (remediation, repair2, repair3) each closed the named reproducer and added CRITICAL defects the round's own tests could not see. The independent review of repair3 tip `27fe23bf` is `oracle/0010/evidence/2026-09-21-repair3-independent-review/REVIEW.md` (DO-NOT-INTEGRATE). That branch is frozen at `27fe23bf`. No repair4.

The common reason, as named by the governor: the RTS has no single wait/wake ownership protocol and no decided threading rule. `Fiber.blockedOn` is one plain slot written by several subsystems. Wakers clear it without proof they own the wait. `MVar` mixes a CAS state word with plain fields and plain `ArrayDeque`s. `Blocker` is implemented by exactly one type (`MVar`). `Fiber.clearBlockForAsync` is still an `instanceof` chain, has no arm for a throwTo sender, and cancels only the single `blockedOn` slot.

This note proposes a protocol that would have to be reviewed (AGENTS.md rule 7) before any implementation goal is activated.

Evidence, not authority: the repair3 review and its probes; ADR 0013 §1; `oracle/0000/evidence/2026-09-21-review-1334-repair-design/RC2-AND-PRIMOP-ABI.md` (RC-2 options, on the infra2 branch).

## Block kinds the protocol must cover

| Kind | Where a fiber waits | What a waker must do |
|---|---|---|
| Black hole | thunk waiter list | owner publishes, then resumes **each** waiter on its own continuation (R3-5 / RC-6) |
| MVar take / put / read | `takeQ` / `putQ` / `readQ` | hand exactly one value to exactly one fiber; readers observe without consuming |
| STM watch set | one or more `TVar` watches plus a resume body | commit wakes once; timeout/async drops **every** watch and the resume body (R3-3) |
| Timer | `TimerService` handle | fire or cancel exactly once; a stale fire does nothing |
| NIO | `NioWait` registration | one credit wakes one waiter; close does not strand waiters |
| throwTo sender | `Scheduler.throwToSenders` | delivery readies only a sender that is still blocked; a killed sender is removed first (R3-8) |
| Bound-thread park | `BoundThread` park | the carrier thread is not a second scheduler; wake is the same token transition |

One fiber has **one** blocking wait and **N** independent timers. A timer is not "the" `blockedOn` slot. Registering a timer must not cancel the blocking wait, and firing a timer must not leave the blocking wait armed.

## a. Threading rule (ADR 0013 §1, re-derived)

ADR 0013 §1 (accepted) confines mutable `Fiber`, `Linker`, `Loader`, and `Dispatcher` state to the single thread in `Dispatcher.run`, and says cross-thread use for Goals 0008/0009 requires re-derivation under INV-RTS-004 and an ADR if an observable promise changes. That re-derivation has not been accepted. The repairs wrote cross-thread MVar/STM/timer code anyway. That is the gap.

Proposed rule, for a future ADR, not adopted here:

1. **Confined to one capability** (plain fields, no cross-thread reads): a fiber's stacks, registers, `next`, fuel, and its capability run-queue node, except for the single wait word in (b). The capability that runs a fiber is the only thread that executes its Haskell code.
2. **Shared across carrier threads:** `MVar`, `TVar` / STM watch sets, thunk black-hole state and its waiter list, the timer heap, the NIO registration table, and the throwTo sender list.
3. **Guard for each shared object:** **one lock per object** (one lock per `MVar`, one per thunk waiter-list, one per `TVar` commit, one for the timer heap, one for the NIO table, one for the throwTo sender list). Under that lock the object's queues, payload, and fullness are plain fields. There is no CAS on those fields.

**Is a CAS still required?** Yes, but only on the fiber wait word in (b), not on the MVar payload. The object lock decides *which* fiber receives a value. The fiber CAS decides *whether this waker still owns that fiber*. R3-1 is what happens when those two decisions are one racy CAS on `EMPTY`/`FULL` plus plain stores of `value` outside the winner. A lock per MVar removes the need for that CAS. The fiber CAS remains because the waker's carrier is not the fiber's capability, and ADR 0013 §1 forbids plain cross-thread writes to the rest of the fiber.

Lock order, fixed and small: take at most one object lock; then CAS the fiber; then drop the lock; then enqueue the fiber on its capability from outside the object lock. Never take a second object lock while holding the first (this is the constraint R3-12 already violates by calling `ready` inside N `commitLock`s). Never take an object lock while holding a capability run-queue lock.

## b. Fiber wait state machine

States: `RUNNING`, `BLOCKED(token)`, `READY`, `DONE`.

The wait word is one atomic: state plus the current token. Tokens are never reused for that fiber.

Legal transitions (all CAS on that word; anything else is a fault):

| From | To | Who |
|---|---|---|
| `RUNNING` | `BLOCKED(t)` | the fiber's own capability, inside `park`, after the resume `Info` is installed (see d) and after the fiber is linked into exactly one wait structure under that structure's lock |
| `BLOCKED(t)` | `READY` | a waker that presents `t` and has already removed the fiber from that wait structure under the structure's lock |
| `BLOCKED(t)` | `RUNNING` | cancel/async on the same capability when the wait ends in an exception rather than a value (throwTo, timeout, black-hole owner death) |
| `READY` | `RUNNING` | the fiber's capability, when it dequeues the fiber, exactly once |
| `RUNNING` | `DONE` | the fiber's capability, when the thread finishes |
| `READY` | `DONE` | forbidden. A waker that observes `DONE` loses |
| `DONE` | anything | forbidden |

A waker **must** win `BLOCKED(t) → READY` on the current token before it may write a result register, clear any other edge, or enqueue the fiber. A stale token loses and does nothing: no payload store, no queue removal retry that delivers, no `ready`.

Enqueue is idempotent on `(fiber, generation)`: a fiber is on at most one capability run queue, and only in `READY`.

One blocking wait is the `BLOCKED(t)` edge. N timers are a side table of `(timerId, timerToken)` that do not occupy `blockedOn`. Firing timer `k` attempts its own token. If the timer is an interrupt of the blocking wait, it must first run that wait's `cancel(fiber, t)` and only then transition the fiber. If cancel loses, the timer does not ready the fiber.

## c. Cancellation

Every block kind implements one operation:

```text
Blocker.cancel(fiber, token) -> removed | lost
```

Exactly-once removal from that kind's queue. `instanceof` chains in `clearBlockForAsync` go away; the blocking wait's `Blocker` is the only arm, and the timer table is cancelled by walking the fiber's timer set, each with its own token. throwTo sender is a `Blocker` (today it is not).

Four races, all decided by the token CAS plus the object lock:

1. **Cancel after wake.** The waker already won `BLOCKED(t) → READY` and removed the fiber. `cancel` does not find the fiber in the queue and its CAS fails. It returns `lost`. It must not null a payload and must not ready again.
2. **Wake after cancel.** `cancel` won the token (or bumped it) and unlinked the fiber. The waker's CAS fails. The value stays in the `MVar` or is given to a different waiter still in queue. The cancelled fiber is not enqueued.
3. **Double cancel.** The second call sees the fiber absent and the token already consumed. It returns `lost`. Queue removal is idempotent.
4. **Cancel during hand-off.** The hand-off holds the object lock from "dequeue" through "CAS the fiber". Cancel either runs entirely before that (waker finds an empty queue or a mismatched token) or entirely after the CAS (cancel loses). There is no window where both the waker and the cancel path deliver.

R3-1's late-taker hand-off (`value = null; setRelease(EMPTY)` after a winning CAS, without the loser undoing `value = v`) is forbidden by this order: the payload is written only after the fiber CAS wins, and only one winner exists.

## d. How timeout, throwTo, async unwind, black-hole resume, and BLOCK compose

**timeout.** `timeout t action` arms one timer and parks the action on its real wait (MVar, STM, …). On fire: `cancel(fiber, blockingToken)` on that wait, disarm every STM watch and the STM resume body (R3-3: today `TimerService.fireDue` clears `blockedOn` and does not cancel watches, so `Scheduler.step` reruns the abandoned transaction), then CAS the fiber. On success, raise the timeout exception through the explicit stack. A later put or STM commit sees a stale token and must not deliver.

**throwTo delivery.** The target's capability is the only thread that raises into the target. A sender parks as `BLOCKED(senderToken)` on the throwTo `Blocker`. If the sender is killed, `cancel(sender, senderToken)` removes it from `throwToSenders` before any later delivery. Delivery that finds the sender `DONE` or on a different token loses (R3-8). `clearBlockForAsync` on the *target* cancels the target's blocking wait and its timers; it does not ready the target twice.

**Async unwind of a black-hole owner.** `revertBlackhole` takes the owner token. The token-free overload is deleted. A non-owner unwind loses the CAS and leaves the owner's `BLACKHOLE` in place (R3-6: today `ThunkUpdate` calls the overload without a token, so the checked method is dead).

**Multi-waiter black hole (R3-5, RC-6).** Publishing the indirection and then readying every waiter into one shared one-shot `ApStack` is illegal: the second enter faults `"ApStack entered twice"`. Each waiter parks with its own saved continuation (`FrameSnap` / resume `Info` on that fiber). Wake restores that fiber's snap and CASes that fiber. The `ApStack` is per fiber, or it refuses a second enter only for the same fiber generation, not for the next waiter.

**BLOCK resume (RC-2).** Tie to the existing RC-2 note, option A as the required entry and option B as the later compiler shape. Every producer of `Abi.BLOCK` goes through one `park(fiber, resumeInfo, blocker)`:

- install `resumeInfo` in `f.next` (a re-enter that does not push the frames again),
- link the fiber into the blocker under the blocker lock,
- CAS `RUNNING → BLOCKED(t)`.

There is no other way to return `BLOCK`. That is what makes RC-2 and a missed cancel the same missing call, instead of two independent bugs. The RC-2 note's option A (runtime re-enter `Info`) is the interim SPI; option B (compiler-installed resume label) replaces the hand-rolled `JustEnter` once codegen owns the site. Hand-installed `JustEnter` in SelfCheck / LitmusCheck stays a harness aid only until those tests go through `park`.

**STM retry budget (R3-4).** A passed `reruns` counter that is never compared is not a bound. The retry loop compares the counter and raises when it trips. It does not recurse on the Java stack. Unwind uses the explicit Haskell stack (`INV-STACK-005`).

## e. Test method that makes this class visible before review

A defect of this class is invisible to a test that never has two winners. The repair3 review measured that: `MVarCheck` passes on the parent and the tip because its only concurrent case is one putter and one taker using `tryTake`, which never enqueues; 4×4 traffic lost and duplicated values only at the tip.

Required harness, in two layers, both gated:

1. **Deterministic interleaving.** One controlled scheduler. Every park, cancel, lock acquisition, token CAS, and queue mutation is a yield point. Schedules are either enumerated up to a bound or drawn from a recorded seed. The same schedule replays. Invariants checked after every step and at the end:
   - value conservation: multiset of successful puts = multiset of successful takes plus the cell contents; no duplicate delivery; no null take of a value that was put;
   - a fiber is on a run queue at most once;
   - `DONE` is never readied;
   - after completion, no timer, STM watch, MVar link, or throwTo sender edge still names the fiber;
   - black-hole waiters that resume do not share one `ApStack` generation;
   - a retry budget trips as a Haskell exception, not `StackOverflowError`.
2. **Real-thread stress**, same invariants, seeded, bounded rounds (the repair3 probe shape: two putters racing a CAS; 4×4 MVar traffic; `timeout` on `takeMVar`; STM watch still armed after timeout; two black-hole waiters; throwTo sender killed while parked). Stress does not replace (1). It catches a schedule the enumerator did not list.

Wire both into one Makefile target (name when implemented: `rts-wait-litmus`) and add that target to `check` / `CHECKS` in the same commit as the harness. A suite with no driver is not a test (`Repair2Check`, 26 R2 cases, has none).

**Vacuous harnesses to replace, not extend:**

| Harness | Why it cannot see the defect |
|---|---|
| `MVarCheck` concurrent case (1 putter, 1 taker, `tryTake`) | never enqueues; R3-1 is invisible |
| R2-3 test that asserts only "no throw" | an unbounded loop also does not throw; R3-4 |
| m10 / timer tests that never fire the timer against a live MVar or STM watch | R3-2 and R3-3 |
| `Repair2Check` with no Makefile driver | the R2 corpus never runs in `check` |
| SelfCheck / LitmusCheck hand-installed `JustEnter` | hides RC-2; keep only as a control that the RTS path does not need the hand install |

Failing-first: each invariant test must fail on the frozen repair3 tip `27fe23bf` (or on a fixture that replays that tip's interleaving) before the protocol implementation is claimed. That checkout is evidence. It is not a branch to patch.

## f. Options

### Option 1 — recommended — one lock per shared object, one CAS on the fiber wait word

As in (a)–(d). MVar payload and queues are plain under the MVar lock. Cross-thread ownership of a fiber is only the wait-word CAS. `park` is the only BLOCK entry.

| Trade-off | |
|---|---|
| For | Matches ADR 0013 §1's demand to name the guard. Eliminates R3-1's "store payload then CAS" window. One cancel SPI for every kind, including throwTo. Reviewers can point at a lock and a CAS instead of an `instanceof` chain. |
| Against | Lock order is a new invariant. STM today wakes inside `commitLock` (R3-12). Every existing waker must move `ready` outside the object lock. A missed `park` site still compiles. |

**Strongest objection to recommending option 1.** The lock order is easy to violate in the direction that deadlocks or that re-introduces lost wakeups. Timer fire must cancel an MVar wait. If the timer heap lock is held and the MVar lock is then taken, while a putter holds the MVar lock and tries to cancel a timer, the two locks deadlock. If the mitigation is "drop the timer lock before taking the MVar lock", a second fire can run in the gap unless the timer token was already consumed. The protocol's answer is: consume the timer token under the timer lock, drop it, then `cancel` the MVar under the MVar lock, then CAS the fiber. That only works if consuming the timer token is itself exactly-once. A reviewer can fairly say we have only moved the exactly-once proof from the MVar CAS onto the timer token, and the last three rounds show we do not notice a token that is passed and never checked (R3-4, R3-6). The test method in (e) is the objection's required answer: the four cancel races are enumerated schedules, not comments. If those schedules are not in the gate, option 1 is not safer than repair3.

### Option 2 — one RTS lock for all shared objects

Every MVar, thunk waiter list, TVar, timer, NIO table, and throwTo list shares a single lock. The fiber wait word can stay plain if that lock is also held by the capability for every fiber transition (then there is no cross-thread fiber write at all).

| Trade-off | |
|---|---|
| For | One order. The four races collapse to "whoever holds the lock". Easiest to get right. Closest to ADR 0013 §1's original single-thread confinement, widened by exactly one lock. |
| Against | All capabilities serialize on every take, put, black-hole wake, and timer tick. Goals 0008–0010's multi-capability story becomes a single queue. Fine as a correctness scaffold, not as the long-term machine. |

### Option 3 — CAS on every shared field, no object locks (status quo, continued)

Keep repairing `MVar.STATE`, plain `value`, and `ArrayDeque` with more CASes and more tokens.

| Trade-off | |
|---|---|
| For | No lock-order design. Looks like the ADR 0013 thunk table, which does use CAS for claim and release for publish. |
| Against | That table was accepted for thunks under a written confinement contract and litmus plants. It was not accepted as a pattern for MVar queues. Three rounds of CAS patches each shipped a new CRITICAL the tests did not run. R3-1 is this option. Not recommended. |

## What this note does not do

- It does not choose option 1. The operator chooses after a fresh read-only adversarial review.
- It does not amend ADR 0013. A future accepted ADR would re-derive §1 for Goals 0008–0010 if option 1 or 2 changes the observable confinement promise.
- It does not patch `jvm/rts`, register a goal, or move Goal 0010.
