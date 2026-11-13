<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.7 — RTS interface freeze

Freeze of wait/wake ownership SPIs for Goal 0023 and the blocking half of
Goal 0024. Not an ADR. Does not reopen Goals 0006–0010 acceptance criteria.

**Status:** frozen for Wave 1 implementers (r2).  
**Sources:** `WAIT-WAKE-PROTOCOL-OPTIONS-r3.md` (WE-1, WE-3, WE-5, WE-11);
operator D2 (`docs/research/OPERATOR-DECISIONS-2026-09-22.md`); wave plan W0.7;
independent review `oracle/0000/evidence/2026-09-22-w0.7-independent-review/REVIEW.md`.

## 1. Scope

Java interfaces and factories under `ghcjvm.rts`, plus ownership rules for
every `Fiber` field. Behaviour change is limited to what the interfaces need:
`Fiber` implements `Stack`; `park` / `Blocker` / `Waker` / `ResumePoint` exist
for Goal 0023 to compile against; legacy `clearBlockForAsync` remains for
pre-park producers.

**Out of scope:** rewriting MVar / Thunk / STM / Timer / NIO producers;
Scheduler inbox apply; compiler resume labels (RC-2 option B); oracle edits;
editing W0.1-owned `NORMATIVE_DOCS` pin tables (F7-6 pin requested separately).

## 2. SPI inventory

| SPI | Path | Role |
|---|---|---|
| `Stack` | `jvm/rts/src/ghcjvm/rts/Stack.java` | Explicit stack machine; `Fiber` implements |
| `ResumePoint` | `…/ResumePoint.java` | RC-2 resume descriptor |
| `ReEnter` | `…/ReEnter.java` | Runtime option-A `Info` (`<re-enter>`, `refArgs=1`) |
| `Blocker` | `…/Blocker.java` | `link` + `cancel(fiber, token)` + interruptibility |
| `CancelResult` | `…/CancelResult.java` | `REMOVED` / `LOST` / `NOT_INTERRUPTIBLE` |
| `Interruptibility` | `…/Interruptibility.java` | incl. `DEFERRED_TO_CALL_RETURN` |
| `Waker` | `…/Waker.java` | `postToOwner(fiber, message)` |
| `Message` (+ variants) | `…/Message*.java` | Sealed wake / throwTo / hand-off / black-hole / blocked-indefinitely / shutdown |
| `FiberState` | `…/FiberState.java` | `RUNNING\|BLOCKED\|READY\|DONE` (stored on `Fiber.state`) |
| `Fiber.park` | `…/Fiber.java` | Sole intended `Abi.BLOCK` entry (WE-1) |
| `Info.reEnter()` | `…/Info.java` | Factory alias for `ReEnter.frame()` |
| `RtsLock.LOCK` | `…/RtsLock.java` | D2 single shared-object lock |
| `Capability.drainInbox` | `…/Capability.java` | WE-3 drain at dispatcher safe points |

`Abi` status / mask ints are unchanged. Cancel and interruptibility live in
separate enums, not new ABI constants. Mechanical pin:
`RtsIfaceCheck.IFACE_INVENTORY_PIN` (method-descriptor fingerprint, Message
record components, and `park` / `reEnter` / `drainInbox` / `Message.target`
SPI signatures — F7R-4).

**Message vocabulary (complete — Wave 1 must not edit `Message.java`):**

| Type | Fields | Notes |
|---|---|---|
| `MessageWakeup` | `target`, `token` | ABA via park token |
| `MessageThrowTo` | `target`, `sender`, `exception`, `maskAware` | owner always releases sender |
| `MessageHandOffComplete` | `target`, `token`, `payloadSlot` | W1.3 |
| `MessageBlackHoleWake` | `target`, `token` | W1.7 |
| `MessageBlockedIndefinitely` | `target`, `exception` | Goal 0012 shape; no detection claimed |
| `MessageShutdown` | `target` | WE-3 shutdown settle |

`WaitEdge.Kind` includes `MVAR`, `BLACK_HOLE`, `THROWTO_SENDER` (WE-9).

## 3. Contracts

### 3.1 `park` / `ResumePoint` (RC-2)

```text
park(fiber, blocker, edge) -> token
  // owning capability; blocker guard held (RtsLock.LOCK for D2 first impl)
  // pre: RUNNING; registers, stack, f.next hold all live state (INV-STACK-003)
  //      including ResumePoint (ReEnter or compiler RETURN_POINT)
  // does: blocker.link; bind token (WaitEdge identity, WE-9);
  //       state = BLOCKED; set blockedOn + waitToken
  // returns while guard held; caller releases after return
  // post-park until Dispatcher returns BLOCK: zero Fiber R/W on parking carrier
```

Every producer of `Abi.BLOCK` must go through `park` (Goal 0023 wires this;
legacy sites may still return BLOCK directly). `Dispatcher` BLOCK arm still
returns `Abi.BLOCK` without rewriting `f.next`. In checking mode, a fiber that
set `waitToken` via `park` must have a resume `Info` in `f.next`.

`ReEnter` is a shared singleton with `refArgs=1`: `r[0]` holds the wait target
on resume. Resume through `Dispatcher.run` in checking mode must accept that
register.

### 3.2 `Waker` / `postToOwner` (WE-3) and D2 lock

Sole funnel for cross-fiber effects. Owner drains via
`Capability.drainInbox()` at dispatcher safe points (CONTINUE before block,
YIELD, BLOCK before return); not under `RtsLock.LOCK`; forward on `capId`
mismatch; `MessageWakeup` on DONE refuses; `MessageThrowTo` on DONE still
releases sender; shutdown applies or fails every undrained message.

**Named lock:** `RtsLock.LOCK` — D2's single shared-object lock for every
wait-resource critical section until a later goal subdivides.

**Release/acquire edge (INV-RTS-004 / WE-2):** a foreign carrier writes result
registers and resume `Info` under `RtsLock.LOCK`, then `postToOwner`. The
happens-before edge to the owner's later read is either (a) the unlock of
`LOCK` after that write, or (b) the owner's acquisition of the posted
`Message`. Goal 0023 must not silently replace this edge.

Interface-only inbox apply in W0.7; Scheduler adapter is Goal 0023. This freeze
does not claim single-threaded evidence of FIFO append ordering.

### 3.3 `Blocker.cancel` + lost-cancel (WE-5)

Three-way outcome consumed by `Dispatcher.pollAsync` / `AsyncHarness.tryDeliver`:

| Result | Meaning | Delivery |
|---|---|---|
| `REMOVED` (won) | Unlinked; wait did not complete | Raise **now** |
| `LOST` | Hand-off already completed — do not undo | Queue for the **next** safe point; wait state left |
| `NOT_INTERRUPTIBLE` | Mask or kind forbids unlink | Leave request pending; no unwind |

Interruptibility comes from `Blocker.interruptibility()` and `Fiber.mask`, not
from `blockedOn != null`. Normative cancel mechanism for park waits is
`Blocker.cancel`; `WaitEdge.tryCancel` is Goal 0010 edge settlement and is not
the park-token path.

A `LOST` outcome makes the fiber *not blocked* for delivery purposes although
`blockedOn`/`waitToken` stay until the owner wake applies. The request becomes
`deferredAsync` and records the lost wait's token. It is raised at the first
safe point where `mask == UNMASKED`, or `mask == MASKED_INTERRUPTIBLE` while the
fiber is parked on a *different* wait whose interruptibility is
`INTERRUPTIBLE`; never under `MASKED_UNINTERRUPTIBLE` (GHC RaiseAsync.c:276–283,
380–388; ThreadPaused.c:214). The deferred request is an ordinary entry of the
target's LIFO pending order at the time of LOST; a later request is raised
before it (RaiseAsync.c:523–524, 573–576).

Waits not yet implementing `Blocker` declare interruptibility by kind:
TVar/STM, timer, NIO → `INTERRUPTIBLE`; `Thunk` (black hole) → `UNINTERRUPTIBLE`
(RaiseAsync.c:404–409). Interruptibility is consulted only under
`MASKED_INTERRUPTIBLE`; an `UNMASKED` target is always unlinked and raised,
including a black hole (RaiseAsync.c:410–418).

**TT-5b (operator 2026-09-24):** harness fixtures that used `blockedOn = new
Object()` for an interruptible wait (AsyncCheck `deliveryMaskMatrix` blocked
cells; SchedCheck `throwTos` blocked cells — eight matrix cases) use an
explicit interruptible `StubBlocker`. Assertions and expected results are
**unchanged** (not a weakening).

### 3.4 `Stack`

`Fiber` implements `Stack`. Public push/pop/reserve semantics are unchanged.
`depthWords` / `depthRefs` / `summary` delegate to the existing stack-depth
and `stackSummary` methods. Segment restore stays package-private.

### 3.5 Seams (WE-11)

Only `park` and `postToOwner` are Goal 0023 harness preemption seams.

### 3.6 Message reachability (REACHABILITY-AND-GC §4)

A queued `Message` holds a strong `Fiber` reference. It is a **scheduler
administrative root** owned by the capability inbox. It is not
`WaitEdge.EdgeClass.ADMIN_ONLY` and not `RESOURCE_TO_WAITER`. Goal 0012 adds
the row to the edge-classification table; W0.7 freezes the obligation so an
inbox cannot appear unclassified (INV-HEAP-002).

## 4. Ownership table — every `Fiber` field

Legend: **Owner** = capability owning `capId`; **Self** = carrier inside
`Dispatcher.run` / `Code`; **Foreign+lock** = carrier holding `RtsLock.LOCK`
(D2); **Publish** = `postToOwner` publisher; **Test** = harness / checking.

| Field | Read | Write | Notes |
|---|---|---|---|
| `w` | Self; Foreign+lock | Self; Foreign+lock | Hand-off payload under lock (WE-2) |
| `r` | Self; Foreign+lock | Self; Foreign+lock | Same; `takeR` clears |
| `ws` / `rs` / `wsp` / `rsp` / `rhw` | Self | Self | Never foreign |
| `committedW` / `committedR` | Self | Self | Spill/restore |
| `next` | Self; Owner; Foreign+lock | Self; park/ResumePoint; Foreign+lock; Owner | RC-2 currency |
| `fuel` / `fuelReset` | Self | Self / ctor | |
| `yields` | Test; Self | Dispatcher YIELD | |
| `framesPushed` | Test; Self | Self | RC-2 regressions |
| `id` | Anyone | Owner | |
| `capId` | Anyone | Owner (`migrate`) | Drain forwards on mismatch |
| `yieldToScheduler` | Dispatcher | Self / Scheduler | |
| `inAccelerator` | Test | Accelerator / Self | |
| `scheduler` | Self; legacy wakers | Owner / ctor | Ready goes through `postToOwner` after 0023 |
| `state` | Owner; Self; Test | **park / Owner wake / Owner cancel / Self (dispatch entry)** | WE-1: READY→RUNNING at CONTINUE |
| `blockedOn` | Owner; Self; legacy | **park / Owner cancel / Owner wake** | Foreign clears illegal |
| `waitToken` | Owner; Self | **park / Owner cancel / Owner wake** | WaitEdge identity |
| `deferredAsync` | Dispatcher / AsyncHarness | Dispatcher LOST path; Owner throwTo apply (LOST); Owner death drain | WE-5 defer; W1.6-r2 Rev 1 |
| `stmWatchTokens` | Self / STM | Self / STM | |
| `stmResumeBody` / `stmResumeTrace` | Scheduler / STM / Test | STM | |
| `stackLimit` | Self | ctor | |
| `limitDisabledForTest` | Self | package test | |
| `checking` | Dispatcher | ctor | |
| `mask` | Owner / AsyncHarness | Self (mask frames) | |
| `raised` | Self / unwind | Self; Owner async | |
| `deliveringAsync` | Dispatcher | Owner deliver / raise | |
| `skipAsyncPoll` | Dispatcher | Self / catch | |
| `asyncHarness` | Dispatcher / Owner | Scheduler ctor; Owner `migrate` re-point | Per-capability; W1.6-r2 Rev 1 (was "Test \| null in production") |
| `pending` | Owner | Owner enqueue / poll | owner-only |
| `fault` | Self / launcher | Self | |

**Post-`park` carrier rule (WE-1):** from `park` return until `Dispatcher.run`
returns `BLOCK`, the parking carrier does zero Fiber field R/W.

**Foreign carrier (WE-2):** may write result registers + resume `Info` under
`RtsLock.LOCK`, then must `postToOwner`. Must not clear `blockedOn`, mutate
`pending`, or enqueue the run queue directly. Owner wake apply clears
`blockedOn` / `waitToken` and sets `state=READY`. Owner dispatch
(`Dispatcher.run` CONTINUE entry) sets `READY`→`RUNNING` before running the
fiber (F7R-1).

## 5. Module gate

```text
export TMPDIR=/tmp/jvm-ghc-w0.7-rts-iface-r2
mkdir -p "$TMPDIR" .build/jvm/rts .build/jvm/rts-test
javac --release 25 -Xlint:all -Werror -d .build/jvm/rts \
  $(find jvm/rts/src -name '*.java' | LC_ALL=C sort)
javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/rts-test \
  $(find jvm/rts/test -name '*.java' | LC_ALL=C sort)
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.RtsIfaceCheck
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SchedCheck
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.AsyncCheck
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.StmCheck
```

`RtsIfaceCheck` is also invoked from `SelfCheck`. The `check`-reachable Makefile
target that names `RtsIfaceCheck` is W0.3-r3's `rts-iface-check` (not this
branch's `rts-test` leaf; `check-rts`/`rts-test` are **not** prerequisites of
`check`). `EXPECTED_CHECKS` in `tests/e2e/test_runtime.py` tracks SelfCheck
ok-line count. Normative pin of this document in `NORMATIVE_DOCS` is a W0.1
obligation that must land in the **same batch step** as W0.7 integrate
(`oracle/0000/evidence/2026-09-22-w0.7-independent-review/W0.1-REQUEST-F7-6-NORMATIVE-PIN.md`).

Shape checks here are single-threaded; no concurrency property is evidenced.

## 6. Residual for Goal 0023

- Wire every `Abi.BLOCK` producer through `park` + `Blocker`.
- Implement `Waker` on the scheduler; replace foreign `scheduler.ready`.
- Replace `clearBlockForAsync` arms with `Blocker.cancel`.
- Refine `Fiber.state` atomicity under the named guard; implement inbox apply
  inside `Capability.drainInbox`.
- RC-2 option B (compiler resume labels) is Goal 0024.
- If Goal 0024 emits direct `Fiber.park` calls, add `Blocker` / `WaitEdge` to
  `Loader.RTS_ALLOWLIST` with an `Abi.RTS_ABI` bump.

## 7. Revisions

### Revision 1 — throwTo sender blocks until raise or target death (2026-09-24)

**Authority:** operator decision DO-1 on W1.6-r2 note (`coord/verdicts/W1.6-r2-f01febc7.md`):
MATCH GHC. Own commit; reviewed before depending RTS code. FR-1..FR-6 revise
(`coord/verdicts/W1.6-freeze-rev-do1-cc1798dc.md`).

**Normative behaviour (GHC):** a `throwTo` sender is blocked on
`BlockedOnMsgThrowTo` until its exception is **raised** in the target or the
target **dies**. Release is at the raise site (or death drain), via owner wake —
not a synchronous clear when another caller’s `throwTo` merely runs. Sender
`blockedOn` is the throwTo `Blocker` (per-request; `Exception.cmm:352`
`block_info = msg`), not the target `Fiber` and not the target's own wait.

**Frozen assertion moves (none dropped; each listed with a GHC/design cite):**

| Check id (was) | File | Was | Becomes | Cite |
|---|---|---|---|---|
| `throwto-ack: A still blocked on target` | `RtsIfaceCheck.throwToAckTiedToDelivered` | `senderA.blockedOn == target` | `instanceof Blocker && != target && != target.blockedOn` (per-request Blocker) | `Exception.cmm:352–356` (`block_info = msg`) |
| `throwto-ack: A's request delivered` via `s.async.lastRaised()` | same | shared `s.async.lastRaised().exception == exA` | `target.asyncHarness.lastRaised()` with `exception == exA && sender == senderA` (per-owner; DN-3) | DN-3 per-owner harness; raise/wake `Threads.c` `tryWakeupThread` / `BlockedOnMsgThrowTo` |
| `throwto-ack: A released when its exception raised` | same | `senderA.blockedOn == null` after B’s call raises A | **kept** — release when **A’s** exception is raised | `Threads.c` `tryWakeupThread` case `BlockedOnMsgThrowTo`; `RaiseAsync.c:318–343` |
| `throwto-ack: B waits; B's request still pending` | same | `senderB.blockedOn == target` | `instanceof Blocker && != target && != target.blockedOn`; pending count 1 | `Exception.cmm:352–356`; pending `RaiseAsync.c:523–524` |
| `OU-2 P5: A still blockedOn` | `OwnershipCheck` OU-2 P5 | `senderA.blockedOn == taker` | same per-request Blocker identity (`!= taker && != taker.blockedOn`) | `Exception.cmm:352–356` |
| `OU-2 P5: A acked (blockedOn cleared)` | same | cleared when A’s exception raised | **kept** (GHC raise-site release) | `Threads.c` `tryWakeupThread` / `BlockedOnMsgThrowTo` |
| `OU-2 P5: B waits pending` | same | `senderB.blockedOn == taker` | per-request Blocker identity; pending count 1 | `Exception.cmm:352–356` |

Also cite (pooled context): `RaiseAsync.c` 318–343, 523–524, 551–557, 573–576,
594–613; `Schedule.c` ~1343 (death drain).

**FR-6 — slice B fixture allowance (assertions unchanged):** under note SPI option
(a), `Scheduler.throwTo` returns `"blocked"` without parking. The four frozen
checks below stay red until slice B parks the sender after `throwTo` (ResumePoint
in `next`, then `Fiber.park` on the throwTo `Blocker`). Slice B may edit **only**
those fixtures to add the park; assertion names and predicates above stay.
Permitted reds until the freeze+slice-B combined tip is green (`make check`):

1. `throwto-ack: A blocked on throwTo Blocker` (`RtsIfaceCheck`)
2. `throwto-ack: B waits on throwTo Blocker; B's request still pending` (`RtsIfaceCheck`)
3. `OU-2 P5: A blocked on throwTo Blocker` (`OwnershipCheck`)
4. `OU-2 P5: B waits on throwTo Blocker pending` (`OwnershipCheck`)

Related gate cases that still require `"blocked"` ack (O2T-2 foreign throwTo,
OT-1 P1) **keep** the ack assertion; fixtures gain ResumePoint / park SPI with
W1.6 slice B (not dropped).

**Also in this Revision 1 tip:**
- TT-5 §3.3 additive paragraphs: LOST-means-deferred (with GHC cites),
  interruptibility-by-kind for non-`Blocker` waits, UNMASKED black-hole raise.
- TT-5b StubBlocker fixture swap in `AsyncCheck` / `SchedCheck` (two fixture
  sites covering the blocked matrix cells; assertions unchanged).
- §4 writer rows: `deferredAsync` includes Owner throwTo apply (LOST) and Owner
  death drain; `asyncHarness` is Dispatcher/Owner (Scheduler ctor; migrate
  re-point) — was "Test | null in production".

**Integration:** this revision integrates **only** in the same batch as slice B,
immediately before it, and only when `make check` is green on the combined tip.
No xfail. Do not FF this tip alone onto master.

## Amendment (2026-11-13): Capability-local RUNNING scratch registers & parked handoff slots

**Authority:** TODO.md ADR-amendment experiment (24 B sealed `Thunk` /
`SP_SINGLE_CAPABILITY` / capability-local scratch row): moving only the 3 KB
256-slot `RUNNING` call-scratch arrays onto `Capability` while retaining small
parked wakeup handoff slots on `Fiber` preserves WE-1/WE-2 foreign handoffs
under `RtsLock.LOCK` verbatim while cutting per-`Fiber` footprint (~3,104 B of
`long[256]` + `Object[256]` per spawned fiber, ~75% of a spawned fiber) and
keeping active registers L1-hot across switches (`thread-ring`,
`mvar-pingpong`).

**What changes.** Each `Capability` owns one `final long[] scratchW` (2,064 B)
and one `final Object[] scratchR` (1,040 B) of `Fiber.REG_CAPACITY` (256)
slots. `Fiber.w` / `Fiber.r` become non-final references: while a scheduled
fiber is `RUNNING` (mounted) they alias the owning capability's scratch;
while it is `READY` queued or `BLOCKED` parked (unmounted) they are the
shared zero-length `UNMOUNTED_W` / `UNMOUNTED_R`, and the live resumption
state rests in compact per-fiber slots — `long parkW0, parkW1`, `Object
parkR0, parkR1`, plus rare overflow `long[] savedW` / `Object[] savedR`
(allocated only when a yield/park unmounts with `liveWords > 2` or `liveRefs
> 2` at the safe point). Both `Codegen.java` and `native-hs` plan modules
keep emitting `getfield ghcjvm/rts/Fiber.w : [J` / `getfield
ghcjvm/rts/Fiber.r : [Ljava/lang/Object;` while the fiber is `RUNNING`: field
names, descriptors, and mount-time array lengths are unchanged, so the
bytecode contract is 100% compatible.

**Mount/unmount protocol.**
Mount (owning carrier at `Dispatcher.run` entry): bind `f.w =
cap.scratchW; f.r = cap.scratchR`, restore the parked live prefix
(`parkW0/1` → `w[0..1]`, `parkR0/1` → `r[0..1]`, or the full `savedW` /
`savedR` when non-null, clearing the `savedR` references for GC). Re-mount
on the same scratch is a no-op and never restores over live registers.
Unmounted fibers that never ran stage their entry action in the parked
slots (`forkConfigured` writes `parkR0`), restored at first mount.
Save at `YIELD` (to the scheduler), `PARK` (inside `Fiber.park`, before
`RtsLock.LOCK` / `blocker.link`, while still confined to the parking carrier
per WE-1), and every terminal dispatch exit: snapshot the two parked slots
unconditionally (above-extent slots are null by the live-extent invariant,
so the restore is exactly the pre-park array state, owner handoffs and
`DONE` results included), allocate overflow only past two live slots, null
the mounted reference prefix so the next fiber never observes stale
references, and detach to the zero-length sentinels. The `BLOCK` return path
is a WE-1 no-op (`park` already detached); `Dispatcher.run`'s exit detach
reads only the already-stable mount refs. Standalone fibers (`new Fiber()`,
no capability) keep private 256-slot banks for life and never mount or
unmount, so existing direct unit tests (`f.w[0] = ...; Dispatcher.run(f)`)
are unaffected; only scheduler-spawned fibers (`forkConfigured`,
`newRoot`, finalizer spawns via `newScheduledFiber`) start unmounted.

**Foreign wakeup handoff (WE-2, under `RtsLock.LOCK`).** Writers that do not
own the target use `Fiber.writeHandoffRef0` / `writeHandoffWord0` (plus
slot-indexed `writeHandoffRef` / `writeHandoffWord` / `readHandoffRef` for
the MVar slot-1 payload): the mounted array lane when bound, the parked
slots (mirrored into the overflow banks when present) when queued or parked.
Converted writers: `MVar.postHandOff` / `consumePut` / putter-payload read,
`Scheduler.applyFdReadyComplete` / `applySafeIoComplete`. `Thunk.postWake`
is untouched: it already writes nothing (BH-2 — park installed `r[0]` for
`ReEnter`), and the mount restores `parkR0` to `r[0]` before the resume runs.

**Root tracing (INV-HEAP-002).** The GC snapshot reconstructs the
full-capacity `rRegs` lane from the parked slots / overflow banks for
unmounted fibers (`Fiber.snapshotRefBank`, wired into
`RootSnapshot.captureFiber`; `resumeSnap` likewise), so the pass traces
`parkR0` / `parkR1` / `savedR` exactly like live registers and the frozen
lane geometry (and every handoff-slot bound check) is identical for both
states. `WeakTrace` / `ThreadCensus` consume the snapshot unchanged.

**§4 ownership-table delta** (all other rows unchanged):

| Field | Read | Write | Notes |
|---|---|---|---|
| `Fiber.w` | Self (mounted); Foreign+lock via helper | mount / park+exit save (Self); Foreign+lock via helper | Non-final since W14-2; array lane when mounted, `UNMOUNTED_W` when parked |
| `Fiber.r` | Self (mounted); Foreign+lock via helper; snapshot | mount / park+exit save (Self); Foreign+lock via helper; snapshot | Non-final since W14-2; array lane when mounted, `UNMOUNTED_R` when parked |
| `Fiber.parkW0/parkW1` | mount (Self); snapshot; Foreign+lock via helper | park+exit save (Self); Foreign+lock via helper | Word handoff; never GC roots |
| `Fiber.parkR0/parkR1` | mount (Self); snapshot; Foreign+lock via helper | park+exit save (Self); Foreign+lock via helper | Ref handoff (`r[0]` for `ReEnter`); traced like live regs |
| `Fiber.savedW/savedR` | mount (Self); snapshot; Foreign+lock via helper | park+exit save (Self); Foreign+lock via helper | Overflow only (`live > 2`); mount clears `savedR` |
| `Capability.scratchW/R` | Self (mounted fiber) | mount bind (Self) | One 256-slot lane pair per capability; L1-hot across switches |

`RtsIfaceCheck.IFACE_INVENTORY_PIN` is unchanged by this amendment: the pin
covers method descriptors, `Message` record components, and SPI signatures
only — no field shapes, no new SPI methods (`mount` / `saveAndUnmount` /
`snapshotRefBank` are package-private; `writeHandoff*` / `readHandoffRef`
are plain overloads on the existing `Fiber` surface).

