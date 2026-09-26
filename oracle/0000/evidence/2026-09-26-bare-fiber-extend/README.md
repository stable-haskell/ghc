<!-- SPDX-License-Identifier: Apache-2.0 -->
# Evidence — Bare-Fiber extend (RtsIface / Self / Litmus / Async / Stm)

**Date:** 2026-09-26  
**Base tip:** `b0ab688c`  
**Authority:** `coord/verdicts/W1.GOV-BARE-FIBER-d7a9e5ec.md`;
prior census `oracle/0000/evidence/2026-09-26-bare-fiber-audit/README.md`;
RF-1 pattern `2df665ec` / `oracle/0000/evidence/2026-09-26-mvar-reg-fiber/`.

Labels: **FACT** / **INFERENCE**.

## Criterion (FACT)

Same as MVar-REG / prior census: **production path covered = yes** iff the
**gated** path constructs the fiber via `Scheduler.newFiber` /
`MVarCheck.newUnqueued` (dequeue after spawn), not bare `new Fiber(...)` alone.

`Fiber.checking` is `final`. `Scheduler.newFiber` always uses
`new Fiber(Abi.DEFAULT_FUEL, 64, false)`. Sites that require `checking=true`
or a non-default stack limit cannot be converted without changing the gated
assertion surface; they stay bare and are marked **no**.

## Converted this WP (FACT)

Gated wake / hand-off / throwTo (or R-4/R-5 commit identity) that rested only
on bare construction:

| File | Method | Construction now |
|------|--------|------------------|
| `RtsIfaceCheck` | `parkTwiceThroughDispatcher` (repark/cancel wake) | `MVarCheck.newUnqueued` |
| `RtsIfaceCheck` | `wakerMessageShape` (Wakeup / ThrowTo / HandOffComplete) | `newUnqueued` ×2 |
| `RtsIfaceCheck` | `cancelResultThreeWay` (throwTo ×3) | `newUnqueued` |
| `RtsIfaceCheck` | `deferredRespectsMask` (throwTo + LOST defer) | `newUnqueued` |
| `AsyncCheck` | all former 8 `new Fiber(` sites | `registeredForDispatcher` → `newUnqueued`; `yieldToScheduler=false` so `Dispatcher.run` still delivers at yield sites |
| `StmCheck` | `runR4LockOrderNoDeadlock` AB/BA fibers | `newUnqueued` |
| `StmCheck` | `runR5SnapshotSerializability` reader + `commitWrite` | `newUnqueued` |

`throwToAckTiedToDelivered` / `drainCapabilityInbox` were already `s.newFiber`.
STM wake/retry corpus (`remediation*`, `stmOrElse`, …) was already `s.newFiber`.
MVarCheck dual O2T-4 unchanged (RF-1).

**Not converted (tip budget + `checking` / stack-limit):** SelfCheck (23),
LitmusCheck (10), LiveExtentScan (1). L3 lost-wakeup and SelfCheck thunk
waiter are wake-shaped but require `checking=true`.

No production `jvm/rts/src/**` edits. No assertion text weakened.

---

## Inventory (parent counts → this tip)

Parent bare `new Fiber(`: RtsIface 21, Self 23, Litmus 10, Async 8, Stm 4,
MVar 2 dual, LiveExtent 1.

This tip residual bare: RtsIface **14**, Self **23**, Litmus **10**, Async **0**,
Stm **0**, MVar **2** (dual only), LiveExtent **1**.

### RtsIfaceCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L105 `stackSpi` | Stack SPI on a bare `Stack` | **no** | Not wake/hand-off/throwTo; depths would change if `newFiber` pushed `Stop`. |
| L122 `parkRequiresResume` | `Fiber.park` ResumePoint refuse | **no** | Park API unit; not owner wake. |
| L164 `parkLinksAndTransitions` | `Blocker.link` + BLOCKED | **no** | Park API unit. |
| L184 `parkTokenIsEdge` | park token identity | **no** | Park API unit. |
| L200 `parkTwiceThroughDispatcher` | READY→RUNNING repark after cancel | **yes** | Converted; cancel is the wake analogue. DONE refuse L283 stays bare. |
| L283 `parkTwiceThroughDispatcher` (`done`) | DONE refuses park | **no** | Precondition plant; not a wake claim. |
| L309 `blockerCancelLost` | cancel LOST | **no** | Blocker SPI; not `Waker`/`throwTo`. |
| L323 `blockerCancelRemoved` | cancel REMOVED | **no** | Blocker SPI. |
| L337 `blockerNotInterruptible` | cancel NOT_INTERRUPTIBLE | **no** | Blocker SPI. |
| L355–356 `wakerMessageShape` | `postToOwner` six Message variants | **yes** | Converted; includes ThrowTo / HandOffComplete / Wakeup. |
| L395 `reEnterEnter` | ReEnter ENTER | **no** | Stack/info unit. |
| L424 `reEnterThroughDispatcherChecking` (`good`) | checking resume r[0] | **no** | Requires `checking=true`. |
| L434 same (`stale`) | checking stale r[1] | **no** | Requires `checking=true`. |
| L451 `dispatcherParkResumeAssert` (`bad`) | plant no ResumePoint | **no** | Requires `checking=true`. |
| L479 same (`good`) | park+ReEnter BLOCK | **no** | Requires `checking=true`. |
| L501 same (`miss`) | RC-2 FUNCTION after park | **no** | Requires `checking=true`. |
| L549 `cancelResultThreeWay` REMOVED | throwTo after park | **yes** | Converted; uses scheduler `async`. |
| L601 same LOST | throwTo LOST defer | **yes** | Converted. |
| L660 same NOT_INTERRUPTIBLE | throwTo pending | **yes** | Converted. |
| L707 `deferredRespectsMask` | deferred throwTo vs mask | **yes** | Converted. |
| L762–764 `throwToAckTiedToDelivered` | `Scheduler.throwTo` ack | **yes** | Already `s.newFiber` (no bare). |
| L820 `drainCapabilityInbox` | drain + Dispatcher | **yes** | Already `s.newFiber`. |

### SelfCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L75 `liveExtent` planted | stale r[3] | **no** | `checking=true`; live-extent unit. |
| L83 clean | clean DONE | **no** | `checking=true`. |
| L88 popped | pop clears slots | **no** | `checking=true`. |
| L97 unpopped | planted stale stack | **no** | `checking=true`. |
| L119–122 `stackLimit` | reserve vs limit 4 | **no** | Custom `stackLimit`; not wake/throwTo. |
| L777 `thunkEnter` first | evaluate thunk | **no** | `checking=true`. |
| L786 second | share indirectee | **no** | `checking=true`. |
| L798 owner | BH owner publish | **no** | `checking=true`. |
| L808 waiter | BH waiter park/wake | **no** | Wake-shaped; `checking` final — not converted. |
| L845 `cafRegistry` | CAF evaluate | **no** | `checking=true`. |
| L876–883 `papApply` | Apply.word | **no** | Apply unit; default stack. |
| L897 `syncFrames` caught | catch unwind | **no** | Exception frames; not throwTo delivery. |
| L907 masked | mask unwind | **no** | Same. |
| L919 update | update unwind | **no** | Same. |
| L930 overflow | catch stackOverflow | **no** | Custom stackLimit 4. |
| L942 uncaughtOv | uncaught overflow | **no** | Custom stackLimit 4. |
| L953 bypass | disableLimitForTest | **no** | Negative control. |
| L959 throughSeg | RAISE through underflow | **no** | Segment unit. |
| L984 segments | spill second segment | **no** | Segment unit. |
| L1007 trace | StackCapture | **no** | Capture unit. |
| L1021 apply | ApplyFrame unwind | **no** | Apply unit. |

`SelfCheck.main` also runs `RtsIfaceCheck.run()` (converted sites above).

### LitmusCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L178 `l3` waiter | owner/waiter lost-wakeup | **no** | Gated L3; `checking=true` — not converted. |
| L249–250 `l3` w1/w2 | concurrent two-waiter | **no** | Same. |
| L283 `l3` plant waiter | plant lost wakeup | **no** | Plant; `checking=true`. |
| L319 `l4` recover | owner-death revert | **no** | `checking=true`. |
| L342 `l4` plant waiter | permanent BH plant | **no** | Plant. |
| L373–378 `l5` f/g | CAF single eval | **no** | `checking=true`; not wake/throwTo. |
| L406–411 `l5` plant f/g | split-key double eval | **no** | Plant. |

### AsyncCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L53 `deliveryMaskMatrix` | throwTo × mask × site | **yes** | Converted; Goal 0008 gate. |
| L90 `competingAndDeath` | compete n throwTo | **yes** | Converted. |
| L111 same | death pending | **yes** | Converted. |
| L126 same | mask-restore throwTo | **yes** | Converted. |
| L153 `updateApStack` (`f`) | claim/update setup | **yes** | Registered; throwTo is on `g`. |
| L168 `updateApStack` (`g`) | throwTo + ApStack | **yes** | Converted. |
| L191 `nonAllocatingPoll` | yield-site throwTo | **yes** | Converted; `f.fuel` set after spawn. |
| L216 `forbiddenJavaInterruptNotUsed` | throwTo without Thread.interrupt | **yes** | Converted. |

Helper L234–236: `registeredForDispatcher` = `newUnqueued` +
`yieldToScheduler=false` (Dispatcher corpus, not a scheduler-step redesign).

### StmCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L147 `runR4LockOrderNoDeadlock` AB | txn identity for `finish` | **yes** | Converted; R-4 `--r4-lock-order` / `r4-lock-order-no-deadlock`. |
| L162 same BA | txn identity | **yes** | Converted. |
| L234 `runR5SnapshotSerializability` | reader `finish` | **yes** | Converted; R-5 `--r5-snapshot`. |
| L255 `commitWrite` | writer `finish` | **yes** | Converted. |

All other StmCheck fibers were already `s.newFiber` (wake/retry/timer/NIO).

### MVarCheck.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L76–78 `o2t4NullTakes(registered=false)` | dual-evidence putter/taker | **no** | Not gated. RF-1; gate is `o2t4NoNullContinue` (`registered=true`). |

`newUnqueued` is package-visible so RtsIface/Async/Stm share the RF-1 helper.

### LiveExtentScan.java

| File:line / method | Role | Production path covered | Gated-claim notes |
|---|---|---|---|
| L48 `pushed` | stack live-extent scan | **no** | `checking=true` + caller stack limit; not wake/throwTo. |

---

## Gate quotes (verbatim)

`make rts-test-build` then `RtsIfaceCheck` / `AsyncCheck` / `StmCheck` /
`SelfCheck` (exit 0). Logs: `rts-iface-check.log`, `async-check.log`,
`stm-check.log`, `self-check.log`.

```
ok repark: parked twice
ok waker: six message variants accepted
ok waker: throwTo has sender
ok waker: handOffComplete
ok cancel3: REMOVED raises now
ok cancel3: LOST raises on next safe point
ok cancel3: NOT_INTERRUPTIBLE leaves pending
ok defer-mask: UNMASKED raises deferred
ok throwto-ack: trace acks A not B
```

```
async-cases 110
```

```
ok r4-lock-order-no-deadlock
ok r5-snapshot-serializability
stm-cases 202
```

SelfCheck exit 0 (includes `RtsIfaceCheck.run()`). No assertion text changed.
