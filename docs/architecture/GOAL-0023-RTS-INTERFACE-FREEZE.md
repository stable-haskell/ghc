<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.7 — RTS interface freeze

Freeze of wait/wake ownership SPIs for Goal 0023 and the blocking half of
Goal 0024. Not an ADR. Does not reopen Goals 0006–0010 acceptance criteria.

**Status:** frozen for Wave 1 implementers.  
**Sources:** `WAIT-WAKE-PROTOCOL-OPTIONS-r3.md` (WE-1, WE-3, WE-5, WE-11);
operator D2 (`docs/research/OPERATOR-DECISIONS-2026-09-22.md`); wave plan W0.7.

## 1. Scope

Java interfaces and factories under `ghcjvm.rts`, plus ownership rules for
every `Fiber` field. Behaviour change is limited to what the interfaces need:
`Fiber` implements `Stack`; `park` / `Blocker` / `Waker` / `ResumePoint` exist
for Goal 0023 to compile against; legacy `clearBlockForAsync` remains for
pre-park producers.

**Out of scope:** rewriting MVar / Thunk / STM / Timer / NIO producers;
Scheduler inbox apply; compiler resume labels (RC-2 option B); oracle edits.

## 2. SPI inventory

| SPI | Path | Role |
|---|---|---|
| `Stack` | `jvm/rts/src/ghcjvm/rts/Stack.java` | Explicit stack machine; `Fiber` implements |
| `ResumePoint` | `…/ResumePoint.java` | RC-2 resume descriptor |
| `ReEnter` | `…/ReEnter.java` | Runtime option-A `Info` (`<re-enter>`) |
| `Blocker` | `…/Blocker.java` | `cancel(fiber, token)` + interruptibility |
| `CancelResult` | `…/CancelResult.java` | `REMOVED` / `LOST` / `NOT_INTERRUPTIBLE` |
| `Interruptibility` | `…/Interruptibility.java` | incl. `DEFERRED_TO_CALL_RETURN` |
| `Waker` | `…/Waker.java` | `postToOwner(fiber, message)` |
| `Message` (+ variants) | `…/Message*.java` | Sealed wake / throwTo / blocked-indefinitely |
| `FiberState` | `…/FiberState.java` | Named `RUNNING\|BLOCKED\|READY\|DONE` |
| `Fiber.park` | `…/Fiber.java` | Sole `Abi.BLOCK` entry (WE-1) |
| `Info.reEnter()` | `…/Info.java` | Factory alias for `ReEnter.frame()` |
| `Dispatcher.drainOwnerInbox` | `…/Dispatcher.java` | WE-3 placeholder (no-op until 0023) |

`Abi` status / mask ints are unchanged. Cancel and interruptibility live in
separate enums, not new ABI constants.

## 3. Contracts

### 3.1 `park` / `ResumePoint` (RC-2)

```text
park(fiber, blocker, edge) -> token
  // owning capability; blocker guard held
  // pre: RUNNING; registers, stack, f.next hold all live state (INV-STACK-003)
  //      including ResumePoint (ReEnter or compiler RETURN_POINT)
  // does: bind token (WaitEdge object identity, WE-9); set blockedOn + waitToken
  // returns while guard held; caller releases after return
  // post-park until Dispatcher returns BLOCK: zero Fiber R/W on parking carrier
```

Every producer of `Abi.BLOCK` must go through `park` (Goal 0023 wires this).
`Dispatcher` BLOCK arm still returns `Abi.BLOCK` without rewriting `f.next`.
In checking mode, a fiber that set `waitToken` via `park` must have a resume
`Info` in `f.next`.

### 3.2 `Waker` / `postToOwner` (WE-3)

Sole funnel for cross-fiber effects. Owner drains at dispatcher safe points
only; not under an object lock; FIFO append; forward on `capId` mismatch;
`MessageWakeup` on DONE refuses; `MessageThrowTo` on DONE still releases
sender; shutdown applies or fails every undrained message. Interface-only in
W0.7; Scheduler adapter is Goal 0023.

### 3.3 `Blocker.cancel` + lost-cancel (WE-5)

`CancelResult.LOST` means the hand-off completed — do not unlink, do not undo.
Deliver async exceptions as for READY. Interruptibility comes from
`Blocker.interruptibility()` and `Fiber.mask`, not from `blockedOn != null`.

### 3.4 `Stack`

`Fiber` implements `Stack`. Public push/pop/reserve semantics are unchanged.
`depthWords` / `depthRefs` / `summary` delegate to the existing stack-depth
and `stackSummary` methods. Segment restore stays package-private.

### 3.5 Seams (WE-11)

Only `park` and `postToOwner` are Goal 0023 harness preemption seams.

## 4. Ownership table — every `Fiber` field

Legend: **Owner** = capability owning `capId`; **Self** = carrier inside
`Dispatcher.run` / `Code`; **Foreign+lock** = carrier holding shared-object /
blocker guard (D2 one lock initially); **Publish** = `postToOwner` publisher;
**Test** = harness / checking.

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
| `blockedOn` | Owner; Self; legacy | **park / Owner cancel only** | Foreign clears illegal |
| `waitToken` | Owner; Self | **park / Owner cancel only** | WaitEdge identity |
| `stmWatchTokens` | Self / STM | Self / STM | |
| `stmResumeBody` / `stmResumeTrace` | Scheduler / STM / Test | STM | |
| `stackLimit` | Self | ctor | |
| `limitDisabledForTest` | Self | package test | |
| `checking` | Dispatcher | ctor | |
| `mask` | Owner / AsyncHarness | Self (mask frames) | |
| `raised` | Self / unwind | Self; Owner async | |
| `deliveringAsync` | Dispatcher | Owner deliver / raise | |
| `skipAsyncPoll` | Dispatcher | Self / catch | |
| `asyncHarness` | Dispatcher | Test | null in production |
| `pending` | Owner | Owner enqueue / poll | FIFO; owner-only |
| `fault` | Self / launcher | Self | |

**Post-`park` carrier rule (WE-1):** from `park` return until `Dispatcher.run`
returns `BLOCK`, the parking carrier does zero Fiber field R/W.

**Foreign carrier (WE-2):** may write result registers + resume `Info` under
the shared-object lock, then must `postToOwner`. Must not clear `blockedOn`,
mutate `pending`, or enqueue the run queue directly.

## 5. Module gate

Without Makefile changes (W0.7 allowlist):

```text
export TMPDIR=/tmp/jvm-ghc-w0.7-rts-iface
mkdir -p "$TMPDIR" .build/jvm/rts .build/jvm/rts-test
javac --release 25 -Xlint:all -Werror -d .build/jvm/rts \
  $(find jvm/rts/src -name '*.java' | LC_ALL=C sort)
javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/rts-test \
  $(find jvm/rts/test -name '*.java' | LC_ALL=C sort)
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.RtsIfaceCheck
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck
```

`RtsIfaceCheck` is also invoked from `SelfCheck` so `make e2e` / `make check`
cover the freeze.

## 6. Residual for Goal 0023

- Wire every `Abi.BLOCK` producer through `park` + `Blocker`.
- Implement `Waker` on the scheduler; replace foreign `scheduler.ready`.
- Replace `clearBlockForAsync` arms with `Blocker.cancel`.
- Store `FiberState` transitions; drain inbox at `drainOwnerInbox` call sites.
- RC-2 option B (compiler resume labels) is Goal 0024.
