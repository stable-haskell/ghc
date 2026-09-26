<!-- SPDX-License-Identifier: Apache-2.0 -->
# Evidence — Bare-Fiber audit (W1.1-r3 harness + OwnershipCheck)

**Date:** 2026-09-26  
**Base tip:** `3d6e2d37`  
**Authority:** `coord/verdicts/W1.GOV-MVAR-REG-55dc824c.md` follow-up;
prior `coord/reviews/AUDIT-2026-09-26-MVAR-REGISTERED-FIBER.md`;
landed MVar-REG `2df665ec` / `oracle/0000/evidence/2026-09-26-mvar-reg-fiber/`.

Labels: **FACT** / **INFERENCE**.

## Census method (FACT)

Grep `new Fiber(` vs `Scheduler.newFiber` / `s.newFiber` / `s.scheduler.newFiber`
/ `newUnqueued` / `fiberWith` / `prepFiber` in:

| Path | Role |
|------|------|
| `jvm/rts/test/ghcjvm/rts/HarnessSeamDriver.java` | W1.1-r3 A′ smoke + `--gate` / `--ou8` |
| `jvm/rts/test/ghcjvm/rts/HarnessClaimedScenarios.java` | Layer-2 claimed scenarios |
| `tests/rts_conc/test_harness_r3.py` | Python leaf → `HarnessSeamDriver` only |
| `jvm/rts/test/ghcjvm/rts/OwnershipCheck.java` | Ownership gate (`rts-iface-check`) |
| `jvm/rts/test/ghcjvm/rts/MVarCheck.java` | Invoked from `OwnershipCheck.run()` / `--o2t4-dual` |

**Criterion (same as MVar-REG):** production path covered = gated path uses
`Scheduler.newFiber` / registered-unqueued (`newUnqueued` → `s.newFiber`), not
bare `new Fiber(...)` alone.

**Code change:** none — honesty does not require converting any gated path
(no bare-only OwnershipCheck / W1.1-r3 gate claim analogous to pre-RF-1 O2T-4).

---

## Bare `new Fiber(` inventory (scoped)

| Site | Role | Production path covered | Notes |
|------|------|-------------------------|-------|
| *(none in OwnershipCheck.java)* | — | — | **FACT:** zero bare constructions |
| *(none in HarnessSeamDriver.java)* | — | — | **FACT:** zero bare constructions |
| *(none in HarnessClaimedScenarios.java)* | — | — | **FACT:** zero bare constructions |
| *(none in test_harness_r3.py)* | — | — | invokes Java harness only |
| `MVarCheck.o2t4NullTakes` L76–78 (`registered=false`) | Dual-evidence bare putter/taker | **no** | Not gated. Owned by RF-1; kept as dual evidence only. Gate uses `registered=true` / `o2t4NoNullContinue`. |

---

## W1.1-r3 gate harness (registered sites)

| File:line / method | Construction | Role | Production path covered |
|---|---|---|---|
| `HarnessSeamDriver.aPrimeSmoke` L106 | `s.scheduler.newFiber(0)` | A′ park/post/drain smoke (`rts-iface-check`) | **yes** |
| `HarnessSeamDriver.runOu8Observation` L292–293 | `s.scheduler.newFiber` | OU-8 multi-cap observation (`--gate` / `--ou8`) | **yes** |
| `HarnessClaimedScenarios.o2BlockedWake` L181 | `s.scheduler.newFiber` | O2-3-BLOCKED | **yes** |
| `HarnessClaimedScenarios.o2RunningWake` L234 | `s.scheduler.newFiber` | O2-3-RUNNING | **yes** |
| `HarnessClaimedScenarios.lostWakeup` L291 | `s.scheduler.newFiber` | lost-wakeup | **yes** |
| `HarnessClaimedScenarios.doneState` L332 | `s.scheduler.newFiber` | DONE | **yes** |
| `HarnessClaimedScenarios.shutdownClose` L379 | `s.scheduler.newFiber` | CC-11-shutdown | **yes** |
| `HarnessClaimedScenarios.conservation` L409–415 via `prepFiber` | `prepFiber` → `newFiber` | CC-1-conservation | **yes** |
| `HarnessClaimedScenarios.runqTwice` L459 | `s.scheduler.newFiber` | CC-7-runq-twice | **yes** |
| `HarnessClaimedScenarios.armedEdge` L481 | `s.scheduler.newFiber` | CC-2-armed-edge | **yes** |
| `HarnessClaimedScenarios.mvarQueue` L561–589 via `prepFiber` | `prepFiber` → `newFiber` | MVar-queue-discipline | **yes** |
| `HarnessClaimedScenarios.prepFiber` L616–617 | `s.scheduler.newFiber(cap)` | helper for conservation / mvarQueue | **yes** |
| `tests/rts_conc/test_harness_r3.py` | (no Fiber) | runs `HarnessSeamDriver` / `--gate` | **yes** — no unregistered fibers |

**FACT:** W1.1-r3 gate does **not** use bare `new Fiber(...)`.

---

## OwnershipCheck (registered sites + MVar hooks)

| File:line / method | Construction | Role | Production path covered |
|---|---|---|---|
| `wakeSitesPostToOwner` L139–156 | `s.newFiber` | MVar wake → postToOwner | **yes** |
| `decision1DeterministicRecheck` / `lostWakeupStrands` L195–221, L629–649 | `newUnqueued` → `s.newFiber` | Decision-1 lost-wakeup | **yes** |
| `o2r1NoWakeCreditPoison` L242 | `s.newFiber` | O2R-1 | **yes** |
| `o2r2TokenInMessageUnlink` L269 | `s.newFiber` | O2R-2 | **yes** |
| `o2r3TraceTwoThread` L300, L312 | `fiberWith` / `s.newFiber` | O2R-3 | **yes** |
| `o2r4ReadyOwnerOnly` L356 | `s.newFiber` | O2R-4 | **yes** |
| `o2r5CloseShutdownPosts` L376, L391 | `s.newFiber` | O2R-5 | **yes** |
| `o2r6ForwardFifo` L414 | `s.newFiber` | O2R-6 | **yes** |
| `o2r8ClearWatchesLeavesBlockedOn` L438 | `s.newFiber` | O2R-8 | **yes** |
| `o2r11ParkResumeDispatcher` L456–463 | `s.newFiber` | O2R-11 | **yes** |
| `applyWakeNoOpWhenNotBlocked` L497–498 | `s.newFiber` | wake no-op | **yes** |
| `shutdownSettlesParked` L514 | `s.newFiber` | shutdown park | **yes** |
| `ownerOnlyDrainInStep` L526 | `s.newFiber` | owner drain | **yes** |
| mutation pins L545–690 | `s.newFiber` | M1.. foreign-ready pins | **yes** |
| `o2t2CarrierReadyOwnerCheck` L725 | `s.newFiber` | O2T-2 carrier | **yes** |
| `o2t2ProducersDequeueUnderLock` L773–815 | `s.newFiber` | O2T-2 producers | **yes** |
| `o2tD2LoopBindingAndUnboundReady` L958–1012 | `s.newFiber` | O2T-D2 | **yes** |
| `o2t1ThrowToUnboundPostsAndReachesDone` L1039–1122 | `s.newFiber` | O2T-1 throwTo | **yes** |
| `ou2DeferredLostThrowToNoThrow` L1153–1176 | `s.newFiber` | OU-2 | **yes** |
| `o2t3ParkRequiresResumeInfo` L1304 | `newUnqueued` | O2T-3 park | **yes** |
| `o2t3ParkResumeReentersBody` L1349, L1394 | `s.newFiber` / `newUnqueued` | O2T-3 resume | **yes** |
| `realThreadTwoCapValueConservation` L1422, L1497 | `s.newFiber` / `newUnqueued` | OT-2 conservation | **yes** |
| `ownerStepPhasesPresent` L1619 | `s.newFiber` | owner-step phases | **yes** |
| `parkTwiceViaStepDrain` L1628 | `s.newFiber` | park×2 via step | **yes** |
| `fiberWith` / `newUnqueued` L1640–1649 | `s.newFiber` | helpers | **yes** |
| `MVarCheck.putHandOffReadersThenTaker` (via `run`) | `s.newFiber` + `newUnqueued` | hand-off gate | **yes** |
| `MVarCheck.takeRefillLeavesFull` | `s.newFiber` + `newUnqueued` | refill gate | **yes** |
| `MVarCheck.readerWakeOrderLifo` | `s.newFiber` + `newUnqueued` | reader-order gate | **yes** |
| `MVarCheck.cancelTakesRtsLock` | `s.newFiber` | cancel gate | **yes** |
| `MVarCheck.nxnTwoCapValueConservation` | `s.newFiber` + `newUnqueued` | nxn gate | **yes** |
| `MVarCheck.o2t4NoNullContinue` (gated) | `newUnqueued` / `registered=true` | O2T-4 gate | **yes** |
| `OwnershipCheck.main --o2t4-dual` | bare + registered | Dual evidence only | bare **no** / registered **yes** |

**FACT:** OwnershipCheck itself never constructs bare `new Fiber(...)`. Every
fiber in the default `run()` gate is scheduler-registered.

**INFERENCE:** No residual gated bare-only path remains for convert (unlike
pre-RF-1 O2T-4). Dual-evidence bare half stays non-gated (RF-1 style).

---

## Summary

| Scope | Bare `new Fiber(` sites | Gated production path covered |
|-------|-------------------------|-------------------------------|
| W1.1-r3 harness + `test_harness_r3.py` | 0 | **yes** (all registered) |
| OwnershipCheck.java | 0 | **yes** (all registered) |
| MVarCheck dual O2T-4 bare branch | 2 lines (L76–78) | **no** (not gated; RF-1 dual) |

No production RTS class changes. No assertion weakened. No explore / throwTo
redesign.
