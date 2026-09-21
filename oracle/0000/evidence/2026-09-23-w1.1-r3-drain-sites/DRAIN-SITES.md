<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3 drain-site re-derivation (design R1/R2)

**Tip parent:** `a895838e` (W1.2-O2T-r3 integrated).  
**File:** `jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `Scheduler.java`.

## FACT — `Dispatcher.run` arms

| Arm | Drains at arm entry? | Notes |
|---|---|---|
| CONTINUE | **yes** — `drainAtSafePoint` first | Owner drain before READY→RUNNING |
| BLOCK | **yes** — `drainAtSafePoint` first | After park return path |
| YIELD | **no** when `yieldToScheduler` | Increments yields, `resetFuel`, may `return YIELD` before drain (R1 observation stands on this tip) |
| YIELD (continue) | **yes** after non-return | Only if fiber does not yield to scheduler |
| DONE/FAULT | via `Scheduler.runOne` named drains | After BLOCK return and at DONE |

## FACT — harness drain lever (A′)

Owner drain inside CONTINUE/BLOCK is **not** a harness choice. The harness
chooses **when to re-enter** the dispatcher / call `drainOwnerInbox` between
posts (`OwnerStepSession.drain` / `drainToFixpoint` / `WHEN_DRAIN` schedule).

## FACT — named production drain points (W1.2-r3 Decision 1)

1. After a BLOCK return completes (`runOne`).
2. Before the next dispatch (`step` / `stepCapability` / harness `ownerStep`).
3. At DONE (`runOne`).

Foreign-cap drain remains forbidden (`drainOwnerInbox` per-cap only).
