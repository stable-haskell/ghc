<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.6 A+B fix tip — TD-1..TD-5, TD-7 (STOP-RULE watch)

**Branch:** `agent/grok/w1.6-ab-fix`
**Base:** `5e1f8a78` (Slice B tip; A `1f864c8e` included; tips not moved)
**Authority:** verdict `W1.6-slices-1f864c8e-5e1f8a78` (DNI); review TD-*;
DN-3 design `W1.6-r2-8b901c95`; freeze `bbb764a0` UNMASKED `raised == exA` kept.

## TD closures (must)

| Id | Closure |
|---|---|
| TD-1 | Raise-site release via `AsyncHarness.releaseSenderAtRaise` / `Dispatcher.applyCancelResult` / `raiseDeferred`. Dropped `lastRaised` as release source (`releaseRaisedSender` removed). Masked later-raise releases sender (owner + foreign). |
| TD-2 / DN-3 | `Capability.async` per owner; `newFiber`/`migrate`/`harnessOf` re-point. Two-owner race **0/200 × 3** in `ThrowToDeliveryCheck`. |
| TD-3 | Preferential `deferredAsync` only while UNMASKED; masked LOST → ordinary LIFO pending. Frozen UNMASKED `raised == exA` unchanged. |
| TD-4 | `maskAllows` uses Blocker interruptibility + non-Blocker kind table; `deferredLostToken` blocks raise on the lost wait under MI. V preserved. |
| TD-5 / TT-2 | Non-Blocker REMOVED clears `waitToken` → READY. Timer/NIO/STM/MVar/running raise end-to-end (owner + foreign). |
| TD-7 | `ThrowToDeliveryCheck` wired into `rts-iface-check`. |

## Also closed

| Id | Closure |
|---|---|
| TD-6 | BH under MI held (Thunk UNINTERRUPTIBLE). |
| TD-8 | `throwToRequests.remove` before DONE check; map empty after death drain. |
| TD-9 | Re-cut `ou-ot1-unbound-throwto-sync.patch`. |

## STOP-RULE (TT-2 / DN-3)

Third attempt implements the **accepted design** (per-owner harness; non-Blocker REMOVED→READY).
**Module gate: both GREEN** (TT-2 handler observed for timer/NIO; DN-3 race 0/200×3).
No design stop; no invented redesign.

## Module gate quotes

See `MODULE-GATE.log`: RtsIfaceCheck OK (incl. frozen `raised == exA`);
OwnershipCheck `ownership-ok 33` R-3 badRounds=0; ThrowToDeliveryCheck 69;
AsyncCheck 110; SchedCheck 150; HarnessSeamDriver ok.

## Integration

Do **not** self-integrate. Tip frozen under READY. Batch INTEGRATE still needs
tip-exact verdict (rule 3a) with freeze `bbb764a0`.
