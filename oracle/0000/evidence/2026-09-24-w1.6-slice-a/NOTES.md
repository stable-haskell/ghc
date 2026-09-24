<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.6 Slice A — throwTo delivery evidence

**Branch:** `agent/grok/w1.6-slice-a`  
**Base:** `bbb764a077e4c080ab6b8debae5d8496d1c2a0fa` (W0.7 freeze Rev 1)  
**Authority:** `DESIGN-NOTE-AUTHORITY.md` (§1–§8); verdicts W1.6-r2-8288d5c0,
W1.6-freeze-rev-do1-bbb764a0.

## Delivered

| Item | Implementation |
|---|---|
| DO-2 raise gate | `Dispatcher.run` entry + post-drain CONTINUE re-check + top of `pollAsync` / `AsyncHarness.tryDeliver`: `deliveringAsync` → `Abi.RAISE` |
| Exactly-once | Foreign `throwTo` does not mutate pending; owner `applyThrowToMessage` always enqueues once (no prefer-already-queued drop). `AsyncReq` CAS PENDING→RAISED |
| LIFO (DO-3) | `Fiber.enqueueAsync` = `addFirst`; `pollAsync` = `pollFirst` (later first). Deferred LOST remains preferential (MR-3 / freeze throwto-ack A-first) |
| Self-throw | `Scheduler.selfThrow`: immediate `deliveringAsync`+`raised` under every mask |
| Target death | `ackThrowers` drains deferred+pending, `claimReleased`, wakes senders; no raise on DONE |
| MR-3 | LOST → `deferredAsync`; MU never raises (kept; covered by RtsIfaceCheck + ThrowToDeliveryCheck) |
| DO-5 | `migrate` re-points `asyncHarness` / `scheduler` |

## Tests

- `ThrowToDeliveryCheck` — 20 cases (DO-2 drain, self-throw ×3 masks, exactly-once gate, LIFO, LOST-MU, migrate, UNMASKED BH, death)
- Module gate log: `MODULE-GATE.log`

## Four allowed reds (Slice B park SPI)

Exact FAIL names:

1. `throwto-ack: A blocked on throwTo Blocker`
2. `throwto-ack: B waits on throwTo Blocker; B's request still pending`
3. `OU-2 P5: A blocked on throwTo Blocker`
4. `OU-2 P5: B waits on throwTo Blocker pending`

All other throwto-ack / OU-2 P5 assertions (raised==A, ack attribution, pending count) stay green.

## Residual / risks

- Full DO-3 “deferred as ordinary LIFO entry; later before deferred” is not applied to the LOST preferential path (would invert freeze throwto-ack raised==A). Ordinary pending is LIFO.
- Slice B owns throwTo Blocker park, revoke CAS from sender owner, frozen Blocker greens, R-3 re-cut.
- `SelfCheck` exits non-zero while the two RtsIfaceCheck Blocker reds remain (expected until B).
