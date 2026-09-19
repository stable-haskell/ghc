<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0008 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0008-FREEZE.md` (pin `23a2e9e0df6e7eec`). Interface map:
`docs/architecture/GOAL-0008-INTERFACE-MAP.md` (pin `382644d37f57215c`).
Activated at `ee862fe8`.

**The goal is complete**: every criterion below is met at the signing pin
`d9158387` (tree `327b720486c16732483bdd385f5149619afcdb88`). The green gate
is `oracle/0008/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`). The commit carrying the completion record is the child
of that pin and does not itself re-run the gate.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | No Haskell exception via Java interruption / Thread.stop | **met** | `tests/goal0008` `ForbiddenApi` scans `jvm/rts/src` and `jvm/compiler/src`. Ready log: both scanner tests ok. Delivery is `AsyncHarness.tryDeliver` / `Dispatcher.pollAsync` returning `RAISE`; neither reads `Thread.interrupted()`. |
| 2 | Delivery only with published state and quiescent accelerator | **met** within the declared bound | Polls run only in `Dispatcher` (block boundary, `YIELD`, `BLOCK`). When `Fiber.checking` is set, `liveExtentViolation` runs before the poll. This ABI has no Java accelerator below a block (ADR 0012). |
| 3 | Interruption at thunk/update/black-hole leaves no wedged waiter or lost update | **met** within the declared bound | `AsyncUnwind` packages `Fiber.next` and live registers into `AsyncResume`, then frames above `<update>` into `ApStack` (bottom-first). `publishApStack` wakes waiters. `clearBlockForAsync` drops the waiter and clears `blockedOn`. Sync UPDATE still calls `revertBlackhole`. |
| 4 | `noDuplicate#` does not replay relative to the pinned native oracle | **met** within the declared bound | `ApStack.Enter` faults on a second entry. JSTG v2 is not amended, so there is no production `noDuplicate#` lowering and no new native differential. STACK-006 (`oracle/0001`) is unchanged. |
| 5 | Mask matrix matches the freeze | **met** | `AsyncCheck.deliveryMaskMatrix`: unmasked delivers; uninterruptible holds; interruptible delivers only when `blockedOn != null`. Mask restore cases check the saved mask after catch. |
| 6 | Competing requests and target death are deterministic | **met** | FIFO `enqueue` events; one delivery per safe point; remaining stay queued. Uncaught async unwind calls `AsyncHarness.noteDeath`. |
| 7 | Non-allocating loops deliver without allocation | **met** | `non-alloc yield delivers fuel=1` through `fuel=16` in `AsyncCheck`. Delivery is on `YIELD`, not on allocation. Profile `poll_fuel` remains `65536`. |
| 8 | ≥ 100 async/mask/update cases | **met** | Ready log: `test_at_least_one_hundred_async_cases` ok, `Ran 3 tests in 0.091s`. `AsyncCheck` prints `async-cases 110`. |
| 9 | No unresolved critical/high finding | **met** | Read-only review of `e5f7d05e` found CRITICAL resume-snap, frame-order, second-entry, and blockedOn gaps. Repairs are in the signing pin `d9158387`. Ready log: `commits since review: 18`, `review gate not yet due` (tag `review-1334`). |

## Gate

`make ready` at `d9158387`, non-login `nix develop --offline --command bash -c`,
log cited above. Ends `ready: scaffold gates and spike gates passed` and
`GATE_DONE exit=0`. Resources at the end of that log: 32.0 GiB physical,
502.5 GiB filesystem free.

An earlier ready attempt (`0008-ready1`) ran against a dirty tree and is not
signing evidence.

## Declared bounds

- JSTG v2 is not amended. Async enqueue and delivery are RTS-only.
- Full concurrent `throwTo` sender scheduling is Goal 0009. This goal freezes the handshake (`AsyncHarness.throwTo`).
- `noDuplicate#` is single-entry `ApStack`, not a new native differential against STACK-006.
- FFI interruptible foreign calls remain Goal 0015.
