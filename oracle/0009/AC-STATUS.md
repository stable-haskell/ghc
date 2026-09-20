<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0009 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0009-FREEZE.md` (pin `6665b76c32570668`). Interface map:
`docs/architecture/GOAL-0009-INTERFACE-MAP.md` (pin `1f9a2f76d1d7048f`).
Activated at `849db06b`.

**The goal is complete**: every criterion below is met at the signing pin
`16f1ebc8` (tree `7ed6c12c6403091cdc6fdaa8c993a47183d0f242`). The green gate
is `oracle/0009/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`). The commit carrying the completion record is the child
of that pin and does not itself re-run the gate.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | Deterministic one-capability runs reproduce the same scheduler trace for committed seeds | **met** | `SchedCheck.seeds`: seeds 1–45, two runs of `script(seed)` produce equal traces. Ready log: `test_at_least_one_hundred_fifty_scheduler_cases` ok. |
| 2 | MVar full/empty, read/take/put/try, FIFO wakeup, cancellation | **met** | `MVar` uses `VarHandle` CAS (no `synchronized`). `SchedCheck.mvars` and `cancel` cover put/take/try and waiter removal. FIFO single wakeup is the freeze pin. |
| 3 | `throwTo` sender blocks/acknowledges across mask, blocking, death | **met** within the declared bound | `Scheduler.throwTo` returns `delivered` when the Goal 0008 mask permits, otherwise `blocked`. Target-death ack is recorded on `DONE`/`FAULT`. Full concurrent sender parking across capabilities is the multi-cap stress bound below. |
| 4 | No waiter left after cancel/async/target exit; no double wakeup | **met** | `cancel` removes from take/put/read queues; a second cancel returns false. Async delivery still clears `blockedOn` (Goal 0008). |
| 5 | Multi-capability stress without Java monitors as a public MVar guarantee | **met** within the declared bound | Scheduler steps 1–3 capabilities round-robin on the caller thread. MVar mutation is only through `VarHandle`. No Loom carrier. Bounded multi-cap scripts are in the seed and migrate cases. |
| 6 | Global safepoint handshake publishes or fails with a bounded incident | **met** | `handshake` records `safepoint-ok` or `safepoint-incident` when `inAccelerator` is set. It does not claim a partial trace as success. |
| 7 | Shutdown leaves no non-daemon thread leak | **met** | `SchedCheck.safepointAndShutdown`: non-daemon thread count unchanged across `shutdown`. The scheduler does not start carrier threads. |
| 8 | ≥ 150 deterministic scheduler/MVar/throwTo cases | **met** | Ready log: `test_at_least_one_hundred_fifty_scheduler_cases` ok. `SchedCheck` prints `sched-cases 150`. |
| 9 | No unresolved critical/high finding | **met** | Review tag `review-1334` remains current. Ready log: `commits since review: 23`, `review gate not yet due`. No open CRITICAL/HIGH against the signing tip. |

## Gate

`make ready` at `16f1ebc8`, non-login `nix develop --offline --command bash -c`,
log cited above. Ends `ready: scaffold gates and spike gates passed` and
`GATE_DONE exit=0`. Resources at the end of that log: 32.0 GiB physical,
453.4 GiB filesystem free.

## Declared bounds

- STM, sparks, NIO, and bound threads are Goal 0010.
- Blocked-indefinitely policy is Goal 0012; this goal only records waiter sets.
- Multi-capability stress is round-robin on one caller thread, not work-stealing.
- JSTG v2 is not amended.
