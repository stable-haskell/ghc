<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0010-FREEZE.md` (pin `2e903807df9932ca`). Interface map:
`docs/architecture/GOAL-0010-INTERFACE-MAP.md` (pin `008666b55b6122d9`).
Activated at `daabe52c`.

**The goal is complete**: every criterion below is met at the signing pin
`e9c52b3f` (tree `d239d5f8c2a690e3d687231e71a168da0fb08cc3`). The green gate
is `oracle/0010/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`). The commit carrying the completion record is the child
of that pin and does not itself re-run the gate.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | STM commits atomic/validated vs reference model; retry/orElse match | **PASS** | `StmCheck` stmDeterministic/stmOrElse; `tests/goal0010/stm_model.py` |
| 2 | Async cancel removes retry watches; no stale/double wake | **PASS** | `stmAsyncCancel` (10× park/cancel/no-wake) |
| 3 | Bounded randomized STM schedules terminate under budget | **PASS** | `stmRandomized` (20 trials) then wake+shutdown |
| 4 | Spark create/convert/fizzle/steal at-most-once | **PASS** | `sparks` + seed-stable accounting |
| 5 | Virtual timers deterministic; real ±50 ms | **PASS** | `timersVirtual` / `timersReal` |
| 6 | NIO wait/cancel/close no leaks | **PASS** | `nio` try-with-resources; shared SelectionKey |
| 7 | Bound actions stable native tid | **PASS** | `bound` via `BoundThread` (no Java interruption) |
| 8 | Wait structures expose `WaitEdge` | **PASS** | `waitEdgesPresent` for STM/timer/NIO |
| 9 | No unresolved CRITICAL/HIGH | **PASS** | signing ready green; review not due |

## Corpus

`StmCheck` reports `stm-cases 182` (≥120 freeze minimum). Python gate:
`test_at_least_one_hundred_twenty_stm_cases` ok in the signing ready log.

## Out of scope (unchanged)

Blocked-indefinitely delivery (Goal 0012). Full Handle/`base` I/O (Goal 0013).
Ordinary C FFI (Goal 0015).
