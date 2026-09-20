<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0010-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0010-INTERFACE-MAP.md`.

**Status: REMEDIATION.** The 2026-09-20 signing at `e9c52b3f` is **void**.
Adversarial review `oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`
recorded 4 CRITICAL and 11 HIGH findings (C1 async-cancel unwired; C2 non-atomic
multi-TVar commit; C3 version-before-payload publish; C4 pre-implementation
evidence claim; plus H1–H11). Goal re-opened 2026-09-21. All criteria below are
**PENDING** until remediation lands with failing-first regressions and a fresh
signing `make ready`.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | STM commits atomic/validated vs reference model; retry/orElse match | **PENDING** | remediate C2/C3/H2/H3/H10 |
| 2 | Async cancel removes retry watches; no stale/double wake | **PENDING** | remediate C1/H1 |
| 3 | Bounded randomized STM schedules terminate under budget | **PENDING** | after C1–C3 |
| 4 | Spark create/convert/fizzle/steal at-most-once | **PENDING** | remediate H8 |
| 5 | Virtual timers deterministic; real ±50 ms | **PENDING** | after C1/H11 |
| 6 | NIO wait/cancel/close no leaks | **PENDING** | remediate C1/H4/M5 |
| 7 | Bound actions stable native tid | **PENDING** | remediate H6 (honest label or FFM gettid) |
| 8 | Wait structures expose `WaitEdge` | **PENDING** | remediate M7 BOUND_PARK |
| 9 | No unresolved CRITICAL/HIGH | **PENDING** | review closure |

## Evidence discipline (C4 correction)

No criterion may cite a case count or “observed” result that was not produced by
a retained post-compile run of `StmCheck` (or successor) whose log is stored
under `oracle/0010/evidence/`.
