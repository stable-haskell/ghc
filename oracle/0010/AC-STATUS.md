<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0010-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0010-INTERFACE-MAP.md`.

**Status: REMEDIATION CLOSING.** Prior signing `e9c52b3f` remains **void**.
Claims below are derived only from post-reopen artifacts (tips `90c80b1b`,
`c4c74eac`, and the H10/M1/M3–M6 tip under review). Adversarial REVIEW:
`oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`.

## Criteria

| AC | criterion (abridged) | verdict | evidence |
|---|---|---|---|
| 1 | STM commits atomic/validated vs reference model; retry/orElse match | **PASS** | Locked multi-TVar commit + payload-before-version (`90c80b1b`); H10 same-script RTS↔model traces `oracle/0010/evidence/2026-09-21-h10-m1-m3-m6/stm-trace-dump.out` + `test-stm.out` (EXIT:0) |
| 2 | Async cancel removes retry watches; no stale/double wake | **PASS** | `Fiber.clearBlockForAsync` + `Stm.cancel`; StmCheck `stm-cancel` / `stm-no-stale-wake` in `…/h10-m1-m3-m6/stmcheck.out` |
| 3 | Bounded randomized STM schedules terminate under budget | **PASS** | `stm-random 0..19` ok in same stmcheck.out |
| 4 | Spark create/convert/fizzle/steal at-most-once | **PASS** | `spark-*` ok in same stmcheck.out |
| 5 | Virtual timers deterministic; real ±50 ms | **PASS** | `timer-virt*` / `timer-real` / `timer-real-ingress` ok; REAL driven via `Scheduler.pollIngress` |
| 6 | NIO wait/cancel/close no leaks | **PASS** | Non-blocking sink, try/finally close, one-waiter wake, pruned edges; `nio-*` ok including `nio-cancel-pruned` / `nio-ingress-ready` |
| 7 | Bound actions stable carrier tid (freeze H6: JVM `threadId`, not OS gettid) | **PASS** | Freeze pin revised 2026-09-21; `bound-tid-stable*` / `BoundThread.carrierJvmThreadId` |
| 8 | Wait structures expose `WaitEdge` | **PASS** | `edge-stm` / `edge-timer` / `edge-nio` / `BOUND_PARK` construction in `BoundThread` |
| 9 | No unresolved CRITICAL/HIGH | **PASS (pending signing ready)** | C1–C4, H1–H11 closed or freeze-bounded (H6); H10 closed by same-script oracle. Remaining MEDIUM explicitly bounded below |

## Post-remediation corpus

| Tip / artifact | Result |
|---|---|
| `90c80b1b` remediation-gate | `oracle/0010/evidence/2026-09-21-remediation-gate/` `GATE_DONE exit=0` |
| `c4c74eac` H7 resume | `oracle/0010/evidence/2026-09-21-remediation-stmcheck/stmcheck.out` stm-cases 195 |
| H10/M1/M3–M6 tip | `oracle/0010/evidence/2026-09-21-h10-m1-m3-m6/stmcheck.out` **stm-cases 199 EXIT:0** |

## AC9 — remaining MEDIUM bounds (not blockers)

| Id | Bound |
|---|---|
| M2 | Model remains single-capability serializability oracle; multi-cap stress is RTS-only (freeze) |
| M7 | AC6 leak census is StmCheck close/cancel paths + zero leftover non-daemon bound carriers; full JVM heap census deferred with Goal 0012 HRP tooling |
| M8 | Tautological checks reduced where touched; residual naming checks do not settle AC verdicts |
| M9 | Empty-read-set `retry` aborts (`StmTxn.parkRetry`) rather than parking forever |
| M10 | Single-waiter discipline: async clear + cancel paths settle prior `blockedOn`; double-park still a Goal 0012 classification concern if both resources stay BLOCKED |
| L2–L5 | Freeze wording vs watcher-monitor / pin hygiene tracked as LOW; no AC weaken |

## Evidence discipline (C4 correction)

Case counts and “observed” results cite retained post-compile `StmCheck` /
`StmTraceDump` / `test_stm` logs under `oracle/0010/evidence/` only.
