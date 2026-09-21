<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0010-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0010-INTERFACE-MAP.md`.

**Status: COMPLETE (re-signed).** Prior signing `e9c52b3f` remains **void**.
All claims below are from post-reopen artifacts only. Adversarial REVIEW:
`oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`.
Re-sign gate: `oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`
(`GATE_DONE exit=0` at tip `7f2b46c4`).

## Criteria

| AC | criterion (abridged) | verdict | evidence |
|---|---|---|---|
| 1 | STM commits atomic/validated vs reference model; retry/orElse match | **PASS** | Locked multi-TVar commit + payload-before-version (`90c80b1b`); H10 same-script RTS↔model traces `oracle/0010/evidence/2026-09-21-h10-m1-m3-m6/` |
| 2 | Async cancel removes retry watches; no stale/double wake | **PASS** | `Fiber.clearBlockForAsync` + `Stm.cancel`; StmCheck cancel/no-stale-wake |
| 3 | Bounded randomized STM schedules terminate under budget | **PASS** | `stm-random 0..19` ok; stm-cases **199** |
| 4 | Spark create/convert/fizzle/steal at-most-once | **PASS** | `spark-*` ok in stmcheck.out |
| 5 | Virtual timers deterministic; real ±50 ms | **PASS** | `timer-virt*` / `timer-real` / `timer-real-ingress` |
| 6 | NIO wait/cancel/close no leaks | **PASS** | Non-blocking sink, try/finally close, pruned edges; `nio-*` ok |
| 7 | Bound actions stable carrier tid (freeze H6: JVM `threadId`) | **PASS** | `bound-tid-stable*` / `BoundThread.carrierJvmThreadId` |
| 8 | Wait structures expose `WaitEdge` | **PASS** | `edge-stm` / `edge-timer` / `edge-nio` / `BOUND_PARK` |
| 9 | No unresolved CRITICAL/HIGH | **PASS** | C1–C4, H1–H11 closed or freeze-bounded; MEDIUM bounded below |

## Post-remediation corpus

| Tip / artifact | Result |
|---|---|
| `90c80b1b` remediation-gate | `…/2026-09-21-remediation-gate/` `GATE_DONE exit=0` |
| `c4c74eac` H7 resume | `…/2026-09-21-remediation-stmcheck/` stm-cases 195 |
| H10/M1/M3–M6 | `…/2026-09-21-h10-m1-m3-m6/` stm-cases **199** EXIT:0 |
| `7f2b46c4` re-sign | `…/2026-09-21-resign-gate/` `GATE_DONE exit=0` |

## AC9 — remaining MEDIUM bounds (not blockers)

| Id | Bound |
|---|---|
| M2 | Model remains single-capability serializability oracle; multi-cap stress is RTS-only |
| M7 | AC6 leak census is StmCheck close/cancel + zero leftover non-daemon bound carriers |
| M8 | Residual naming checks do not settle AC verdicts |
| M9 | Empty-read-set `retry` aborts rather than parking forever |
| M10 | Async clear + cancel settle prior `blockedOn`; double-park classification is Goal 0012 |
| L2–L5 | Freeze wording / pin hygiene tracked as LOW |

## Evidence discipline (C4 correction)

Case counts cite retained post-compile logs under `oracle/0010/evidence/` only.
