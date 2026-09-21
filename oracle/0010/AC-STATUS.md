<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0010-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0010-INTERFACE-MAP.md`.

**Status: VOID / active (operator D1, 2026-09-22).** The signing at `9060cffe`
and the later re-sign claims below are **void**. Goal 0010 is `active` in
`state/goal-state.json` and completes only through Goal 0023 plus honest
differential evidence. Open CRITICAL findings in the concurrency reviews
contradict any COMPLETE claim.

Voiding evidence (must remain cited):
- `oracle/0010/evidence/2026-09-21-adversarial-review-remediation/`
- `oracle/0010/evidence/2026-09-21-repair2-independent-review/`
- `oracle/0010/evidence/2026-09-21-repair3-independent-review/`

## Criteria (live)

| AC | criterion (abridged) | verdict | evidence |
|---|---|---|---|
| 9 | No unresolved CRITICAL/HIGH | **FAIL** | Open CRITICAL/HIGH in the three review paths above; Goal 0023 owns the wait/wake remediation |

Criteria 1–8 are not re-graded here; they remain under the voided signing
heading until Goal 0023 re-proves them under Option 4 + one lock.

## Voided signing (historical; do not cite as live)

The following rows were the COMPLETE (re-signed) table at tip `7f2b46c4` /
`9060cffe` lineage. They are retained for history only.

**Status was: COMPLETE (re-signed).** Prior signing `e9c52b3f` was already void.
Adversarial REVIEW (historical):
`oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`.
Re-sign gate (historical):
`oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`.

| AC | criterion (abridged) | voided verdict | evidence (historical) |
|---|---|---|---|
| 1 | STM commits atomic/validated vs reference model; retry/orElse match | PASS | Locked multi-TVar commit + payload-before-version (`90c80b1b`); H10 traces `oracle/0010/evidence/2026-09-21-h10-m1-m3-m6/` |
| 2 | Async cancel removes retry watches; no stale/double wake | PASS | `Fiber.clearBlockForAsync` + `Stm.cancel`; StmCheck cancel/no-stale-wake |
| 3 | Bounded randomized STM schedules terminate under budget | PASS | `stm-random 0..19` ok; stm-cases **199** |
| 4 | Spark create/convert/fizzle/steal at-most-once | PASS | `spark-*` ok in stmcheck.out |
| 5 | Virtual timers deterministic; real ±50 ms | PASS | `timer-virt*` / `timer-real` / `timer-real-ingress` |
| 6 | NIO wait/cancel/close no leaks | PASS | Non-blocking sink, try/finally close, pruned edges; `nio-*` ok |
| 7 | Bound actions stable carrier tid (freeze H6: JVM `threadId`) | PASS | `bound-tid-stable*` / `BoundThread.carrierJvmThreadId` |
| 8 | Wait structures expose `WaitEdge` | PASS | `edge-stm` / `edge-timer` / `edge-nio` / `BOUND_PARK` |
| 9 | No unresolved CRITICAL/HIGH | PASS (voided) | Was claimed closed; contradicted by remediation/repair2/repair3 reviews |

## Post-remediation corpus (historical)

| Tip / artifact | Result |
|---|---|
| `90c80b1b` remediation-gate | `…/2026-09-21-remediation-gate/` `GATE_DONE exit=0` |
| `c4c74eac` H7 resume | `…/2026-09-21-remediation-stmcheck/` stm-cases 195 |
| H10/M1/M3–M6 | `…/2026-09-21-h10-m1-m3-m6/` stm-cases **199** EXIT:0 |
| `7f2b46c4` re-sign | `…/2026-09-21-resign-gate/` `GATE_DONE exit=0` |

## Evidence discipline

Do not cite voided COMPLETE rows or harness `ok` tallies as differential
evidence for a new signing. Completion requires Goal 0023 plus compiled-Haskell
differential evidence where the criterion is Haskell-semantic.
