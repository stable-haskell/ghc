<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — H10 / M1 / M3–M6 remediation note

Date: 2026-09-21. Parent tip: `c4c74eac`.

## Closed

| Finding | Fix |
|---|---|
| H10 | `StmTraceDump` + `test_reference_model_agrees_with_rts_seed_scripts` compare RTS and Python model event sequences for xor-seed and orElse-right |
| M1 | `Scheduler.attachTimers` / `attachNio` / `pollIngress`; interface map §2a delivered-vs-deferred; `NioWait` is `NioDevice` |
| M3 | `waitEdges()` returns BLOCKED only; prune on settle (TVar/Timer/Nio) |
| M4 | `cancel` readies waiter; `shutdown` clears `blockedOn`; REAL via `pollIngress` (no private driver thread) |
| M5 | `NioWait.close` try/finally per resource with suppression |
| M6 | Non-blocking sink; drain-before-retry on full pipe; one unsettled waiter per poll |

## Artifacts

- `stmcheck.out` — stm-cases 199 EXIT:0
- `stm-trace-dump.out` — pinned seed scripts
- `test-stm.out` — AC1 agreement EXIT:0
