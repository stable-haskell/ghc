<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3 completion record (checklist 10–22)

**Tip:** frozen at READY in `coord/REVIEW-QUEUE.md` (exact SHA there).  
**Base:** `a895838e`  
**Design pin:** `coord/tasks/W1.1-DESIGN-r2.md`  
sha256=`ebf0cd604183729d0c99cf703726df662552c38fc8d886d5658155476c8e0647`

## Checklist evidence

| # | Item | Evidence |
|---|---|---|
| 10 | `appliesWhen` | Measured `Scheduler instanceof Waker`; gate prints `SKIPPED-NOT-APPLICABLE` + reason when false; skipped==declared (0 on this tip) |
| 11 | No `expectDefect` in CHECKS | `rts-wait-litmus` / `check-rts-conc` recipes; gate asserts invariants only |
| 12 | Gate vocabulary | Prints `invariant-hold` / `FAIL`; never `ok` for observed defect |
| 13 | RC-4 | `Rc4RealThreadLitmus all 400`: correct 0; plant+plain detect; global-lock control masks; FN on correct arm; beat 5/10 |
| 14 | Flakiness | `FLAKE_RERUN_BUDGET=1`; zero green-direction; loud wall fail `GATE_WALL_MS` |
| 15 | Donor rule | No donor target from `check`; module gate builds test tree only |
| 16 | Layer assignment | `HarnessClaimedScenarios.harnessMap()`; O2-2/CC-15/CC-16/R3-12 → L3; this harness does **not** judge those, lock-order, TIMER/NIO/STM liveness, throwTo exactly-once, R2-1/2, R3-2/3/5/8, CC-4/5/10, or ordered oracle rows |
| 17 | Lock-order | **DEFERRED** residual `W1.1-lock-order-checker` (class present, not gated) |
| 18 | Observation rule | Invariants use fiber state / runq / inbox / token / `wake_noop_running` / `wake_mismatch` from production |
| 19 | Min test count | Floor = declared 9; asserted in gate + Makefile |
| 20 | W1.3..W1.8 contract | Documented in gate `not-judged` + this record; family WPs add scenarios only |
| 21 | Commit hygiene | `Goal-0005-Category: none` on jvm commits; SPDX; author Moritz; W0.3m-check-rts-conc-ledger closed by `rts-wait-litmus` leaf |
| 22 | Failing-first evidence | `make w1.1-r3-evidence` → `oracle/0000/evidence/2026-09-23-w1.1-r3-failing-first/` (non-check) |

## OU-8

`stepCapability` releases other caps held by the same thread — observed in gate (`--ou8` / embedded). Do not assume single-cap bind for all scenarios.

## Drain sites

See `oracle/0000/evidence/2026-09-23-w1.1-r3-drain-sites/DRAIN-SITES.md` (YIELD non-drain confirmed).

## Oracle refinement

`SKIPPED-ORACLE-PENDING` declared=9 — governor ordered-refinement not landed; READY does **not** claim oracle rows.

## RC-4 numbers (gate sample n=400)

Recorded at READY time in REVIEW-QUEUE notes.
