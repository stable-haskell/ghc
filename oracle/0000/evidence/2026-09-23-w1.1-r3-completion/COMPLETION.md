<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3-gate completion record

**Tip:** frozen at READY in `coord/REVIEW-QUEUE.md` (exact SHA there).  
**Parent tip (not integrated):** `d3b3d3f8`  
**Base:** `a895838e`  
**Design pin:** `coord/tasks/W1.1-DESIGN-r2.md`  
sha256=`ebf0cd604183729d0c99cf703726df662552c38fc8d886d5658155476c8e0647`

## Gate-fix (OPERATOR SPLIT A)

| Finding | Status |
|---|---|
| HR-1 exploration claim | **REMOVED** — no self-check / `WHEN_*` / `WHICH_FIBER` / `delay_drain` / exploration digest; gate prints `exploration: DEFERRED to W1.1-explore` |
| HR-2 RC-4 | Matched observer; FN bound on correct arm; plant does not write null; M10 release→plain **RESIDUAL** (ARM64 0-rate) |
| HR-3 falsifiability | `make w1.1-r3-mutation-check` + `scripts/w11_r3_mutations/M1..M10.patch`; evidence under `oracle/0000/evidence/2026-09-23-w1.1-r3-gate-mutations/` |
| HR-5 silent skip | Python leaf **fails** when build products missing |

## Checklist evidence (unchanged items)

| # | Item | Evidence |
|---|---|---|
| 10 | `appliesWhen` | Measured `Scheduler instanceof Waker`; skipped==declared (0) |
| 11 | No `expectDefect` in CHECKS | `rts-wait-litmus` / `check-rts-conc` |
| 12 | Gate vocabulary | `invariant-hold` / `FAIL`; never `ok` for observed defect |
| 13 | RC-4 | Matched OBS_ITERS; FN on correct; plant no-null; M10 residual documented |
| 14 | Flakiness | `FLAKE_RERUN=1`; zero green-direction; loud wall fail |
| 15 | Donor rule | No donor from `check` |
| 16 | Layer assignment | `harnessMap()`; not-judged list printed |
| 17 | Lock-order | **DEFERRED** `W1.1-lock-order-checker` |
| 18 | Observation rule | Invariants use RTS state |
| 19 | Min test count | Floor = declared 9 |
| 20 | W1.3..W1.8 | Exploration deferred; family WPs add scenarios only |
| 21 | Commit hygiene | `Goal-0005-Category: none` on jvm commits |
| 22 | Falsifiability | Baseline table + M1..M10 mutation RED evidence (not “failing-first” green rows) |

## Residuals / follow-ups

- Exploration → **W1.1-explore** (design first).
- HR-4 MVar LIFO / taker FIFO / readers-only put / take-refill.
- HR-6 replay; HR-7 RTS-emitted trace; HR-8 counted SKIPPED leaf; HR-10..12.
- M5 GREEN (HR-4); M10 RESIDUAL (HR-2 ARM64).
