<!-- SPDX-License-Identifier: Apache-2.0 -->
# Resume state — 2026-09-21 (governor directive 2)

Written before context compaction. Resume from this file.

## Holds (still in force)

- Do **not** integrate `agent/grok/0010-repair2` (`c28383c0`). Verdict: **DO-NOT-INTEGRATE**.
- Do **not** sign Goal 0010 or 0011. Do **not** start Goal 0012.
- Do **not** push. Author: Moritz Angermann `<moritz@zw3rk.com>`. No tool attribution.
- Feature halt for 50-commit review of `review-1334` continues; repairs then record/tag.
- Nothing integrates to master until a fresh read-only review of the **new** tip says so.

## Branches and tips

| Branch / tree | Tip | Role |
|---|---|---|
| `master` (main tree) | `6f8a2aca` | Evidence hygiene `c108784b` + ledger `6f8a2aca`. Canonical. |
| `agent/grok/0010-repair2` | `c28383c0` | **Retain both attempts. Do not add commits. Do not integrate.** Worktree: `jvm-ghc-wt-0010-repair2`. |
| `agent/grok/review-1334-repairs` | `1d9de7d1` | Stacked on `c28383c0`. **Do not rewrite.** C1–C6 + design note landed here; C1–C4 to be cherry-picked onto master-based branch; C5–C6 must move to repair3 after R2-2. Worktree: `jvm-ghc-wt-review-1334-repairs`. |
| `agent/grok/0010-repair3` | **to create** from `d3001d1a` | Parent of `c28383c0`. Redo H4+M10 correctly, then R2-3..R2-10. |

Keep from repair2 (good): `7b09476b` (C1), `7403c44a` (H1), `18b7a90f` (N2), `d3001d1a` (N4, partial).

## Done (directive 1 + this session)

### On master
- A. Evidence hygiene: `c108784b` (CODEBASE-REVIEW-2026-09-21, review-2026-09-21/, oracle gates; note swapped 0011 2026-09-20 log names).
- B. Findings ledger: `6f8a2aca` → `oracle/0000/evidence/2026-09-21-periodic-review-1334/LEDGER.md` (priority CRITICAL/HIGH all REPRODUCED).

### On `agent/grok/review-1334-repairs` (stacked on c28383c0)
| Slice | Finding | Commit | Depends on RTS concurrency? |
|---|---|---|---|
| C1 | IN-1 GC roots / `make clean` | `13f48943` | No → cherry-pick to master-based |
| C2 | IN-3 procgroup drain | `1cc7c7ea` | No → cherry-pick |
| C3 | IN-2 spike gates | `19abd8b5` | No → cherry-pick |
| C4 | CG-1 two-phase Pap | `9f201a40` | No → cherry-pick |
| C5 | RC-1/RC-3 Thunk + litmus | `628c73ec` | **Yes (Thunk; after R2-2 → repair3)** |
| C6 | CC-1/CC-2/CC-12 MVar + Fiber | `4d13939c` | **Yes (MVar/Fiber; after R2-2 → repair3)** |
| D | RC-2 + primop ABI design note only | `1d9de7d1` | Design only; can live on master-based or stay |

Design note path: `oracle/0000/evidence/2026-09-21-review-1334-repair-design/RC2-AND-PRIMOP-ABI.md`.
Stop for adversarial review of RC-2 / primop Spec options before implementing those.

## Governor directive 2 — open items

Source: operator paste; full review at
`oracle/0010/evidence/2026-09-21-repair2-independent-review/REVIEW.md` (**untracked at
receipt**; add in evidence commit, do not edit).

### Blocking on c28383c0 (verify before acting)
- **R2-1 CRITICAL** — `TVar.watch` → `abandonCurrentWait` → multi-TVar retry keeps only last watch.
- **R2-2 CRITICAL** — "single wait owner" cancels legitimate timer+STM composites; no MVar arm (spreads CC-2). Fix by **token-ignore on stale fire**, not cancel-on-next-register. Need shared **Blocker-cancel** contract for Thunk, TVar, MVar, timers, NIO.

### Fix before new integration request
- **R2-3 HIGH** — `Stm.java` rerun budget counts shared trace list.
- **R2-4 HIGH** — throwTo sender released only on target death; must release on delivery.
- **R2-5 HIGH** — second throwTo overwrites exception; need FIFO pending queue.
- **R2-6 MEDIUM** — N4 not fixed on `atomicallyValue`.
- **R2-7 MEDIUM** — n1/h2 parent-fail not from parent; re-capture with provenance; TVar litmus needs real threads.
- **R2-8 MEDIUM** — rewrite m10-supersede-timer and h4-sender-ack after R2-2/R2-4.
- **R2-9 MEDIUM** — move TVar public test hooks behind test seam.
- **R2-10 MEDIUM** — NioWait byte-count wake credit wrong.
- **R2-12** — refuted (no snapshot livelock); add progress bound only.

### Procedure
1. Keep repair2 frozen. Create `agent/grok/0010-repair3` from `d3001d1a`. Redo H4+M10, then R2-3..R2-10, failing-first, one concern per commit.
2. Required new tests: retry over 2 and 3 TVars woken through each; orElse over 2 TVars; timeout around atomically-retry both registration orders; two throwTo senders to one target; sender released on delivery.
3. Cherry-pick C1–C4 onto a **master-based** branch (e.g. `agent/grok/review-1334-infra`). Do not rewrite the stacked branch.
4. Port C5–C6 onto repair3 **after** R2-2 Blocker redesign (share Fiber / cancel contract).
5. Report tip; operator runs fresh review before any master integrate.

## Operator-only (do not decide)
Remediation goal reopening 0006–0010 ACs; Briefs A/B/C; bootlib ADR; Goal 0013 criteria; governance for parallel modules.

## Next actions (ordered)
1. Evidence commit on master: add `oracle/0010/evidence/2026-09-21-repair2-independent-review/` unchanged + this STATE file.
2. Independently verify R2-1..R2-10 at tip vs `d3001d1a` (code + probes).
3. Worktree/branch `agent/grok/0010-repair3` from `d3001d1a`.
4. Master-based branch; cherry-pick `13f48943`..`9f201a40` (+ design note if desired).
5. On repair3: R2-2 Blocker redesign first (enables C5/C6 port), H4/R2-4, then remaining R2-* failing-first.
6. Port C5/C6 onto repair3; report tip for review.

## Independent verification (directive 2) — 2026-09-21

Checked at tip `c28383c0` (worktree `jvm-ghc-wt-0010-repair2`) by reading sources; not a re-run of every probe.

| ID | Verdict | Evidence |
|----|---------|----------|
| R2-1 | **REPRODUCED** | `TVar.watch:114` calls `f.abandonCurrentWait()`; `StmTxn.parkUnderLocks:177-186` loops `tv.watch` per `readOrder`. Second watch → `Stm.cancel` clears earlier watches. |
| R2-2 | **REPRODUCED** | `Fiber.abandonCurrentWait:354-370` cancels prior Thunk/TVar/timer/NIO; no MVar arm (else → `Stm.cancel`). Composite timer+STM impossible. |
| R2-3 | **REPRODUCED** | `Stm.orElse:145-147` counts `"stm-retry-rerun"` on the **shared** `trace` list; budget >64 throws. |
| R2-4 | **REPRODUCED** | `Scheduler.throwTo` parks sender in `throwToSenders`; `ackThrowers` only from DONE/FAULT (`"dead"`). Delivery path returns `"delivered"` only when already deliverable at call time — no release of previously blocked senders on later delivery. |
| R2-5 | **REPRODUCED** | `AsyncHarness.tryDeliver:72` assigns `f.raised = req.exception` (overwrite). FIFO queue of pending exceptions not drained as a queue of undelivered raise values for concurrent senders. |
| R2-6 | **REPRODUCED** | `Stm.atomicallyValue:79-109` arms resume on RETRY but has no `retryConflict` → rerun path that `orElse:144-150` has. |
| R2-7..10 | **ACCEPTED as open** | Code hooks `beforeValueRecheck`/`duringResample` public on `TVar:57-78`; parent-fail provenance to re-check when porting. NioWait wake-credit not re-measured this step. |
| R2-12 | **REFUTED (per review)** | Add progress bound only; no livelock fix claimed. |


## Update after directive 2 branch setup (same day)

| Branch | Tip | Notes |
|---|---|---|
| `master` | see `git log -1` on master | evidence + resume updates |
| `agent/grok/0010-repair2` | `c28383c0` | Frozen **DO-NOT-INTEGRATE** |
| `agent/grok/0010-repair3` | `4c651d1fc9886f2e5c8a8456afda7946eef5ee7a` | Worktree `jvm-ghc-wt-0010-repair3`; H4/M10 redo landed |
| `agent/grok/review-1334-infra` | `16883167563b99abff675e9fc021aef3f4c1ae8a` | Master-based; C1–C4 + design note cherry-picked |
| `agent/grok/review-1334-repairs` | `1d9de7d1` | Stacked on c28383c0; **not rewritten**; C5/C6 wait for repair3 |

## repair3 progress

- Tip after H4/M10 redo: `4c651d1fc9886f2e5c8a8456afda7946eef5ee7a`
- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-repair3`
- Done: Blocker interface; MVar async cancel; throwTo sender release on **delivery** and death; timer does not steal/cancel STM; multi-TVar wake + timer+STM order tests.
- **Open next (one concern per commit, failing-first):** R2-3 (trace-counted rerun budget), R2-5 (throwTo FIFO), R2-6 (`atomicallyValue` N4), R2-7 (re-capture n1/h2 parent-fail with provenance + threaded TVar litmus), R2-8 (rewrite superseded tests — partly done), R2-9 (TVar test hooks seam), R2-10 (NioWait wake credit), R2-12 (progress bound only).
- Then port C5 (`628c73ec` Thunk) and C6 (`4d13939c` MVar hand-off) from `review-1334-repairs` onto repair3, sharing Blocker-cancel.
- Nothing integrates until a fresh read-only review of the new tip.

## Directive 17 — gate scratch stays outside the tree

Never place `TMPDIR`, build output, or scratch data of a gate inside the tree that the gate validates. Copy logs in afterwards.

The first integration `check-report` on `9cc9b323` failed `test_sibling_tmpdir_file_is_denied` and `test_handoff_validate_passes` only because `TMPDIR` pointed at `oracle/0000/evidence/2026-09-22-periodic-review-1334-integration-gate/check-report-tmp`. The sandbox plant precondition requires `/tmp` or `/var/folders`. Handoff validation then walked a planted `.docker/config.json`. That was a gate-setup defect. The rerun with the default `TMPDIR` passed 28/28.
