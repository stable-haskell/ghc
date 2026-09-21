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

## Directive 5 — repair3 `make check-report` (salvage list, 2026-09-21)

Branch `agent/grok/0010-repair3` stays frozen at `27fe23bf7cfe769b47c5481fa7cd56d544e47e3a`. No fix, no commit on that branch.

FACT. Log `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/repair3-check-report-27fe23bf.log`. Start `2026-09-21T08:27:14Z`. Command `nix develop --command make check-report` in `jvm-ghc-wt-0010-repair3`. Per-target logs in `…/repair3-check-report-27fe23bf-logs/`. Result **23/27 passed, 4 failed**. Wall about 2461 s (header start to `e2e` log close). Sentinel.`{o,hi}` and both `Hub.o` files were present; `adapter-tests` passed, so these four failures are not the missing-gitignored-input class.

| Target | First failure | Class |
|---|---|---|
| `validate` | `handoff validation FAILED` — `manifest missing file oracle/0010/evidence/2026-09-21-repair3-makecheck/NOTES.md` and `make-check.log`, plus `manifest file_count mismatch` | **REAL** |
| `foundation-tests` | `test_handoff_validate_passes` — `AssertionError: 1 != 0` with the same three handoff lines. `FAILED (failures=1)` of 188 tests | **REAL** (same cause) |
| `goal0005-tests` | `test_this_repository_meets_the_order_rule` — nine commits lack a `Goal-0005-Category` trailer; first listed is `2cce8d03` (`Stm.java`). `FAILED (failures=1)` of 201 tests | **REAL** |
| `e2e` | `test_l1_through_l5_pass_with_plants` — `AssertionError: False is not true : missing: L1 release-publish`. `FAILED (failures=1)` of 56 tests | **REAL** |

Evidence for the classifications:

- **validate / foundation.** FACT. `git ls-files` on the tip lists both evidence files, and they are on disk. `MANIFEST.json` at that tip has `file_count` 10067 and zero entries under `2026-09-21-repair3-makecheck`. The same commit added the evidence and did not regenerate the manifest. Not a missing untracked input.
- **goal0005.** FACT. The assertion is a commit-message trailer check against RTS edits on the branch. The corpus expected-output lines in that log still printed. Not a missing product.
- **e2e.** FACT. The failure is the first required label after the test has already required a zero exit, exactly 12 lines, and an `ok ` prefix on every line (`tests/e2e/test_litmus.py`). `LitmusCheck` ran. The same target **passed** on infra2 tip `092f4299` (`infra2-check-report-092f4299.log`), which did not carry repair3's `jvm/rts` edits. Repair3 did change `jvm/rts` (including the thunk publish path the L1 litmus prints). No environmental cause was found. Treat as a real RTS/output mismatch until a later read shows the 12 lines were a different plant.

## Directive 9 — Goal-0005-Category values (not applied)

Prepared 2026-09-21. No commit on `agent/grok/review-1334-infra2` or `agent/grok/0010-repair3`. Infra2 stays at `092f4299` until its delta review is pasted; the later recreation will add these trailers and drop attribution together.

FACT. The rule is `tests/goal0005/test_order.py` (`order_report`), which imports nothing from this repository. It matches freeze `docs/testing/GOAL-0005-FREEZE.md` §7.4.

- Scope: every commit in `git rev-list --reverse <freeze-adding-commit>..HEAD`. The base is the oldest commit that adds `docs/testing/GOAL-0005-FREEZE.md` (`git log --diff-filter=A`, last line). The base itself is not checked.
- A commit is a lowering commit when any path starts with `jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`, `scripts/goal0005_classify.py`, or `scripts/goal0005_audit.py`. `Makefile`, other `scripts/`, `docs/`, `tests/`, `oracle/` outside the two trees below, `MANIFEST.json`, and `SHA256SUMS` are not lowering paths.
- A lowering commit must have one or more lines matching `^Goal-0005-Category:\s*(.+)$`. Missing trailer fails, naming the first lowering path.
- Legal values, as the test implements them: each trailer either contains an id matching `\b[PN]\d{2}\b` (so `P03`, `N01`, and any other two-digit P/N), or the trailer text after the colon, stripped, starts with `none`. Freeze §7.4 adds that a `none` trailer carries a reason on that same line. The test does not require the reason. A reason that itself contains a `Pnn` or `Nnn` token is parsed as naming that id.
- A named id is legal only if some program already has that id at this commit: its `oracle/0005/corpus/<program>/CATEGORY` is that id, and its adding commit (first `EXPECT` for a negative, first `oracle/0005/expected/<program>-O0.out` for a positive) is an ancestor. Otherwise the test fails with `names <id>, which no committed program has`.
- Ordering the test enforces is only that ancestor check, plus: a commit that changes both a lowering path and `oracle/0005/corpus/` or `oracle/0005/expected/` makes the programs it touches uncounted (listed, not a failure by itself). None of the commits below touch `oracle/0005/`.
- If every lowering path is only `scripts/goal0005_classify.py` or `scripts/goal0005_audit.py`, any trailer is enough and ids are not checked. None of the commits below are that case.
- A non-lowering commit needs no trailer. An existing `none` on one is surplus. The test does not fail it.

INFERENCE. None of these commits implement a §7.2 or §7.3 corpus program. The correct value, where a trailer is required, is `Goal-0005-Category: none — <reason>` with no `Pnn`/`Nnn` token in the reason. Naming a real program id would satisfy the test and would be false.

### `agent/grok/review-1334-infra2` (`master..092f4299`)

| Commit | Lowering paths | Correct trailer |
|---|---|---|
| `912bb5c9` procgroup drain | none (`scripts/procgroup.py`, tests, oracle) | Not required. Already `Goal-0005-Category: none` with no reason. Surplus; leave it. |
| `9c397b4a` spike-gate bounds | none | Not required. Same surplus `none`. |
| `5aa28474` RC-2 design note | none | Not required. Same surplus `none`. |
| `99bef206` IF-4 | none | Omit. |
| `d34b12e9` IF-7/IF-8 | none | Omit. |
| `fdc0bd70` IN-1 gcroots | none (`scripts/cache_gcroots.py`, `Makefile`) | Omit. |
| `b5520418` CG-1 fixture | none (oracle/0000 corpus, not oracle/0005) | Omit. |
| `1f63b199` recursive Pap arrays | `jvm/compiler/.../Codegen.java`, `jvm/rts/.../Pap.java` | **Required, missing.** `none — recursive Pap env arrays, not a corpus category`. This is the gate failure. |
| `5f45716e` re-capture fixed-pass | none | Omit. |
| `70861fbb` review and CG-1 fixtures | none | Omit. |
| `39d06916` Pap.seal | `Codegen.java`, `Pap.java`, `jvm/rts/test/.../PapUnsafeSharingEnvTest.java` | **Required, missing.** `none — releaseFence seal for a recursive Pap group, not a corpus category`. Second gate failure. |
| `d259a4c2` wire goal0000-tests | none (`Makefile` only) | Omit. |
| `2a5d28ce` symlink refuse | none | Omit. |
| `9a7ecb6c` procgroup reap | none | Omit. |
| `9222ca2d` parent-fail recapture | none | Omit. |
| `092f4299` manifest refresh | none | Omit. |

### `agent/grok/0010-repair3` (`master..27fe23bf`)

`7b09476b`, `7403c44a`, `18b7a90f`, `cd099a55`, `ff870d95`, `1f3d3e24`, `d3001d1a`, and `4c651d1f` each change `jvm/rts/` and already carry bare `Goal-0005-Category: none`. That is test-legal. Freeze §7.4 asks for a reason; the line has none. Do not rename them to a P/N id.

| Commit | Lowering paths | Correct trailer |
|---|---|---|
| `2cce8d03` R2-3 | `jvm/rts/.../Stm.java` | **Required, missing.** `none — orElse rerun counter, not a corpus category`. First name in the gate log. |
| `80ce23d0` R2-5 | `AsyncHarness.java`, `AsyncReq.java`, `Scheduler.java` | **Required, missing.** `none — throwTo FIFO, not a corpus category`. |
| `414c0459` R2-6 | `Stm.java` | **Required, missing.** `none — atomicallyValue rerun, not a corpus category`. |
| `c259ae15` R2-7 | `TVar.java` | **Required, missing.** `none — TVar snapshot under commitLock, not a corpus category`. |
| `cdd1427a` R2-8 | `jvm/rts/test/.../Repair2Check.java` only | **Required, missing.** The prefix `jvm/` matches even for a test. `none — Repair2Check assertions, not a corpus category`. |
| `2f738ead` R2-9 | `TVar.java` | **Required, missing.** `none — drop TVar snapshot hooks, not a corpus category`. |
| `03b26777` R2-10 | `NioWait.java` | **Required, missing.** `none — NIO wake credits, not a corpus category`. |
| `49e4fad5` R2-12 note | none | Omit. |
| `a8fd3668` C5 | `HsException.java`, `Thunk.java` | **Required, missing.** `none — black-hole ready and self-entry, not a corpus category`. |
| `3ead4ba2` C6 | `MVar.java` | **Required, missing.** `none — MVar hand-off, not a corpus category`. |
| `c2151f57` manifest after C6 | none | Omit. |
| `27fe23bf` make-check notes | none | Omit. |

The nine **Required, missing** repair3 rows are the nine names in the goal0005 failure. This branch stays frozen; the table is the salvage list.

## Directive 9 — attribution inventory (not rewritten)

FACT. `git log --all --format=%B | grep -ci co-authored-by` prints **31**. That is a line count. **24** lines are a real `Co-authored-by:` trailer. **7** are prose that contains the words (`9ce7031b`, `05f07319`, `74a45b50` on master; `0d72221b` on `agent/cursor/0020-p-det-optp-stage2-make-semantic-review`; three lines in `7ff3934a` on `backup-pre-msgfix`).

FACT. `git log master --format=%B | grep -ciE '^co-authored-by:'` prints **0**. The loose command `grep -ci co-authored-by` on master prints **3**, and all three are the prose lines above. No trailer commit is an ancestor of master.

The 24 trailer commits, none merged to master. Not rewritten in this step, except the two design commits recorded above this file's uncommitted state (old `0cc68b03` / `ef9cdc3c`, backup `refs/backup/attribution-2026-09-21/wait-protocol-design`).

| Commit | Branches that contain it and are ahead of master | Subject |
|---|---|---|
| `70861fbb` `39d06916` `d259a4c2` `2a5d28ce` `9a7ecb6c` `9222ca2d` `092f4299` | `agent/grok/review-1334-infra2` only | the seven infra2 commits named in directive 9; do not rewrite until the delta review is pasted |
| `ca1662e3` | no branch; only `refs/original/refs/heads/agent/grok/review-1334-repairs` | Bound the post-kill drain in procgroup.run. |
| `f99430fc` `ce447191` | `agent/grok/0006-pap` | Correct Goal 0005 freeze pin; re-pin freeze digest |
| `03aa6d7c` `90e28fe1` `dcd89ecb` `183ff8e5` `23b54904` `53274a16` `23daf290` | `agent/grok/t-2c685aa081` | Rev45 characterization, materialization, reviews, manifest refreshes |
| `0ec18681` | `agent/cursor/0020-p-det-optp-stage2-configure` | Propose P-DET-OPTP-STAGE2-CONFIGURE |
| `c5c7df26` | that configure branch and `agent/cursor/0020-p-det-optp-stage2-make-semantic-review` | Record the 50-commit gate review of 7edd669 |
| `48588463` `249eea85` `1ea2d831` | `agent/cursor/0020-p-det-optp-stage2-make-semantic-review` | STAGE2-MAKE review, proposal, and 460000Z review |

`agent/grok/operator-briefs-2026-09-21` and `agent/grok/0010-repair3` have no such trailer. `agent/grok/0010-wait-protocol-design` had two; they were rewritten in place under rule 12 and are not in the table above.

## Directive 10 — master was red (Part A)

FACT. `master` was red from `c108784b` (2026-09-21T15:53:50+09:00, "Record the 2026-09-21 source review and hidden completion evidence.") until `7a0f54917ae747bd95af6e7ec7139d8f618e7e43`. The two foundation failures were the wrapped sum in `docs/research/review-2026-09-21/07-pipeline-test-integrity.md` (the checker read a wrapped sum of four and six as one hundred fifty) and missing SPDX headers on `docs/research/review-2026-09-21/repro/R3RecFun.hs` and `repro/Repro.java`. Both files come from `c108784b`. After the sentence rewrite and the two headers, `tests.foundation.test_document_arithmetic` and `tests.foundation.test_spdx_headers` passed (5 tests), then `make foundation-tests` passed (188 tests). The manifest refresh is in the same commit.

FACT. The Goal 0011 log `oracle/0011/evidence/2026-09-20-completion-gate/make-ready-fail-ffi-spike.log` starts `START=2026-09-20T17:15:28Z` and ends `GATE_DONE exit=0`. That run predates `c108784b`. `oracle/0011/evidence/2026-09-21-completion-gate/make-ready.log` also ends `GATE_DONE exit=0`, but that file was added by `c108784b` and has no `INDEX=` / `START=` header, so the artifact itself does not predate the commit that turned master red.

## Directive 11 — files the design reviewer saw move

FACT. The design reviewer of revision 1 reported files changing under the review: three review documents at 20:26 (`docs/research/review-2026-09-21/07-pipeline-test-integrity.md`, `repro/R3RecFun.hs`, `repro/Repro.java`), a new evidence directory at 20:19 (`oracle/0000/evidence/2026-09-21-periodic-review-1334/infra2-delta-independent-review/`), and this `RESUME-STATE.md` at 20:22. Those were Part A edits on master, the operator's evidence filing, and the resume append. No gate ran in the main tree in that window.

From this point, do not run a gate in a tree while documents in that tree are being edited.

## Directive 13 — a known failure is not excused by the gate that skips it

FACT. `agent/grok/review-1334-infra3` at `88767fbe` made `make ready` red. `323fab22` replaced the spike-gate child environment with `agent_env.sanitize_env()`, which drops `CC`. Inside `nix develop`, `CC=clang`. Without `CC`, GNU make's built-in `CC` has origin `default`, so `CC ?= clang` in `spikes/ffi/Makefile` does not assign, `command -v cc` resolves to the clang wrapper's `bin/cc`, and the frozen `spikes/ffi/results/toolchain.txt` records `bin/clang`. `compare_spike_artifacts` normalises only the store hash. ffi is third in alphabetical order, so reachability, stack, and storage never ran. The I2-13 note recorded that mismatch and excused it because `make check-report` does not run `spikes-build-check`. `ready` does: `ready: spikes-build-check check ...`.

A known failure is never excused by the fact that the chosen gate does not run it.

The repair is on infra3, not integrated. `51df19f6` keeps `CC` and `CXX` in `spike_env` only (explicit allowlist; `JAVA_HOME` and the `NIX_*` toolchain names already survive `sanitize_env`; `AR`, `LD`, and `PKG_CONFIG_PATH` are not read by any spike Makefile and were not added). Parent-fail and fixed-pass are in `oracle/0000/evidence/2026-09-21-review-1334-infra3-i4-1/`. `make spikes-build-check` on that commit, timeout 1200s per spike from `323fab22`: classfile 4.4s, deadlock 1.7s, ffi 28.7s, reachability 44.8s, stack 4.6s, storage 40.0s, all six passed. Nothing under `spikes/*/results` was edited.

Follow-ups after that commit, still on infra3: I4-2 (`ea6ac820`), I4-3 (`99a4dd45`), I4-4 (`341a0eb2`), I4-8 (`567125ad`), I4-9 (`0cf0fb28`). Tip `0cf0fb28d5e6ca3501ff7c645b6e95dd4aefb887`. Not integrated. Master stays at 50 since `review-1334`; the closing review tag goes with the integration record.

### Open, not fixed (I4-5, I4-6, I4-7)

- **I4-5.** `procgroup._size` returns `len(data)` (characters) when `len(data) > MAX_CAPTURE_BYTES`, and UTF-8 byte length otherwise, while the error text calls that number bytes. `CaptureTruncatedError.limit` defaults to `MAX_CAPTURE_BYTES` bound at import, so a patched cap still prints 16777216. Surrogates raise `UnicodeEncodeError` instead of `CaptureTruncatedError`.
- **I4-6.** No test asserts `CaptureTruncatedError.timed_out is True`. `test_timeout_returns_despite_setsid_grandchild` only tolerates the exception.
- **I4-7.** The 3.501s infra2 goal0000 figure remains unexplained. Do not cite it. The JSTG assertion closes the silent-skip hole; the reviewer's live measurement on `88767fbe` was `goal0000-seal-wall-s=10.258`.

## Directive 15 — confirmation review, open items I5-3 through I5-7

FACT. The confirmation review of `0cf0fb28` is INTEGRATE-WITH-FOLLOW-UPS. I5-1 and I5-2 are the two commits after that tip. Not integrated.

### Open, not fixed (I5-3, I5-4, I5-5, I5-6, I5-7)

- **I5-3.** "Named by a gate" still accepts a mention that does not execute the class: an `echo` of the name on a `check`-reachable recipe, or a whole token in a comment or docstring of any `.py` / `.java` / `.hs` file under a discovered directory. `assertGreater(seen, 0)` is a floor of one against ten entry classes.
- **I5-4.** `seal_order_error` can name a seal offset from the previous method and a store offset from the current method in one message. The branch still returns an error, so the check does not become permissive.
- **I5-5.** `_lexical_under_cache` still does `except OSError: pass` while walking parents. A `resolve` failure is classified as not under `.cache`. Reachable essentially only via `ELOOP`. Not touched by the I4-4 or I5-2 handlers.
- **I5-6.** The original `…-i4-1/parent-fail.txt` and `fixed-pass.txt` still start with nix's dirty-tree warning, and the original parent-fail names no commit. A recapture taken on clean `597a4141` is in `…-i5-6/` and names `88767fbe` for the module and `51df19f6` for the fix. The originals were not rewritten, so this item stays open against them.
- **I5-7.** `check_reachable_recipes` drops a prerequisite behind a line continuation, a `$(VAR)` prerequisite, and a recipe under a multi-target rule reached by its first name. All three fail toward a false red. Today's `check:` line uses none of them.

## Directive 17 — gate scratch stays outside the tree

Never place `TMPDIR`, build output, or scratch data of a gate inside the tree that the gate validates. Copy logs in afterwards.

The first integration `check-report` on `9cc9b323` failed `test_sibling_tmpdir_file_is_denied` and `test_handoff_validate_passes` only because `TMPDIR` pointed at `oracle/0000/evidence/2026-09-22-periodic-review-1334-integration-gate/check-report-tmp`. The sandbox plant precondition requires `/tmp` or `/var/folders`. Handoff validation then walked a planted `.docker/config.json`. That was a gate-setup defect. The rerun with the default `TMPDIR` passed 28/28.
