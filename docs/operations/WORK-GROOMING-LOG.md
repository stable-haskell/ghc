# Work-Layer Grooming Log

Append-only ledger of periodic 5-layer grooming passes across **Milestone → Track → Slice → Lane/Job → Signal** (see [WORK-TAXONOMY.md](WORK-TAXONOMY.md)).

Each entry records:
- **Date / Time (JST & UTC)**
- **Findings** across Layers 1–5 (`project-tracks.json`, `TODO.md`, worktrees/remote queue, `remediation-backlog.json`, `job-rca`, `flag-sprawl-registry.json`)
- **Decisions & Actions Taken** (track promotions/demotions, slice splits, priority bumps, worktree/PID cleanups, commits)

---

## 2026-12-01 19:13 JST (`2026-12-01 10:13 UTC`) — Initial Baseline Grooming Pass

### Findings
- **Layers 1–2 (Milestones & Tracks, `INV-TEST-005`):**
  - `mstg-multibackend` was marked `prod_pct=96%` with a single optimistic `30m` `mb-dotnet` item, masking real remaining `INV-TEST-004` `.hs -> MSTG -> Target` work across CoreCLR .NET 10, LLVM Phase B, WasmGC, and s390x.
  - `toolchain-liblink-alpha1` had `alpha1-stable-ghc-ng-cutover` sitting `READY_PARALLEL` since `2026-11-29`.
- **Layer 3 (Slices & `TODO.md`):**
  - `TODO.md` track summary table and `project-tracks.json` needed syncing after track updates; `estimation-dashboard.html` was not auto-ingesting new calibration samples during `refresh_all_dashboards.py`.
- **Layer 4 (Lanes & Remote Jobs):**
  - Local `muse` count spiked to `24` (loadavg `92.6`, `40` worktrees) earlier in the day; drained back to `13–18` after supervisor directive.
  - All 6/6 `stock-stable-ghc` `--use-test-mk` ways refreshed with `0` framework failures; unmodified `stock` GHC 9.14.1 copied to `mac-3` and 6 ways queued (`job-0356..0361`).
- **Layer 5 (Signals):**
  - Remote A/B jobs (`job-0243`, `job-0261`, `job-0266`) ran against stale boot archives before `ensure_fresh_boot_archive()` was added (`5a41bfe24`).
  - `remediation-backlog.json` at `62` items (`15 P2 / 47 P3`).

### Decisions & Actions Taken
1. **Split `mstg-multibackend` truthfully (`20d294174`):** Adjusted `prod_pct: 96% -> 78%`, priority `P0`, and split into `mb-dotnet` (`120m`), `mb-llvm` (`120m`), `mb-wasmgc` (`120m`), and `mb-s390x` (`90m`); bumped `slot8` (CoreCLR .NET 10) to `P0` in Hydrogen.
2. **Closed `toolchain-liblink-alpha1` to `100% DONE` (`8e39dcb27`, `501036873`):** Dispatched Lane 103, verified both alpha.1 patches with zero offset against `stable-ghc-9.14@7eb9fecf6` + `32/32` triads OK (`19/26` tracks now `DONE`).
3. **Wired calibration auto-ingest (`1946ac136`) & fail-closed boot-archive guard (`5a41bfe24`):** Eliminated calibration lag and stale-boot A/B runs mechanically.
4. **Cadence decision:** Armed permanent **4-hour** grooming daemon cron (`25 */4 * * *`) with append-only logging to this file; re-evaluate extending to 6h/12h after several cycles.

---

## 2026-12-01 20:25 JST (`2026-12-01 11:25 UTC`) — Scheduled 4-Hour Grooming Pass (#1)

### Findings
- **Layers 1–2 (Milestones & Tracks, `INV-TEST-005`):**
  - `19 / 26` tracks `DONE`, `7` open (`dependent-haskell` isolated with `0` missing items).
  - Caught two inflated `prod_pct` scores: `testsuite-pixel` reported `99%` with a single `30m` item despite stale `1/7148` `temurin-jar` pixel rows and queued unmodified `stock` 9.14.1 sweeps; `stackage-conformance` reported `98%` while `L0` is `142/710` (`20%`) and `L1–L3` are `DEP_GATED`.
- **Layer 3 (Slices & `TODO.md`):**
  - `TODO.md` in sync (`sync_todo_tracks --check OK`); calibration auto-ingest climbed to **`252` samples** (`R² = 0.299`, MAE improvement **`+18.7%`**, `P50 = 0.64×`, `P80 = 1.05×`).
  - `flagship:alex/happy/hscolour` (`90m` each) and `mb-s390x` (`90m`) remain `READY_PARALLEL`.
- **Layer 4 (Lanes & Remote Jobs):**
  - Found `1` orphaned `remote_queue.py _supervise` PID (`31978`); `3/3` remote builders actively running (`job-0396`, `job-0398`, `job-0399`); `mac-3` holds 5 queued `stock` 9.14.1 jobs; `38` git worktrees, local loadavg `100.0`.
- **Layer 5 (Signals):**
  - `remediation-backlog.json`: `62` items (`15 P2 / 47 P3`); `flag-sprawl-registry.json`: `383` entries.

### Decisions & Actions Taken
1. **Truthful `INV-TEST-005` track recalibration:** Adjusted `testsuite-pixel` `prod_pct: 99% -> 60%` and split its monolithic `30m` `pixel-triage` item into `pixel-stock-100pct` (`90m`, `X`, `IN_FLIGHT`) and `pixel-jvm-conformance-triage` (`180m`, `M`, `IN_FLIGHT`); adjusted `stackage-conformance` `prod_pct: 98% -> 25%`.
2. **Cleaned orphaned PID `31978`:** Killed stale `_supervise` process cleanly.
3. **Synced & re-rendered:** Ran `sync_todo_tracks.py --sync` + `--check` and re-rendered `docs/reports/project-dashboard.html`.

---

## Pass #2 — 2026-12-02 00:35 JST (2026-12-01 15:35 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `19 / 26` tracks `DONE`, `7` `ACTIVE`. Clean-host `darwin-4` snapshot `2026-12-01-post-865aa0f49-w94z` live (`Temurin 1.483x` warm, `13/37 >= 2.0x`; `Graal 2.223x`; real same-source multibackend `llvm-pb 29/39 1.381x`, `clr 5/39 0.489x`, `wasmgc 5/39 0.643x`; `NoFib fast` `113/118` Temurin `24.04x` / Graal `27.71x`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` and `7 ACTIVE` tracks (`mstg-multibackend` `78%` P0, `testsuite-pixel` `60%` P1, `flagship-apps` `10%` P1, `dependent-haskell` `90%` P2, `release-distribution` `75%` P2, `closed-loop-remediation` `60%` P2, `stackage-conformance` `25%` P2). No premature closes detected; all active percentages match live receipts.
- **Layer 3 (Slices & `TODO.md`):** `scripts/sync_todo_tracks.py --check` OK; `estimation-dashboard.json` calibrated at `284` samples (up from `269`).
- **Layer 4 (Lanes & Jobs):**
  - `0` orphaned `remote_queue _supervise` PIDs — all `3` live `_supervise` processes map 1:1 to active jobs across `darwin-3` (`job-0408` `stock` `ghci`), `darwin-4` (`job-0481` `NoFib norm`), and `darwin-5` (`job-0485` `known-green-75x-soak`) — `100%` 3/3 remote host utilization.
  - Unmodified `stock` GHC 9.14.1 `threaded2` (`job-0407`) finished `rc=0` (`1,879 PASS / 25 FAIL`, `98.69%`, `0` framework failures, `0` missing libraries) — `4/6` unmodified `stock` ways now ingested (`runs=33`).
  - `muse_fleet` at `live=22` (`wrong_model=0`, `no_session_log=0`, `tier2_tasks=0`, `invoke_subagent=0`); `tier2_hydrogen` 2h burn trending down (`70.5/hr -> 66.0/hr`) after batching nudge.
  - Worktrees `36` (down from `38` after pruning clean merged `wt-wasmgc-jsffi` + nested subagent worktree).
- **Layer 5 (Signals):** `remediation-backlog.json` has `64` items (`16 P2 / 48 P3`); top P2 items (`bytearray-compare-copy` vs prior wave) reflect cross-host/clean-host baseline shifts. `flag-sprawl-registry.json` tracks `383` flags.

### Decisions & Actions Taken
1. Harvested & ingested unmodified `stock` GHC 9.14.1 `threaded2` (`job-0407`) into `docs/reports/testsuite-pixel-normal.json` (`runs=33`) and re-rendered `docs/reports/testsuite-pixel-normal.html` (`js-lint OK`).
2. Verified all 6 HTML dashboards (`check_dashboard_js.py`), `sync_todo_tracks --check`, `render_estimation_dashboard --check`, and `generate_remediation_backlog --check` green.
3. Kept `mstg-multibackend` (`P0`) and `testsuite-pixel` (`P1`) on active focus; no premature track promotions or demotions needed this pass.

---

## Pass #3 — 2026-12-02 04:26 JST (2026-12-01 19:26 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `19 / 26` tracks `DONE`, `7` `ACTIVE`. Clean-host `2026-12-01-post-865aa0f49-w94z` now carries Temurin+Graal warm/cold, real same-source multibackend (`llvm-pb` `29/39`, `clr` `5/39`, `wasmgc` `5/39`), `NoFib fast` (`113/118`), and `NoFib norm` Temurin (`112/118` `10.98x`) + Graal (`112/118` `13.81x`, `fa85c1fb8`). All `6/6` unmodified `stock` GHC 9.14.1 `--use-test-mk` ways are complete (`1ba6af240`, `runs=35`, `0` framework failures, `0` missing libraries).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited `19 DONE` / `7 ACTIVE` tracks — no premature closes or demotions needed; `testsuite-pixel` (`60%`) now has 100% `stock` + `stock-stable-ghc` 6-way baselines complete and shifts focus to `temurin-jar` / `graal-jar` conformance.
- **Layer 3 (Slices & `TODO.md`):** `scripts/sync_todo_tracks.py --check` OK (`TODO.md` in sync).
- **Layer 4 (Lanes & Jobs):**
  - `0` orphaned `_supervise` PIDs — `3/3` remote hosts active (`darwin-3` `job-0503` perf-freshness, `darwin-4` `job-0494` `NoFib slow` Temurin, `darwin-5` `job-0502` `150x-soak`).
  - `audit_token_burn.py`: **`STATUS: OPTIMAL`** (`tier1_neon` `9.0/hr`, `tier2_hydrogen` `26.5/hr`, `live=21` `muse-spark-1.3`, `wrong_model=0`, `no_session_log=0`, `tier2_tasks=1`, `invoke_subagent=0`).
  - Worktrees `37`.
- **Layer 5 (Signals):**
  - `remediation-backlog.json`: `64` items (`16 P2 / 48 P3`).
  - Caught recurring infra loop: `standing perf-freshness snapshot` (`job-0423 -> 0489 -> 0498 -> 0503`) runs 40m on `darwin-3` writing `/tmp/bq-perf-freshness/summary.json` without auto-ingesting into `perf-history.json`, so it re-queues continuously.
  - Diagnosed `job-0500` (`temurin-jar` 6-dir normal suite, `0/449` in 17s): missing `GHC_JVM_TEST_COMPILER_PROFILE` / `GHC_JVM_TEST_RUNTIME_PROFILE` env vars (needs `scripts/ghc_testsuite_run.py` or explicit absolute profile paths).

### Decisions & Actions Taken
1. Routed exact `job-0500` root cause (`GHC_JVM_TEST_COMPILER_PROFILE` missing) to Hydrogen (`%1`) so `temurin-jar` conformance runs use `scripts/ghc_testsuite_run.py` or export the installed profile JSON paths.
2. Flagged the `standing perf-freshness` non-ingesting re-queue loop (`job-0423/0489/0498/0503`) for Hydrogen to disable or wire auto-ingest.
3. Logged Pass #3 cleanly in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #4 — 2026-12-02 08:26 JST (2026-12-01 23:26 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `19 / 26` tracks `DONE`, `7` `ACTIVE`. Major milestones landed since Pass #3:
  - **All 6/6 performance slices (A, B, C, D, E, F)** landed on `master` (`aad2b62e2`, `106c430ed`, `a340b9f27`, `20333cd0e`/`58c3f570f`, `865aa0f49`, `b58facab3`).
  - **Clean-host `NoFib slow` Temurin (`b2322ae10`):** improved **`8.563x (106/118) -> 6.825x (108/118)` (`-20.3%`)**.
  - **All 5/5 Test-Infra Upstream-Native Cleanup slices** landed (`Lanes 99, 100, 106, 107, 108`), plus **Lane 105** (`ac35838d7`, separating `.aot` training/startup from inner Haskell compute) and **Lane 109** (`807d1f0ed`, `quiet_runner.py` silent-on-success / high-context-on-failure).
  - **`mb-s390x`** moved to `IN_FLIGHT` (`4f2c5411f`, `feat/mb-s390x`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `7 ACTIVE` tracks — all active `prod_pct` values remain truthful pending post-Slices-A..F sweep & multibackend/flagship receipts.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check` OK; `estimation-dashboard --check` OK (`311` samples, up from `284`).
- **Layer 4 (Lanes & Jobs):**
  - `0` orphaned `_supervise` PIDs — `3/3` remote hosts active (`darwin-3` `job-0568` + `job-0570` queued, `darwin-4` `job-0545` `post-slices-af-nofib-fast` + `job-0552/0553` queued, `darwin-5` `job-0569` `bb163bbac-clean-rts-triage`).
  - `muse_fleet`: **`live=25`**, `wrong_model=0`, `no_session_log=0`, `tier2_tasks=1`, `invoke_subagent(6h)=0`.
  - `tier2_hydrogen` 2h burn rate rose to `87.5/hr` (`> 35/hr` budget) during high-concurrency landings; `tier1_neon` at `28.0/hr` (2h) / `21.2/hr` (6h). Worktrees `41` (will prune clean merged ones after Hydrogen's active batch lands).
- **Layer 5 (Signals):** `remediation-backlog.json` `64` items (`16 P2 / 48 P3`); `Fiber.java:1011` duplicate `Note` lint fixed (`bb163bbac`); W43 `ByteArray.write*` vs W13 JMM safety decision sent (`keep W13 safety fix, reconcile stale W43 source-pin triads`).

### Decisions & Actions Taken
1. Verified `TODO.md` and `estimation-dashboard.json` (`311` samples) in sync with zero drift.
2. Sent firm token-burn batching reminder to Hydrogen (`%1`) to hold `tier2_hydrogen <= 35/hr` via a single `25–30m` harvest/refill timer while keeping `muse` concurrency high.
3. Logged Pass #4 cleanly in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #5 — 2026-12-02 12:26 JST (2026-12-02 03:26 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `19 / 26` tracks `DONE`, `7` `ACTIVE`. Major landings since Pass #4:
  - **Gantt `IN_FLIGHT` fix (`4d371a510`):** Default slots raised `6/2 -> 12/3` and all 9 active `IN_FLIGHT` bars anchored across `Now`.
  - **Lane 111 (`ee3c5c35c`):** `perf-dashboard.html` `118` NoFib denominator breakdown, Section `4b` log-scale Spider/Radar SVG, and multi-speed missing-cell status badges.
  - **Lane 112 (`04ebbc3e0` + `a2304ef20`):** `ingest_runtests()` verbatim verdicts (`apply_gates=False`), restoring exact upstream `runtests.py` pass counts (`runs=41`).
  - **Lane 113 (`74acbac4c`):** Mechanical fail-closed same-tree compiler/testsuite guard in `scripts/run_upstream_runtests.py` (`16/16` triad OK).
  - **Hydrogen parallel tracks:** `mb-s390x` (`794d7ca30`), WasmGC (`f04394063`/`793992bf7`), Stackage Waves 6–7 (`+12` packages), `PureTh` 12-module triad (`82f901736`), flagship differential triad (`c7e4e3b86`), and W43/W13 triad reconciliation (`5f940b59b`/`328c0ea7e`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `7 ACTIVE` tracks — all active `prod_pct` values remain truthful pending post-Slices-A..F sweep ingestion & multibackend/flagship receipts.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check` OK; `estimation-dashboard --check` OK (`336` samples, up from `311`).
- **Layer 4 (Lanes & Jobs):**
  - `0` orphaned `_supervise` PIDs; `3/3` remote hosts 100% active (`darwin-3` `job-0629` running 52m cleanly post-disk-cleanup + `job-0630..0632` queued; `darwin-4` `job-0588` `post-slices-af-nofib-norm` + `job-0617/0618` queued; `darwin-5` `job-0634` `full-28x-w43-packages-200x-soak`).
  - Disk health restored: `darwin-3` `123 MiB -> 14 GiB` free (`93%`), `darwin-4` `5.1 GiB -> 16 GiB` free (`92%`), `darwin-5` `59 GiB` free (`72%`).
  - `muse_fleet`: `live=22` (`wrong_model=0`, `no_session_log=0`, `tier2_tasks=1`, `invoke_subagent=0`); `tier2_hydrogen` trending down (`88.0/hr -> 64.0/hr -> 55.0/hr`).
  - Pruned `4` stale/missing worktree registrations (`worktrees_after=42`).
- **Layer 5 (Signals):** `remediation-backlog.json` `64` items (`16 P2 / 48 P3`); W43 `slice{10,11,13,14,15}` reconciliation ruling sent to Hydrogen.

### Decisions & Actions Taken
1. Pruned `4` stale/missing worktree registrations safely while preserving all active Hydrogen/subagent worktrees.
2. Verified `TODO.md` and `estimation-dashboard.json` (`336` samples) in sync with zero drift.
3. Logged Pass #5 cleanly in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #6 — 2026-12-02 16:25 JST (2026-12-02 07:25 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `19 / 26` tracks `DONE`, `7` active (`1 QUALIFYING`, `1 PROD CUTOVER`, `4 ACTIVE`, `1 ISOLATED`). Major landings since Pass #5:
  - **Cockpit & Pixel Integrity:** Backfilled all 5 legacy `UNKNOWN` commit rows + fail-closed guard (`e774ce346`, `0` `UNKNOWN` remaining), deduplicated 6 superseded pre-Lane-112 `stock` rows (`1310dd1b1`), and fixed By-Track Gantt `hour_px` scale parity so completed bars (`job-0643`) stay left of `Now` in both By-Lane and By-Track views (`527db397b`, `3/3` triad OK).
  - **Performance & Stability:** Landed `RealFastOps.plusPairToScratch` infinite-loop fix + `os.killpg` process-group timeout teardown (`12c69a8c5`), `s390x` NCG audit (`b96bce981`), `AArch64` NCG Note cross-refs (`be038f77e`), `HostVmFfi` totality triad (`3ff9eedf5`), and `x86-64` NCG audit triad (`ca5a2af0e`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `7` active tracks:
  - **Promoted/Closed `mb-s390x`:** Both `794d7ca30` (E2E pipeline triad + slices 3–9) and `b96bce981` (`s390x` NCG Note xref audit triad) are verified on `master`. Moved `mb-s390x` from `missing_to_100` to `delivered` and updated `mstg-multibackend` `prod_pct: 78 -> 82` (3 remaining slices: `mb-dotnet`, `mb-llvm`, `mb-wasmgc`).
  - All other active track percentages (`testsuite-pixel`, `stackage-conformance`, `flagship-apps`, `release-distribution`, `closed-loop-remediation`) remain truthful against live receipts.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check` OK; `estimation-dashboard.json` fresh (`2026-12-02 06:46 UTC`). Flagship 9 `READY_PARALLEL` slices remain queued behind Wave-1 perf/pixel/multibackend priorities.
- **Layer 4 (Lanes & Jobs):**
  - `3/3` remote hosts active and balanced: `darwin-3` running `job-0648` (standing perf snapshot), `darwin-4` running `job-0618` (`clean-graal-cold-only`) with `job-0647`/`job-0649` (`post-rfo-fix`) queued, `darwin-5` running `job-0646` (`300x-soak`).
  - `0` orphaned `_supervise` PIDs. Worktree count is `42` (only `2` clean+merged+idle detached worktrees; remaining are active/dirty Hydrogen or subagent worktrees — preserved safely without disturbing live writers).
- **Layer 5 (Signals):** `remediation-backlog.json` `64` items (`16 P2 / 48 P3`), `flag-sprawl-registry.json` `386` entries (`122` permanent / `264` slated for retirement). `job-0649` (`clean-temurin-cold-post-rfo-fix`) is queued on `darwin-4` to measure post-Slices-A..F + `12c69a8c5` cold/warm gains and drain P2 perf regressions.

### Decisions & Actions Taken
1. Closed completed `mb-s390x` slice in `docs/reports/project-tracks.json` (`mstg-multibackend` `prod_pct: 78 -> 82`).
2. Synced `TODO.md` (`sync_todo_tracks.py --sync` + `--check`), re-rendered `docs/reports/project-dashboard.{html,json}` and `docs/reports/PROJECT-DASHBOARD.md`, and verified `check_dashboard_js.py`.
3. Logged Pass #6 in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #7 — 2026-12-02 20:26 JST (2026-12-02 11:26 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `27` tracks (`19 DONE`, `5 ACTIVE`, `1 QUALIFYING`, `1 PROD CUTOVER`, `1 ISOLATED`, `36` active/pending slices). Major landings since Pass #6:
  - **Roadmap & Cockpit (`INV-TEST-005`):** Decomposed `testsuite-pixel` into 10 per-variant `pixel:*` sub-cards (`89c8cc90d`), added `perf-parity-100pct` with 7 per-section `perf:*` sub-cards (`7e8dab0ad`), tagged `testsuite-pixel`, `perf-parity-100pct`, and `closed-loop-remediation` as `RECURRING GATE` standing gates (`a8505a300`), and fixed `stackage-dashboard.html` click-to-dossier navigation + explicit `wall`/`RSS`/`suites` labels + compiler provenance bar (`624a0f0d4`, `a8505a300`).
  - **Perf & Ecosystem:** Landed **Slice G** (`0425e1c83`, masked `throwTo` fast slot + `Fiber` carrier recycling), **Slice H** (`a826617ee`, `BigNat` serial show scratch + DC zero-copy + `IntegerFastOps` single-decode), Stackage Waves 11–13 (`92 -> 109` packages), and warning-clean `-Wall -Werror` benchmark suite sweep (`332b6fdb6`, `ccd39e79e`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `8` active-or-isolated tracks — all percentages truthful; `3` recurring standing gates explicitly marked `cadence: recurring`.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check OK`; `estimation-dashboard --check OK` (`352` samples, up from `336` in Pass #5).
- **Layer 4 (Lanes & Jobs):** `3/3` remote hosts active (`running=3`, `queued=3` — `darwin-5` recovered from `/nix/store` permission error); `42` worktrees (`0` missing registrations to prune).
- **Layer 5 (Signals):** `remediation-backlog.json` `64` items (`16 P2 / 48 P3`); launched independent senior `gpt-6-astra` (`codex exec -m gpt-6-astra -s read-only`) deep forensic RCA across all 5 `> 5x` perf clusters (`Tier-4 self-compile`, `exception-catch-unwind`, `bignum/bernoulli`, `stm-contended-bank`, and `wheel-sieve1` cold cliff).

### Decisions & Actions Taken
1. Verified `TODO.md` and `estimation-dashboard.json` (`352` samples) in sync with zero drift.
2. Launched read-only `gpt-6-astra` deep RCA on all `> 5x` perf clusters (results will be presented in a dedicated artifact for prioritization).
3. Logged Pass #7 in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #8 — 2026-12-03 00:25 JST (2026-12-02 15:25 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `28` tracks (`19 DONE`, `6 ACTIVE`, `1 QUALIFYING`, `1 PROD CUTOVER`, `1 ISOLATED`, `39` active/pending slices). Major landings since Pass #7:
  - **Architecture (`alpha.2`):** Established **`INV-COMP-007`**, **`Goal 0037`**, and the `alpha.2` **`unified-ghc-single-binary`** track (`79296363d`, 3 slices: fold `ghcd` into `ghc` -> in-process Haskell `GHC.Driver.Backend.JVM` -> upstream-identical `./boot && ./configure && hadrian/build`), plus `alpha2-unified-ghc-prep` Hadrian audit triad (`e3b2bec3d`).
  - **Astra Approved `> 5x` Perf Plan Executed:** Landed single-copy GCD (`3e46df4ee`), default-off RTS phase counters (`5c600bb2e`), Tier-4 `type=compile` vs `cold-e2e` separation (`2746dc89c`/`f31ff7ee4`), cold `core-slim` AOT (`e6a6f6716`), `counted-arith-direct` typed JVM lowering (`5b5e4b1e0`), Pap-free wide-lazy catch transfer (`550449d10`), streaming `BigNat` decimal show (`cf033c83c`), STM flat-transaction direct-slot commit (`8f97a0121`), and `rts-cold-link` (`017fc0cf0`).
  - **Perf & Stackage Refreshes:** Ingested complete **Snapshot #58** (`2026-12-02-post-527db397b-w94z`, `39` warm cells `1.581x`, Graal warm `42/42` `1.926x`, Graal cold `43/43` `13.142x`, NoFib `fast` **`114/118`** byte-identical); rebuilt L0 `stock-stable-ghc` with optimized Nix `stable-ghc` (`2.47x -> 0.18x` median wall ratio) and advanced Stackage overlay Waves 14–16 (`109 -> 122` packages).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `9` active-or-isolated tracks — all percentages truthful; `3` recurring standing gates (`testsuite-pixel`, `perf-parity-100pct`, `closed-loop-remediation`) verified active.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check OK`; `estimation-dashboard --check OK` (`363` samples, up from `352`).
- **Layer 4 (Lanes & Jobs):** `darwin-4` running `job-0707` (`post-gi-temurin-warm-cold` measuring all 6 patched `> 5x` clusters), `darwin-3` running `job-0718` (`ncg-ffi-foundation-verify`); `46` worktrees (`0` missing registrations to prune; active writer worktrees preserved). Caught `standing stackage-next-shard (auto)` no-op repeat loop on `darwin-5` (`job-0687..0699`) and flagged to Hydrogen (`%1`) along with `muse` refill + `25–30m` harvest timer cadence.
- **Layer 5 (Signals):** `remediation-backlog.json` `66` items (`15 P2 / 51 P3` — P2 down `16 -> 15`, `--check OK`); `flag-sprawl-registry.json` `387` entries (`ghcjvm.rts.counters` cleanly registered in `c8ce11c79`).

### Decisions & Actions Taken
1. Verified `TODO.md`, `estimation-dashboard.json` (`363` samples), and `remediation-backlog.json` (`66` items) in sync with zero drift.
2. Flagged the `standing stackage-next-shard (auto)` no-op loop and burn/concurrency rebalance to Hydrogen (`%1`); verified `darwin-3` immediately picked up `job-0718`.
3. Logged Pass #8 in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #9 — 2026-12-03 04:25 JST (2026-12-02 19:25 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `28` tracks (`19 DONE`, `6 ACTIVE`, `1 QUALIFYING`, `1 PROD CUTOVER`, `1 ISOLATED`, `39` active/pending slices; `3` `RECURRING GATE` tracks verified). Major landings since Pass #8 (`c19890954 -> 1a619aa98`):
  - **Perf & RTS:** Landed **Slice I** (`61bb8cfab`, direct `invokestatic` fast-call for forwarder-leaf chains), `3d9842957` (`rts-cold-link-deep`: memoize repeated descriptor validation per `Loader.check`), `d2bee6cd4` (`rts-stm-deep`: single-level chain-validation fast path), `efae97675` (`rts-catch-sync-deep`), `9aa7e756c` (`MVar` backoff-counters), `62af4f81c` (`counted-arith-direct` `W_SEL` long-compare fix), and `c6f4c6f80` (`wheel-phase-profile`).
  - **Live Perf Milestones & Regression Catches:** Tier-1 warm geomean hit **`0.740x`** (`10/10` cells — 26% faster than native GHC `-O2`!) and Tier-3 cold dropped **`-16.2%`** (`20.11x -> 16.85x`). Caught two live pre-ingest regressions in `d4-w94z132-t2-warm` (`bignum-arith-show:arith` `9.09x -> 36.04x` from `5b5e4b1e0`/`62af4f81c` and `word-bitops` `11.76x`/`13.55x` from `332b6fdb6` `drop 1`) and alerted Hydrogen (`%1`) before ingest.
  - **Ecosystem & Quality:** Stackage Waves 17–20 (`122 -> 144` overlay-qualified packages!), `pixel` adapter +28 evidenced diagnostic spellings (`85a2f9efe`, `fe1014038`), NoFib remaining-4 uniform bare-name fallback (`0ec3ad1d5`), and JMM/fail-closed audits (`1eed6cf81`, `24d07d0a4`, `6323d12f4`, `b06a5c643`, `a92cdbe88`).
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `9` active-or-isolated tracks — all percentages remain truthful pending post-regression-fix Snapshot #59 ingest and real target Stackage/flagship runs.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check OK`; `estimation-dashboard --check OK` (`380` samples, up from `363`).
- **Layer 4 (Lanes & Jobs):** `3/3` remote builders busy and balanced (`darwin-4`: `job-0789` + `job-0790`/`0796` queued; `darwin-3`: `job-0795`; `darwin-5`: `job-0797`); `48` worktrees (`0` missing registrations to prune; active writer worktrees preserved).
- **Layer 5 (Signals):** `remediation-backlog.json` `66` items (`15 P2 / 51 P3`, `--check OK`); `flag-sprawl-registry.json` `388` entries synced cleanly (`1a619aa98`).

### Decisions & Actions Taken
1. Verified `TODO.md`, `estimation-dashboard.json` (`380` samples), and `remediation-backlog.json` (`66` items) in sync with zero drift.
2. Blocked ingest of `d4-w94z132-t2-warm` until the `bignum-arith-show:arith` (`36.04x`) and `word-bitops` (`drop 1`) regressions are resolved by Hydrogen (`%1`).
3. Logged Pass #9 in `docs/operations/WORK-GROOMING-LOG.md`.

---

## Pass #10 — 2026-12-03 08:25 JST (2026-12-02 23:25 UTC)

### Findings Across Layers 1–5
- **Layer 1 (Milestones):** `28` tracks (`19 DONE`, `6 ACTIVE`, `1 QUALIFYING`, `1 PROD CUTOVER`, `1 ISOLATED`, `39` active/pending slices; `3` `P0` tracks: `perf-parity-100pct`, `testsuite-pixel`, `mstg-multibackend`). Major landings since Pass #9 (`9c2a1595a -> a47b5d02b`):
  - **P0 Reprioritization & Pause:** Promoted `testsuite-pixel` to **`P0`** (`3b966adf1`), paused `stackage-conformance` (at **`155`** overlay-qualified packages after Wave 22 `97fefa7cb`) and `flagship-apps` via `[paused:true]` in `BUILDQUEUE.md` (`7aae690eb`), redirecting 100% of `muse` + remote capacity onto the 3 `P0` tracks.
  - **Perf & JFR Attribution:** GraalVM 25 Tier-1 warm hit **`0.680x`** (`8/8`), Temurin Tier-1 warm held **`0.759x`** (`10/10`), Tier-2 cold dropped **`-21%` to `-23%`** (`910ms -> 708-716ms`), and Tier-3 cold/phase dropped **`-20.0%`** (`20.11x -> 16.08x`). Completed JFR attribution (`job-0805`, `job-0806`), landed `417dcac7f` (`nofib-118-closure`), `48559b7a2` (`rts(bigint-ops-opt)` `5x1` `quot128`), and `1a134c16f` (`ForeignPtr` wrapper fast path).
  - **P0 Pixel & Audits:** Landed `a47b5d02b` (`pixel-ng-ways` honest `have_llvm` + `optllvm`), `295b96618` (`pixel-stock-closures`), `3bff6ac7d` (`pixel-temurin-drain`), and deep fail-closed audits across `rts`, `compiler`, `hs-llvm`, `hs-mstg-ghcd`, and `scripts`.
- **Layer 2 (Tracks, `INV-TEST-005`):** Audited all `19 DONE` / `9` active-or-isolated tracks — all percentages truthful; `3` recurring standing gates (`perf-parity-100pct`, `testsuite-pixel`, `closed-loop-remediation`) verified active.
- **Layer 3 (Slices & `TODO.md`):** `sync_todo_tracks --check OK`; `estimation-dashboard --check OK` (`395` samples, up from `380`).
- **Layer 4 (Lanes & Jobs):** Reaped stuck `job-0796` and recovered `darwin-4` disk (`116 MiB / 100% -> 22 GiB free / 43%`). Currently `darwin-3` running `job-0868` (`perf-freshness`) with `job-0869` (`pixel-stock-914-v2`) queued, `darwin-4` running `job-0870` (`nofib5-and-jfr-tails`). `51` worktrees (`0` missing registrations to prune; active writer worktrees preserved).
- **Layer 5 (Signals):** `remediation-backlog.json` `66` items (`15 P2 / 51 P3`, `--check OK`); `flag-sprawl-registry.json` `388` entries synced cleanly.

### Decisions & Actions Taken
1. Verified `TODO.md`, `estimation-dashboard.json` (`395` samples), and `remediation-backlog.json` (`66` items) in sync with zero drift.
2. Verified `[paused:true]` in `BUILDQUEUE.md` stopped the `standing stackage-next-shard (auto)` repeat loop on `darwin-5`.
3. Logged Pass #10 in `docs/operations/WORK-GROOMING-LOG.md`.
