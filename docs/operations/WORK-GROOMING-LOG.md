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
