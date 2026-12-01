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
