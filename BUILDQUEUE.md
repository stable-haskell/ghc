# Build Queue (Remote-Builder Ground Truth)

This file is the human-editable ground truth for remote builders. Builders
(and `scripts/buildqueue.py`) claim work from `## Queued`, synthesize fallback
work from `## Standing Auto-Refill`, and record outcomes in
`## Completed (Recent)`. Lines outside the managed checkbox lines are free-form
prose and are preserved verbatim by the tooling.

**Line format (queued):**

`- [ ] **<Title>** \`[id:bq-001] [P1] [host:any] [timeout:3600s] [cmd:...]\``

or with a named safe preset from `scripts/buildqueue.py` (`PRESETS`):

`- [ ] **<Title>** \`[id:bq-001] [P1] [host:any] [timeout:3600s] [preset:...]\``

**Tag legend:**

- `[id:...]` — unique job id (`bq-NNN` or `bq-auto-...`), required.
- `[P0]`, `[P1]`, `[P2]` — priority (`P0` highest), required.
- `[host:...]` — `any` or one of `aarch64-darwin-1.lan`,
  `aarch64-darwin-3.lan`, `aarch64-darwin-4.lan`, `aarch64-darwin-5.lan`.
- `[timeout:...]` — max wall time (`3600s`, `60m`, `2h`; must be `> 0` and
  `<= 14400s`), required.
- `[cmd:...]` or `[preset:...]` — shell command or preset name, required
  (exactly one of the two).
- `[rule:...]` — standing-rule provenance for auto-synthesized jobs.
- Completed lines additionally carry `[rc:...]` (exit code), `[dur:...]`
  (e.g. `750s`), and `[finished:...]` (UTC ISO-8601).

Ephemeral runtime state (which host runs which job, PID, remote log path,
`started_at`) lives in `/tmp/jvm-ghc-events/buildqueue-runtime.json`
(override with `--runtime-file` / `JVM_GHC_BUILDQUEUE_RUNTIME`) and is never
committed to Git.

## Operator Policy (Active)

1. **Correctness & Unified In-GHC Architecture First (User Decision 2026-12-06):**
   - **Defer performance honing (`perf-parity-100pct` → `P2`) until the end** — NO isolated microbenchmark tuning, and NO further `perf-*-b3` optimization waves on the soon-to-be-retired split `jvm/compiler/` Java subprocess! Only optimize performance earlier when strictly imperative because testing/compiling takes too long (e.g., `ghcd` + `boot-archive` pixel speedup), and wait for full, clean perf coverage across all Perf pages before honing.
   - **Active P0 Execution Order:**
     1. **`testsuite-pixel` → 100% green** (all 3 Macs `darwin-3`/`4`/`5` + `muse` lanes):
        - Enable & verify `ghcd` + `boot-archive` speedup (`50507b6e4`) on live `temurin-jar`/`graal-jar` pixel runs (~30–45m vs 4–6h).
        - **Wave 1 (Now):** Finish `stock` (`9.14.1`, `99.98%` normal) & `stock-stable-ghc` (`99.72%` normal), and drain **`temurin-jar` (`normal` + `opt`) from `74%` → `100%` green**.
        - **Wave 2 (In parallel on `darwin-3`/`4`/`5`):** Bring up native **`ghc-ng-ncg` (`-fasm`)**, **`ghc-ng-llvm`**, and fresh **`graal-jar` (`normal` + `opt`)** to **100% green**.
        - **Wave 3 (Next):** Drive **`clr` (`.NET 10`)** and **`wasmgc` (`Wasmtime`)** pixel to green (then self-hosted `temurin-ncg`/`temurin-llvm`).
     2. **`mstg-multibackend`** correctness across all targets.
     3. **`unified-ghc-single-binary` (Goal 0037 — promoted to `P0`):** Finish the proper **in-GHC single-binary merge** (`./boot && ./configure && hadrian/build`, folding all backends + `--daemon`/`--lsp`/`--dap`/`--mcp` in-process and retiring the frontend/backend split).
   - **Next (P1/P2 after P0):** `flagship-apps`, `stackage-conformance`, and `release-distribution`.
   - **Final phase (P2 after unified in-GHC + 100% green pixel + clean full Perf pages):** `perf-parity-100pct` honing across all targets with zero guesswork.
2. **Same-Commit Full-Target Perf Baselines:** Keep only lightweight periodic same-commit perf snapshots across all targets (`temurin`, `graalvm`, `clr_net10`, `wasmgc_wasmtime47`, `llvm_phaseb`) to ensure full, clean perf page coverage and guard against regressions until Phase 4 perf honing begins.
3. **Paused until P0 integrated:** `stackage-conformance` and `flagship-apps` remain `[paused:true]` until `perf-parity-100pct`, `testsuite-pixel`, and `mstg-multibackend` are integrated.
4. **Minimal-Flag Test Entrypoints (`INV-QUAL-008`):** Dispatch remote pixel, NoFib, and perf-wave jobs via thin, `shellcheck`-clean, fail-fast wrappers (`scripts/pixel.sh <variant>@<gitrev> <way>`, `scripts/nofib.sh <variant>@<gitrev> <speed>`, `scripts/perf-wave.sh <target>@<gitrev> [warm|cold|all]`) with built-in freshness guards and early fail-closed preflight — never hand-rolled 15-flag shell one-liners.

## Queued

## Standing Auto-Refill

When a builder is `idle` and `## Queued` holds no eligible job for it,
`scripts/buildqueue.py pick_next_for_host()` evaluates these rules in order
and synthesizes the first applicable rule into a `## Queued` entry (tagged
`[rule:<name>]`). A rule is skipped while one of its jobs is already running
or one completed within its cooldown window.

- [ ] **perf-freshness** — if the newest `docs/reports/perf-history.json` snapshot
  is older than 8h, queue a full Tier-all bench snapshot on
  `aarch64-darwin-3.lan` (paused: superseded by Hydrogen's same-commit 5-target perf waves). `[rule:perf-freshness] [paused:true] [host:aarch64-darwin-3.lan] [cooldown:24h] [priority:P2] [timeout:14400s] [preset:perf-freshness-snapshot]`
- [ ] **stackage-next-shard** — if any `docs/reports/stackage-matrix-runs.json`
  cell is still `PENDING`, queue the next Stackage shard on any host.
  `[rule:stackage-next-shard] [paused:true] [host:any] [cooldown:15m] [priority:P1] [timeout:14400s] [preset:stackage-next-shard]`
- [ ] **flagship-next-app** — if any `docs/reports/flagship-apps-status.json` app
  is not yet fully built, queue the next Flagship app build on any host.
  `[rule:flagship-next-app] [paused:true] [host:any] [cooldown:15m] [priority:P2] [timeout:14400s] [preset:flagship-next-app]`
- [ ] **stock-runtests-refresh** — if the `stock` normal run in
  `docs/reports/ghc-stock-runtests.json` is older than 24h, queue a refresh
  on any host. `[rule:stock-runtests-refresh] [paused:true] [host:any] [cooldown:24h] [priority:P2] [timeout:14400s] [preset:stock-runtests-refresh]`

## Completed (Recent)

Last 25 completed entries (newest last). Completed lines keep their
`[rule:...]` provenance tag when they were auto-synthesized.

- [x] **standing stock-runtests-refresh (auto) [stock run 609.0h old]** `[id:bq-auto-008] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:16s] [finished:2026-11-30T13:02:41Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-009] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:18s] [finished:2026-11-30T13:07:15Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-010] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:17s] [finished:2026-11-30T13:12:37Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 610.0h old]** `[id:bq-auto-011] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:40s] [finished:2026-11-30T14:03:22Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-012] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:10s] [finished:2026-11-30T14:07:40Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-013] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:14s] [finished:2026-11-30T14:12:52Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 611.0h old]** `[id:bq-auto-015] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:34s] [finished:2026-11-30T15:04:11Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-016] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:20s] [finished:2026-11-30T15:09:13Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-017] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:10s] [finished:2026-11-30T15:14:20Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 612.0h old]** `[id:bq-auto-018] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:21s] [finished:2026-11-30T16:05:21Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-019] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:24s] [finished:2026-11-30T16:14:53Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-028] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:4s] [finished:2026-11-30T16:15:38Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 613.1h old]** `[id:bq-auto-020] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:14s] [finished:2026-11-30T17:05:42Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-021] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:18s] [finished:2026-11-30T17:16:50Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-022] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:6s] [finished:2026-11-30T17:18:13Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 614.1h old]** `[id:bq-auto-023] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:20s] [finished:2026-11-30T18:06:36Z]`
- [x] **standing stackage-next-shard (auto) [497 cells pending (e.g. Diff)]** `[id:bq-auto-024] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:20s] [finished:2026-11-30T18:21:28Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-025] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:3s] [finished:2026-11-30T18:22:11Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 615.1h old]** `[id:bq-auto-001] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:2s] [finished:2026-11-30T19:11:42Z]`
- [x] **standing stackage-next-shard (auto) [426 cells pending (e.g. Diff)]** `[id:bq-auto-026] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:18s] [finished:2026-11-30T19:30:51Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-027] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:4s] [finished:2026-11-30T19:31:34Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 616.2h old]** `[id:bq-auto-002] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:19s] [finished:2026-11-30T20:15:52Z]`
- [x] **standing stackage-next-shard (auto) [426 cells pending (e.g. Diff)]** `[id:bq-auto-003] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:3s] [finished:2026-11-30T20:48:43Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-004] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:4s] [finished:2026-11-30T20:49:47Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 617.2h old]** `[id:bq-auto-005] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:4s] [finished:2026-11-30T21:20:51Z]`
<!-- no completed entries yet -->
