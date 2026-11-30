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

## Queued

- [ ] **standing perf-freshness snapshot (auto) [latest snapshot 8.0h old]** `[id:bq-auto-014] [P1] [host:aarch64-darwin-3.lan] [timeout:14400s] [preset:perf-freshness-snapshot] [rule:perf-freshness]`

## Standing Auto-Refill

When a builder is `idle` and `## Queued` holds no eligible job for it,
`scripts/buildqueue.py pick_next_for_host()` evaluates these rules in order
and synthesizes the first applicable rule into a `## Queued` entry (tagged
`[rule:<name>]`). A rule is skipped while one of its jobs is already running
or one completed within its cooldown window.

- [ ] **perf-freshness** — if the newest `docs/reports/perf-history.json` snapshot
  is older than 8h, queue a full Tier-all bench snapshot on
  `aarch64-darwin-3.lan`. `[rule:perf-freshness] [host:aarch64-darwin-3.lan] [cooldown:8h] [priority:P1] [timeout:14400s] [preset:perf-freshness-snapshot]`
- [ ] **stackage-next-shard** — if any `docs/reports/stackage-matrix-runs.json`
  cell is still `PENDING`, queue the next Stackage shard on any host.
  `[rule:stackage-next-shard] [host:any] [cooldown:15m] [priority:P1] [timeout:14400s] [preset:stackage-next-shard]`
- [ ] **flagship-next-app** — if any `docs/reports/flagship-apps-status.json` app
  is not yet fully built, queue the next Flagship app build on any host.
  `[rule:flagship-next-app] [host:any] [cooldown:15m] [priority:P2] [timeout:14400s] [preset:flagship-next-app]`
- [ ] **stock-runtests-refresh** — if the `stock` normal run in
  `docs/reports/ghc-stock-runtests.json` is older than 24h, queue a refresh
  on any host. `[rule:stock-runtests-refresh] [host:any] [cooldown:24h] [priority:P2] [timeout:14400s] [preset:stock-runtests-refresh]`

## Completed (Recent)

Last 25 completed entries (newest last). Completed lines keep their
`[rule:...]` provenance tag when they were auto-synthesized.

- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-025] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:4s] [finished:2026-11-30T08:59:16Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 605.1h old]** `[id:bq-auto-026] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:9s] [finished:2026-11-30T09:21:17Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-001] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:9s] [finished:2026-11-30T10:03:25Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-027] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:6s] [finished:2026-11-30T10:04:46Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 606.3h old]** `[id:bq-auto-002] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:30s] [finished:2026-11-30T10:21:50Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-003] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:8s] [finished:2026-11-30T11:04:23Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-004] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:11s] [finished:2026-11-30T11:05:59Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 607.3h old]** `[id:bq-auto-005] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:1] [dur:17s] [finished:2026-11-30T11:59:55Z]`
- [x] **standing stackage-next-shard (auto) [568 cells pending (e.g. Diff)]** `[id:bq-auto-006] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] [dur:21s] [finished:2026-11-30T12:06:41Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-007] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:1] [dur:4s] [finished:2026-11-30T12:07:26Z]`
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
<!-- no completed entries yet -->
