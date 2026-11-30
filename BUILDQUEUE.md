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

- [x] **stock-stable-ghc-delta-rca** `[id:bq-001] [P0] [host:aarch64-darwin-5.lan] [timeout:7200s] [preset:stock-stable-ghc-delta-rca] [rc:1] [dur:5s] [finished:2026-11-30T04:38:42Z]`
- [x] **stackage-matrix-shard-1-4** `[id:bq-002] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-matrix-shard-1-4] [rc:0] [dur:9s] [finished:2026-11-30T04:40:11Z]`
- [x] **stackage-matrix-shard-2-4** `[id:bq-003] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-matrix-shard-2-4] [rc:0] [dur:11s] [finished:2026-11-30T04:41:42Z]`
- [x] **post-wave44-clean-nofib-suite35** `[id:bq-004] [P2] [host:aarch64-darwin-5.lan] [timeout:10800s] [preset:post-wave44-clean-nofib-suite35] [rc:2] [dur:4s] [finished:2026-11-30T04:42:47Z]`
- [x] **standing stackage-next-shard (auto) [408 cells pending (e.g. Diff)]** `[id:bq-auto-001] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:0] [dur:9s] [finished:2026-11-30T04:44:12Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-002] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:2] [dur:14s] [finished:2026-11-30T04:45:45Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 600.7h old]** `[id:bq-auto-003] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:17s] [finished:2026-11-30T04:47:15Z]`
- [x] **standing stackage-next-shard (auto) [408 cells pending (e.g. Diff)]** `[id:bq-auto-004] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:0] [dur:11s] [finished:2026-11-30T05:44:41Z]`
- [x] **standing stackage-next-shard (auto) [408 cells pending (e.g. Diff)]** `[id:bq-auto-005] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stackage-next-shard] [rule:stackage-next-shard] [rc:0] [dur:15s] [finished:2026-11-30T05:46:22Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-006] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:2] [dur:16s] [finished:2026-11-30T05:48:09Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-007] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:2] [dur:11s] [finished:2026-11-30T05:49:48Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-008] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:2] [dur:10s] [finished:2026-11-30T05:51:26Z]`
- [x] **standing flagship-next-app (auto) [next pending app: cabal-install]** `[id:bq-auto-009] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:flagship-next-app] [rule:flagship-next-app] [rc:2] [dur:7s] [finished:2026-11-30T05:52:42Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-010] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:10s] [finished:2026-11-30T05:54:02Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-011] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:14s] [finished:2026-11-30T05:55:40Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-012] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:14s] [finished:2026-11-30T05:57:19Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-013] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:10s] [finished:2026-11-30T05:59:10Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-014] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:8s] [finished:2026-11-30T06:00:33Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.8h old]** `[id:bq-auto-015] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:16s] [finished:2026-11-30T06:01:55Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.9h old]** `[id:bq-auto-016] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:11s] [finished:2026-11-30T06:03:09Z]`
- [x] **standing stock-runtests-refresh (auto) [stock run 601.9h old]** `[id:bq-auto-017] [P2] [host:aarch64-darwin-5.lan] [timeout:14400s] [preset:stock-runtests-refresh] [rule:stock-runtests-refresh] [rc:2] [dur:6s] [finished:2026-11-30T06:04:39Z]`
<!-- no completed entries yet -->
