# Limitations and smallest next permitted diagnostic

## Facts (this slice)

1. Literal exact-comm discovery (`comm == nix-daemon`) found **zero** processes on this host.
2. One idle daemon discovered via known worker store-path suffix; queried fields recorded in `process-shape-sample.json`.
3. No `nix-build` client at sample time.
4. Idle daemon argv contains **no** Rev47 drv token (`c6x86xrq…`).
5. `scripts/nix_tree_attribution._daemon_comm` would **not** match observed store-path `comm`.

## Limitations

- **No active builder** → active-builder complete-tree attribution classified **UNAVAILABLE** (not proven, not falsified).
- **Idle-only sample** → cannot test drv-token daemon candidate matching or builder ppid descent.
- **Darwin comm shape** → ps `comm` may be store-path, not short name; strict literal exact-comm filter misses idle daemon unless worker suffix allowed.
- **`sample_ps_rows()` in attribution** uses broad `ps -ax` with args — this slice intentionally did **not** replicate that; per-PID queries only.
- **`lstart` / `uid`** captured but not consumed by current attribution code.

## Smallest next permitted diagnostic (still read-only until authorized)

1. During an **already-running authorized supervised build** (not started by this slice): repeat exact-comm + worker-suffix discovery, query discovered PIDs only, check whether any daemon/builder argv contains the instrumented drv token.
2. If operator authorizes **no new build**, next step is **launcher/telemetry design slice** addressing comm normalization + attribution_worst_state aggregation — not live proof.

## Hard false (unchanged)

launch / live proof / fix / retry / wire20 / commit / recipe change / broad ps argv capture
