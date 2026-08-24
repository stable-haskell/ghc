<!-- SPDX-License-Identifier: Apache-2.0 -->
# 043100Z host-starvation contamination (post-run)

## Classification (INFERENCE)

Treat the 043100Z wall timeout as **host-starvation contaminated**. Do **not**
treat wall=14400.4s as evidence that native GHC intrinsically requires four
hours to pass stage1 unix configure on an idle host.

## Supervise outcome (FACT)

| Field | Value |
|-------|-------|
| `stop_reason` | `timeout` |
| `wall_s` | 14400.4 |
| `log_bytes` (combined) | 57097 |
| Nix child | 46851 — **gone** after stop |
| Capture processes post-exit | **none** |
| Stage2-host Cabal-syntax | **not reached** |
| H2010 ord=1 falsifier | **unevaluated** |

## Direct process evidence during/around the run (FACT — operator report)

- Cabal PID **20364** waited on two `unix-2.8.8.0` configure processes
  (host/build) for **~2h31m**.
- Each configure process was blocked in **clang conftest** probes.
- Host load observed ≈ **167**; ≈ **125** runnable; **0%** idle.
- At least **86** matching unrelated `zw3rk/vnc` CPU-burner command processes
  were visible, including multiple orphaned ≈**22.5h** sessions each launching
  **28** infinite `while :; do :; done` burners.

## Post-exit corroboration (FACT — observation-only, 2026-08-24T03:40Z local)

- Capture argv: still absent (`pgrep` clean).
- Unrelated `zw3rk/vnc` burner parent shells still present (sample etime
  ≈22h44m; command bodies include `for i in $(seq 1 28); do (while :; do :;
  done) & done`).
- `uptime` load averages still elevated (sample: 130.23, 138.87, 146.92);
  `hw.ncpu=10`.
- **MUST-NOT:** kill those unrelated processes without operator authorization
  (not done here).

## Uncertainty

- Exact fraction of the 14400s wall attributable to burner contention vs
  configure work remains unquantified.
- Whether Cabal PID 20364 and the two unix configure children would have
  finished under idle load within a much shorter wall is **unknown** without
  a clean-host rerun (not authorized).
- Whether incomplete-out resume alone (without starvation) would have reached
  `Building unix-2.8.8.0` or stage2-host Cabal-syntax is **unknown**.

## Policy for next capture (TARGET-DEFINED)

Any future H2010 capture `AUTHORIZED` should require a recorded **clean-host
preflight** (load/runnable/idle and absence of known burner patterns) or an
explicit operator waiver of that preflight.
