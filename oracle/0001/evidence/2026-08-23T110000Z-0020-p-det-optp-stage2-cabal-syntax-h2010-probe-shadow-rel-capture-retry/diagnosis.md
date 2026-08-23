<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture retry — no-output cap abort (110000Z)

## Verdict (FACT)

Supervised capture drv **aborted** by configured **no-output cap** before
stage2-host Cabal-syntax. H2010 ord=1 falsifier **unevaluated**. Supervisor
repair **worked**: cap enforced, child reaped, **no orphans**.

## Timeline (FACT)

| Event | UTC |
|-------|-----|
| Supervise start (python 11536; nix child 11537) | 2026-08-23T14:06:18Z |
| Last nix stderr activity (unix-2.8.8.0 lib build) | ~2026-08-23T17:08:47Z |
| Supervisor stop `no-output` | 2026-08-23T17:28:47Z |
| Wall from start | 12148s (~3h22m) |
| Silence at cap | 1200s |

Configured caps: `no_output=1200s`, `wall=14400s`, `max_nproc=24`,
`max_log_bytes=2GiB`. Script uses `agent_supervisor.run_supervised` (109000Z
repair lineage).

## Supervision outcome (FACT)

- `stop_reason=no-output`, supervise exit **124**, nix exit **1** (`interrupted by the user`)
- Child pid **11537** terminated by supervisor; post-exit scan: **no capture processes**
- Unlike 107000Z attempt 1: **no orphan** to PID 1; no operator pid cleanup required

## Build path reached (FACT)

- Capture drv: `3pjx2lcdpwpf3w6b2hhzyix2jq6hwnjm-ghc-jvm-native-oracle-9.14.drv`
- Incomplete capture out preserved: `fs0w5p55…`
- Semantic wire incomplete out preserved: `pxnbg7z82…`
- Cabal-syntax listed in plan (`host`/`build` first run) but **not compiled**
- Last log: stage1 `unix-2.8.8.0` (lib) build
- `h2010_stage2_host_cabal_syntax_reached`: false
- `h2010_falsifier_evaluated`: false

## Prior evidence (FACT)

107000Z attempt-1 raw logs and `supervise_nix_build.attempt1-broken.py` **unchanged**.
This slice references that directory only.

## Recipe hygiene (FACT)

Live `flake.nix` and `nix/native-ghc.nix` restored from `prev_*` post-abort.
Helper `594d9b63…` retained. No `--rebuild` on any incomplete out.

## Unknowns

- Whether ord=1 would name `OptPShadowRelTrace` site/gate if capture reached stage2-host
- Whether 1200s no-output is sufficient for stage1 compile silence on this host
