<!-- SPDX-License-Identifier: Apache-2.0 -->
# 073400Z standing-auth H2010 wire — diagnosis

First production attempt under AGENTS.md item 14 after 070800Z rts fix.
No `--rebuild`. Diagnosis from preserved logs only.

## Preserved production facts

| Field | Value |
|-------|--------|
| Parent commit | `736c489` (standing auth) |
| Helper wired | `e7282a3d…` |
| NEW drv | `2i2f12makfs723mp7w58xcy6sh4ndm1k-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `w5dazzd4ldvsc1zidnqshl2n0x5fzcwq-ghc-jvm-native-oracle-9.14` |
| Supervise | python **75384** → nix **75385** |
| Exit | **1**, `stop=None`, wall **1882.1s**, log **232633** bytes |
| Caps | Neither wall (14400s) nor no-output (3600s) fired |

## Progress vs 063400Z (FACT)

| Package | 063400Z (pre-rts-fix) | 073400Z |
|---------|----------------------|---------|
| `host:rts-1.0.3-threaded-debug` | `FileExistsError` at `unique_rsp_path` | **Completed** (3-line install log) |
| `host:Cabal-syntax-3.17.0.0` | Not reached | **Failed** — new failure class |

070800Z rts shadow race fix **verified in production**.

## Failure (FACT)

GHC error during stage2-host Cabal-syntax configure/build:

```
<command line>: Package environment "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax/=-" not found
```

Preserved Cabal-syntax log (`856f513f…`): **4 lines** — configure, GHC error,
preprocess/build lines. **No** `OptPOutStableError`, **No** `OptPShadowRelTrace`
ord=1. H2010 falsifier **unevaluated**.

Compare 044400Z incomplete out `fs0w5p55…`: **12-line** log with
`OptPOutStableError`, `rel_has_store_hash`, cwd escape — OptP gate reached.

## Classification

| Label | Statement |
|-------|-----------|
| FACT | Error path ends with `Cabal-syntax/=-` under cabal-src store |
| FACT | Log is 4 lines; no OptP capture stderr in package log |
| FACT | rts threaded-debug completed under `e7282a3d…` |
| INFERENCE | Failure is GHC `-package-env` resolution, not OptPOutStableError |
| UNEVALUATED | ord=1 `OptPShadowRelTrace` H2010 gate on success path |

## Offline follow-up (081200Z)

Bounded diagnosis of `absolutize_non_optp_path_args` when `exec_cwd` is set
(060700Z cross-store path). See
`2026-08-24T081200Z-0020-p-det-optp-stage2-cabal-syntax-h2010-package-env-absolutize`.

Recipe restored from `prev_flake.nix` / `prev_native_ghc.nix`. No capture orphans.
