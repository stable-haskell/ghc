<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage2 host Cabal-syntax exit-2 diagnostic (044400Z forensic)

Read from preserved incomplete out `fs0w5p55…` without rebuild.

## Source (FACT)

| Field | Value |
|-------|--------|
| Incomplete out | `fs0w5p55qhp8q398hlvng739mp38zvjg-ghc-jvm-native-oracle-9.14` |
| Package log path | `stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0` |
| Log SHA-256 | `f927530572166689553d3a5be680231252f2737569951782b4fa51440eb6eb4c` |
| Log lines | 12 |
| Capture copy | `captured/fs0w5p55…/stage2/logs/host/…/Cabal-syntax-3.17.0.0` |

Compare capture-off semantic wire (104000Z / `pxnbg7z82…`): same path,
**4 lines**, SHA `9bf3ccec…`, line 2 only `OptPOutStableError` (no shadow-rel
trace).

## Exact package log lines (FACT)

| Line | Text |
|------|------|
| 1 | `Configuring library for Cabal-syntax-3.17.0.0...` |
| 2 | `OptPOutStableError` |
| 3 | `OptPArgvCapture v1 … err=other` (scrubbed `--make` argv; n=40) |
| 4 | `OptPCaptureExc v1 err=other msg=shadow relative path escapes cwd` |
| 5 | `OptPArgvCapture v2 … err=other` (scrubbed; n=215) |
| 6 | `OptPRspCapture v1 …` (scrubbed rsp; n=215) |
| 7 | `OptPH2010ProbeTrace v1 ord=1 phase=predicate … h2010_probe=1 fail_clause=none` |
| 8 | `OptPH2010ProbeTrace v1 ord=1 phase=branch name=h2010_library_make order=4` |
| 9 | `OptPH2010ProbeTrace v1 ord=1 phase=shadow … w_ok=1` |
| 10 | `OptPShadowRelTrace v1 site=approved_shadow_relative_optp gate=rel_has_store_hash source_dirs_n=1 branch=-` |
| 11 | `Preprocessing library for Cabal-syntax-3.17.0.0...` |
| 12 | `Building library for Cabal-syntax-3.17.0.0...` |

## Exit-code-2 diagnostic (FACT)

1. **Immediate exception (line 4):** `shadow relative path escapes cwd` →
   `OptPOutStableError` (line 2).
2. **Cabal wrapper (nix stderr):** `[Cabal-7125] Failed to build
   host:Cabal-syntax-3.17.0.0 … exit code 2`.
3. **Ord=1 gate naming (line 10):** `OptPShadowRelTrace` emits
   `site=approved_shadow_relative_optp` `gate=rel_has_store_hash` before
   preprocess/build lines — gate **named**, build still **failed**.

## Supporting argv/rsp hashes (FACT — scrubbed capture lines)

| Artifact | SHA-256 |
|----------|---------|
| Line 5 `OptPArgvCapture v2` | `42c24bd4db944477538452549b0350748cddb1ec327a8b10660eaf19c61b2f7c` |
| Line 6 `OptPRspCapture v1` | `b4cebb31cf7d5d148edd50210d6614ee001e554c60ddfc7c003610ef7ed81d8d` |

## Classification (INFERENCE)

- **stage2 host Cabal-syntax reached:** yes (configure + capture traces + preprocess/build started)
- **H2010 ord=1 site/gate emitted:** yes (`rel_has_store_hash` / `approved_shadow_relative_optp`)
- **H2010 falsifier met:** **no** — build terminated exit 2; `OptPOutStableError` from shadow-rel cwd escape, not a successful gate pass
- **Distinct from 043100Z starvation:** natural Cabal/GHC failure class with diagnostic capture

## Unknowns

- Which specific `-optP` path triggered `shadow relative path escapes cwd`
- Whether GHC compile after line 12 produced additional errors (log ends at line 12)
