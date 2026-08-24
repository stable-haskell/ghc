<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 preflight capture retry — stage2 Cabal-syntax build failure (044400Z)

## Verdict (FACT)

Supervised capture retry **failed** with nix exit **1** after wall **2310.4s**
(~38.5m). Not wall/no-output cap. H2010 ord=1 **evaluated and not met**:
`OptPShadowRelTrace` names `site=approved_shadow_relative_optp`
`gate=rel_has_store_hash`, but build exits **2** on `OptPOutStableError` /
`shadow relative path escapes cwd`. Child reaped; no capture orphans.

Host was **improved but not fully idle** per preflight (`preflight.md`).

## Authorization (FACT)

Fresh operator authorization from HEAD `9cec6e0`. Clean-host preflight
recorded; operator waived continuing with two old PPID-1 VNC processes and
decaying load averages.

## Timeline (FACT)

| Event | UTC |
|-------|-----|
| Supervise start (python 44320; nix 44321) | 2026-08-24T04:44:41Z |
| Nix failure | 2026-08-24T05:23:12Z |
| Wall | 2310.4s |
| Log bytes | 231828 |
| `stop_reason` | null (natural build failure) |

Caps configured: `no_output=3600s`, `wall=14400s` — neither triggered.

## Build path reached (FACT)

- Capture drv: `3pjx2lcdpwpf3w6b2hhzyix2jq6hwnjm-ghc-jvm-native-oracle-9.14.drv`
- Incomplete outs preserved: `fs0w5p55…`, `pxnbg7z82…`
- Progressed past prior starvation-contaminated 043100Z plateau (unix configure)
- Stage1: Cabal-syntax built/installed successfully
- Stage2: `Building host:Cabal-syntax-3.17.0.0 (lib)` then
  `Failed to build host:Cabal-syntax-3.17.0.0 … exit code 2`
- **stage2 host Cabal-syntax reached:** yes
- `h2010_falsifier_evaluated`: **true** (capture traces on package log)
- `h2010_falsifier_met`: **false** (exit 2; cwd escape)

## Exit-code-2 diagnostic (FACT — forensic, no rebuild)

Preserved package log `fs0w5p55…/stage2/logs/host/…/Cabal-syntax-3.17.0.0`
(SHA `f9275305…`, 12 lines; copy under `captured/`). See
`stage2-cabal-syntax-diagnostic.md`.

| Line | Content |
|------|---------|
| 2 | `OptPOutStableError` |
| 4 | `OptPCaptureExc v1 err=other msg=shadow relative path escapes cwd` |
| 10 | `OptPShadowRelTrace v1 site=approved_shadow_relative_optp gate=rel_has_store_hash source_dirs_n=1 branch=-` |

Capture-on log differs from capture-off 104000Z (`9bf3ccec…`, 4 lines, no shadow-rel trace).

## Supervision (FACT)

- supervise exit **1**, nix exit **1**, `stop=None`
- Post-exit: no capture processes

## Recipe hygiene (FACT)

Live recipe restored from `prev_*`. Helper `594d9b63…` retained. Semantic path
unwired. No `--rebuild`. No retry started.

## Contrast with 043100Z (FACT)

043100Z: wall timeout at 14400s during stage1 unix configure under host
starvation. 044400Z: natural failure at 2310s during stage2 host Cabal-syntax
build after improved preflight — different failure class.

## Unknowns

- Which specific `-optP` path triggered `shadow relative path escapes cwd`
- Whether GHC compile after log line 12 emitted further errors (log ends at line 12)
