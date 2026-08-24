<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 preflight capture retry — stage2 Cabal-syntax build failure (044400Z)

## Verdict (FACT)

Supervised capture retry **failed** with nix exit **1** after wall **2310.4s**
(~38.5m). Not wall/no-output cap. H2010 ord=1 falsifier **unevaluated** (no
`OptPShadowRelTrace` site/gate). Child reaped; no capture orphans.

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
- **stage2-host** Cabal-syntax H2010 capture path: **not reached**
- `h2010_stage2_host_cabal_syntax_reached`: false
- `h2010_falsifier_evaluated`: false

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

- Root cause of stage2 `host:Cabal-syntax` exit 2 (not diagnosed in this slice)
- Whether stage2-host H2010 ord=1 would name gate if stage2 completed
