<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture resume — wall timeout (043100Z)

## Verdict (FACT)

Supervised capture resume **aborted** by configured **wall cap** (14400s)
before stage2-host Cabal-syntax. H2010 ord=1 falsifier **unevaluated**.
Supervisor with **no_output=3600s** (OD-H2010-CAP) did **not** fire; logs kept
growing until wall. Child reaped; **no orphans**.

## Authorization (FACT)

Operator authorized OD-246-TAG and OD-H2010-CAP. Annotated `review-246` on
`489eece`. Capture AUTHORIZED with no_output=3600s, wall=14400s.

## Timeline (FACT)

| Event | UTC |
|-------|-----|
| Supervise start (python 46808; nix 46851) | 2026-08-23T23:33:49Z |
| Wall stop `timeout` | 2026-08-24T03:33:53Z |
| Wall | 14400.4s (exactly at wall cap) |

Configured: `no_output=3600s`, `wall=14400s`, `max_nproc=24`, offline,
`--max-jobs 1 --cores 4`. No `--rebuild`.

## Build path reached (FACT)

- Capture drv: `3pjx2lcdpwpf3w6b2hhzyix2jq6hwnjm-ghc-jvm-native-oracle-9.14.drv`
  (resumed; same as 107000Z/110000Z)
- Incomplete outs preserved: `fs0w5p55…`, `pxnbg7z82…`
- Cabal-syntax listed in plan; **not compiled**
- Last log: stage1 `unix` configure (SIGXFSZ / SIG_BLOCK checks)
- Never reached `Building unix-2.8.8.0` within this wall window
- `h2010_stage2_host_cabal_syntax_reached`: false
- `h2010_falsifier_evaluated`: false

## Supervision (FACT)

- `stop_reason=timeout`, supervise exit **124**, nix exit **1**
- Log bytes at stop: 57097 (stderr); stdout empty
- Heartbeats show continuous log growth near end → no-output cap not triggered
- Post-exit: no capture processes

## Recipe hygiene (FACT)

Live `flake.nix` / `nix/native-ghc.nix` restored from `prev_*`. Helper
`594d9b63…` retained. Semantic path unwired.

## Contrast with 110000Z (FACT)

110000Z: no-output at 1200s during unix **build**. 043100Z: wall at 14400s
during unix **configure**; 3600s no-output budget unused because stderr kept
advancing.

## Unknowns

- Whether wall >14400s would reach Cabal-syntax on this resume path
- Whether incomplete out resume progressed past 110000Z plateau (configure vs build)
