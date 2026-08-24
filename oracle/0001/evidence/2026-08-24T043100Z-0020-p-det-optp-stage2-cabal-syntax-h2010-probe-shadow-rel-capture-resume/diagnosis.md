<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture resume — wall timeout under host starvation (043100Z)

## Verdict (FACT + INFERENCE)

Supervised capture resume **aborted** by configured **wall cap** (14400.4s)
before stage2-host Cabal-syntax. H2010 ord=1 falsifier **unevaluated**.
Supervisor with **no_output=3600s** (OD-H2010-CAP) did **not** fire; logs kept
growing until wall. Child **46851** reaped; **no capture orphans**.

**Post-run finding:** treat this wall as **host-starvation contaminated**, not
as proof that native GHC intrinsically needs four hours. See
`host-starvation.md`.

## Authorization (FACT)

Operator authorized OD-246-TAG and OD-H2010-CAP. Annotated `review-246` on
`489eece`. Capture AUTHORIZED with no_output=3600s, wall=14400s.

## Timeline (FACT)

| Event | UTC |
|-------|-----|
| Supervise start (python 46808; nix 46851) | 2026-08-23T23:33:49Z |
| Wall stop `timeout` | 2026-08-24T03:33:53Z |
| Wall | 14400.4s (exactly at wall cap) |
| Log bytes at stop | 57097 |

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

## Host starvation (FACT — operator process evidence)

- Cabal PID **20364** waited ~2h31m on two unix-2.8.8.0 configure processes
  (host/build), each blocked in clang conftest probes.
- Host load ≈167, ≈125 runnable, 0% idle.
- ≥86 unrelated `zw3rk/vnc` CPU-burner command processes; multiple orphaned
  ≈22.5h sessions each launching 28 infinite while-loop burners.
- Those unrelated burners were **not** killed (no operator kill authorization).

## Supervision (FACT)

- `stop_reason=timeout`, supervise exit **124**, nix exit **1**
- Post-exit: nix child 46851 gone; no capture processes remain

## Recipe hygiene (FACT)

Live `flake.nix` / `nix/native-ghc.nix` restored from `prev_*`. Helper
`594d9b63…` retained. Semantic path unwired. No retry started.

## Contrast with 110000Z (FACT)

110000Z: no-output at 1200s during unix **build**. 043100Z: wall at 14400s
during unix **configure**; 3600s no-output unused because stderr kept
advancing under contention.

## Unknowns

- Idle-host wall required to reach Cabal-syntax / ord=1
- Fraction of 14400s lost to burner contention vs configure work
