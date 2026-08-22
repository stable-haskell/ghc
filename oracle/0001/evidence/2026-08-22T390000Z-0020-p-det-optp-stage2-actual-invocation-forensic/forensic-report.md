<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-ACTUAL-INVOCATION — forensic (read-only)

Bounded forensic slice on incomplete out `m75zq7di` after rev 9 first
realization failure. No live edit. No nix build. No `--rebuild`.

## FACT

| Item | Value |
|------|--------|
| Incomplete out | `/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14` |
| Helper in out | rev 9 `857208aa…` |
| hp2ps package log | bare `OptPOutStableError` during Configuring |
| Aggregated nix log | OptP strings = 0 |
| setup-config strings | no `-optP-include` / `-optP` literals (binary Cabal config) |
| cache/config | records wrapped `e4-host-ghc/bin/ghc` |

## Offline replay (`replay/offline_transform_results.json`)

| Case | probe | result |
|------|-------|--------|
| store optP-only (read-only cwd) | true | `source dir is not writable` |
| writable optP-only | true | **transform_ok** |
| writable + `-package-db` / `-outputdir` / `-ghcversion-file` / `-this-unit-id` / `-stub` | **false** | `no-primary-source` |
| writable `-optP`+macros + include pair | true | transform_ok |

**INFERENCE:** Actual Cabal configure almost certainly passes **non-optP**
tokens alongside `$out` macros. rev 9 `is_configure_optp_only_probe` does not
apply → fail-closed `no-primary-source` → bare banner (shape off).

**INFERENCE:** Synthetic wrap-probe (`modes=none n=2 err=no-primary-source`)
is **not** the actual invocation shape.

**UNKNOWN (exact argv):** Cannot recover token-accurate configure argv from
read-only `setup-config`/package logs alone; hp2ps source absent from incomplete
out (no safe Cabal re-configure replay).

## Falsified

- STAGE2-CONFIGURE rev 9 matched actual configure invocation (**NO**)
- Synthetic 2-token wrap-probe as semantic basis (**NO**)

## Captured artifacts

Under `captured/m75zq7di/`: package logs, `setup-config`, `cache/config`,
`cabal_macros.h`, wrapped `ghc` script, helper copy.

## Next (proposal, not wired)

`proposal.md` — **P-DET-OPTP-STAGE2-ACTUAL-CAPTURE**: env
`GHC_JVM_OPTP_CAPTURE=1` gated `OptPArgvCapture v1` on OptPOutStableError only;
requires isolated MAY before live wire; one supervised capture build permitted
after MAY (not `--rebuild` of zw70mjmv until capture succeeds and separate
semantic MAY).

Preserve `m75zq7di`, `izarymsg`, DX1. No E6/E7. No Goal completion.
