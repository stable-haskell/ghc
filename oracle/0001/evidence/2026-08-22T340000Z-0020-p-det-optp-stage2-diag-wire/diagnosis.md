<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-DIAG wrap-probe diagnosis

Isolated live-helper probes after STAGE2-DIAG wire
(`nix/optp_out_stable.py` SHA-256 `ed99618f…`,
`ARGV_SHAPE_ON_ERROR=True`). No `nix build .#native-ghc`. No
`--rebuild`. OUT not mutated.

## Paths

| Role | Path |
|------|------|
| OUT | `/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14` |
| REAL_GHC | `$OUT/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc` (Mach-O stage1 host; not e4 wrap) |
| HELPER | `nix/optp_out_stable.py` (live, shape=True) |
| Captures | `captured/*.stderr.txt` |

## FACT: recovered `err=` codes

| Probe | rc | banner | shape | err= |
|-------|----|--------|-------|------|
| `-optP-include -optP$OUT/.../hp2ps/.../cabal_macros.h` (no source) | 2 | yes | yes | **`no-primary-source`** |
| `-optP-include -optP$OUT/.../unlit/.../cabal_macros.h` (no source) | 2 | yes | yes | **`no-primary-source`** |
| `-optP-include -optP$OUT/cabal_macros.h` (missing root macros) | 2 | yes | yes | `other` |
| `-c tiny.c` + hp2ps macros | 0 | no | no | (transform+compile succeeded) |
| `-c unlit.c` / `-c Main.c` + macros | 1 | no | no | (real GHC compile error; no OptP fail-closed) |
| `--numeric-version` / `--print-libdir` / `--abi-hash` | 0 | no | no | passthrough |
| mixed `--numeric-version`/`--abi-hash` + optP macros | 0 | no | no | query passthrough |
| mixed `--info` + optP macros | 2 | yes | yes | **`no-primary-source`** |

Trusted Cabal-configure-class fail-closed shape for no-source + `$out`
`-optP` macros:

```
OptPArgvShape v1 modes=none leftover=0 rsp=0 n=2 err=no-primary-source : -optP-include -optP<macros>
```

## INFERENCE

Stage2 hp2ps/unlit Cabal-7125 bare `OptPOutStableError` with
`ARGV_SHAPE_ON_ERROR=False` is consistent with the same no-source /
macros-only configure probe subclass (`err=no-primary-source`). Shape
wire is diagnostic-only; transform still raises. Not a semantic fix.

## MUST / next

- Set `ARGV_SHAPE_ON_ERROR=False` in a dedicated commit **before** AC6.
- Any semantic fix for `err=no-primary-source` requires a **separate MAY**.
- No full native-ghc rebuild required for this diagnostic step.
- E6/E7 forbidden. Goal 0020 incomplete. AC6 empty.
