<!-- SPDX-License-Identifier: Apache-2.0 -->
# 100800Z standing-auth wire 5 — diagnosis

First **valid supervised** attempt (foreground Cursor task; launch verified).

| Field | Value |
|-------|--------|
| Parent | `eb6de3c` (094800Z fix on `f6c1cff`) |
| Helper | `77d5aae8…` |
| Drv | `k8js30km9ndvqkba9sxlrqrriz24cy2h-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `9nf1byvgr7y0n33j4ypd0gaj2p0f1al1-ghc-jvm-native-oracle-9.14` |
| Exit | **1**, wall **2082.0s**, supervised footer present |
| Supervisor | **70176** parent of nix **70178** throughout |

## Progress vs 090500Z

| Check | 090500Z | 100800Z |
|-------|---------|---------|
| ghcversion `…/=/` | failed | **absent** (094800Z fix verified) |
| package-env `…/=-` | absent | **absent** |
| `-isrc is not a module` (4-line) | n/a | **absent** |
| Failure | ghcversion-file | **GHC-82272 configure** |

## Failure (FACT)

420-line stage2-host Cabal-syntax log: `[GHC-82272] module 'Distribution.*' cannot be found locally` during configure. **No** OptP traces. H2010 ord=1 **unevaluated**.

## Verified mechanism (101500Z offline)

092800Z preserved literal `-isrc` as an include path; under exec_cwd shadow GHC sees no `src` tree. `-isrc` is `-i`+`src` shorthand and must absolutize to `{cwd}/src`.

See `2026-08-24T101500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-isrc-shorthand`.
