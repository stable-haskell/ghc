<!-- SPDX-License-Identifier: Apache-2.0 -->
# 102900Z standing-auth wire 6 — diagnosis

Sixth attempt under AGENTS.md item 14. Valid foreground supervision
(`launch-verification.json`: nix PPID == supervisor, heartbeats).

| Field | Value |
|-------|--------|
| Parent | `e6cf510` (101500Z `-isrc`→`src` on `eb6de3c`) |
| Helper | `0c23b738…` |
| Drv | `vdqc60gz…-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `yada0jx…-ghc-jvm-native-oracle-9.14` |
| Exit | **1**, wall **1857.5s**, supervised footer present |
| Supervisor | **65622** parent of nix **65623** throughout |

## Progress vs 100800Z

| Check | 100800Z | 102900Z |
|-------|---------|---------|
| GHC-82272 (420-line) | failed | **absent** (101500Z fix verified) |
| ghcversion `…/=/` | absent | **absent** |
| package-env `…/=-` | absent | **absent** |
| Failure | configure modules | **4-line** `src is not a module` |

## Failure (FACT)

4-line stage2-host Cabal-syntax log: GHC target
`…/Cabal-syntax/src` is not a module name or a source file during configure.
**No** OptP traces. H2010 ord=1 **unevaluated**.

## Verified mechanism (103000Z offline)

101500Z fixed separate `-i -isrc` but attached `-isrc`/`-i-isrc` still
emitted a single `-i/abs/…/src` token; configure treats that path as a
module target. Emit separate `-i` + absolutized `src` instead.

See `2026-08-24T103000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-isrc-separate`.
