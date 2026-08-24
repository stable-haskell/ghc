<!-- SPDX-License-Identifier: Apache-2.0 -->
# 090500Z standing-auth wire 3 — diagnosis

Third production attempt under AGENTS.md item 14 after 092800Z include-dash fix.

| Field | Value |
|-------|--------|
| Parent | `f734d36` |
| Helper | `11071dc8…` |
| Drv | `s9l5dffn5yf20zl7xjqxbvqcjrvzzkjf-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `vylqy83kd4rdb7sjvczdbdakmbdxffja-ghc-jvm-native-oracle-9.14` |
| Exit | **1**, wall **2066.0s**, `stop=None` |

## Progress vs 082400Z

| Check | 082400Z | 090500Z |
|-------|---------|---------|
| `…/-isrc` | failed | **absent** (092800Z fix verified) |
| package-env `…/=-` | absent | **absent** |
| Failure | `-isrc` | **`-ghcversion-file=/abs` join** |

## Failure (FACT)

```
ghc: ghcversion.h not found in: …/Cabal-syntax/=/nix/…/source/rts/include/ghcversion.h
```

4-line Cabal-syntax log. **No** OptP traces. H2010 ord=1 **unevaluated**.

See `2026-08-24T094800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-ghcversion-file-equals-abs`.
