<!-- SPDX-License-Identifier: Apache-2.0 -->
# 082400Z standing-auth wire 2 — diagnosis

Second production attempt under AGENTS.md item 14 after 081200Z package-env fix.
No `--rebuild`. Diagnosis from preserved logs only.

## Preserved production facts

| Field | Value |
|-------|--------|
| Parent commit | `6660e1c` |
| Helper wired | `b8c58f6f…` |
| NEW drv | `98ayw5plzxpaiz0zm5dhpns4xghbpqlg-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `dg6z8sa98jb32di7vpyms1fdwf3d75gl-ghc-jvm-native-oracle-9.14` |
| Supervise | python **85252** → nix **85253** |
| Exit | **1**, `stop=None`, wall **1664.7s**, log **232645** bytes |

## Progress vs 073400Z (FACT)

| Check | 073400Z | 082400Z |
|-------|---------|---------|
| package-env `…/=-` | **Failed** | **Absent** (081200Z fix verified) |
| stage2-host Cabal-syntax reached | yes | yes |
| Failure class | package-env | **include `-isrc` join** |

## Failure (FACT)

GHC during stage2-host Cabal-syntax configure:

```
target '/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax/-isrc' is not a module name or a source file
```

Preserved Cabal-syntax log: **4 lines**. **No** `OptPOutStableError`, **No**
`OptPShadowRelTrace` ord=1. H2010 falsifier **unevaluated**.

## Verified mechanism (092800Z offline)

Base `b8c58f6f…` `absolutize_non_optp_path_args` with separate `-i` `-isrc`
joins `-isrc` to exec_cwd → `{cwd}/-isrc`, matching the production path suffix.
Attached `-isrc` (remainder `src`) still correctly absolutizes to `{cwd}/src`.

Recipe restored from `prev_*`. No capture orphans.
