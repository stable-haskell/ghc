<!-- SPDX-License-Identifier: Apache-2.0 -->
# Package ordering — 940000Z realization (FACT)

Incomplete out: `xcgj3blfvrmkwcqg4ra07ls7l45ihh1c-ghc-jvm-native-oracle-9.14`
NEW-drv: `l9f70nwqdcajnfwdfaxx49nl952pnkx5-ghc-jvm-native-oracle-9.14.drv`
Wall: ~809s; nix exit 1.

## Stage1 (completed)

| Order | Package | Phase | Result |
|-------|---------|-------|--------|
| early | libffi-clib-3.5.2 | host | **Completed** |
| … | Cabal-syntax-3.17.0.0 | host | **140/140** (`9f9f1e37…`) |
| … | Cabal-syntax-3.17.0.0 | build | **140/140** (`3069cfae…`) |

## Stage2 (abort)

| Order | Package | Phase | Result |
|-------|---------|-------|--------|
| 1 | rts (static target) | configure/build | in progress |
| 2 | libffi-clib-3.5.2 | **host** | `OptPOutStableError`; exit 2 (`dc57ef77…`) |
| — | Cabal-syntax-3.17.0.0 | host | **Not reached** |
| — | Cabal-syntax-3.17.0.0 | build | **Not reached** |

## Falsifier status

930000Z / 940000Z H2010 combined semantic falsifier on **stage2 host
Cabal-syntax**: **explicitly unevaluated** in 940000Z. Capture slice targets
libffi-clib only; must not claim Cabal-syntax pass/fail from this ordering.
