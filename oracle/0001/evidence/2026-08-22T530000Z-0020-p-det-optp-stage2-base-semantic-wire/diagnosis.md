<!-- SPDX-License-Identifier: Apache-2.0 -->
# Base semantic wire first realization (530000Z)

Supervised NEW-drv `.#native-ghc --offline` after wire (`6335613` helper
`8c4fb4f1…`; flake fix `08baff5`).

## FACT

| Item | Value |
|------|--------|
| drv | `i9337bf41a24gphh3vm02vwxgx468i24-ghc-jvm-native-oracle-9.14.drv` |
| incomplete out | `pgcg3a3nq9m014f8zzy1cia5xln75ipl-ghc-jvm-native-oracle-9.14` |
| exit | 1 (builder 2) |
| wall | ~1365s |
| capture env | off |

## Package progression (pgcg3a3n stage2 logs)

| Package | Result | vs fn83yaj (pre-wire) |
|---------|--------|------------------------|
| hp2ps-0.1 | **Completed** | same (MAKE wire holds) |
| unlit-0.1 | **Completed** | same |
| base-4.22.0.0 | **Partial** — 241/241 modules compiled; **Installing** → bare `OptPOutStableError` | was **Configuring** failure (`missing-source` capture) |

## INFERENCE

Library `--make` cwd-only probe fixes the **configure-time** `missing-source`
class (500000Z capture). Failure moved to **install/final step** with capture
off — argv shape for that invocation is **unknown**; requires fresh capture
proposal if needed (not authorized in this slice).

## Falsifier status

510000Z hypothesis falsifier ("still fails at same site") is **not met** for
configure; **met** for overall base package failure (still `OptPOutStableError`).

Preserve `pgcg3a3n`, `fn83yaj`, `0c76rq9`, prior incomplete outs.
