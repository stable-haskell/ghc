<!-- SPDX-License-Identifier: Apache-2.0 -->
# 124800Z wire 13 — valid supervision; new gate host:hsc2hs

| Field | Value |
|-------|--------|
| Parent | `ee91e9f` (123900Z) |
| Helper | `14c75b4d…` |
| Drv | `8vpbr9daryzz29icjiifgf1ysddi6q63-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `w1z4x3mwmdygqn28qxfgwyyj1rxby0sd-ghc-jvm-native-oracle-9.14` |
| Wall | 1568.5s |
| Exit | 1 |

## Supervision (FACT) — valid

Foreground launch; heartbeats through 1560s; `done exit=1` footer; complete-mode
launch-verification audit `ok`.

## Outcomes (FACT)

| Gate | Wire 12 | Wire 13 |
|------|---------|---------|
| libffi-clib | `ar` missing `build/src/prep_cif.o` | **Completed**; `prep_cif.o` in `build/src/` |
| hpc-bin | not reached | **Completed** |
| hsc2hs | not reached | **Failed** — `GHC-82272` module not found locally |

123900Z and 103500Z are **production-evaluated** on this wire. Next falsifier:
`host:hsc2hs-0.68.10` (`CrossCodegen`, `DirectCodegen`, `Flags`, …).
