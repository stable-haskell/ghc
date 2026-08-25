<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire 9 (090600Z)

Ninth attempt. Valid supervision. Helper `ef2a80fb…` (085500Z).

Prior evidence: `2026-08-25T085500Z-…-abi-hash-install-shadow`. Parent commit `1089d62`.

## Outcome (FACT)

- Exit **1**, wall **1613.7s**, launch verified
- **085500Z held:** Cabal-syntax 140/140 compile+install
- **New failure:** host `hpc-bin-0.69` GHC-49196 `Can't find app/Main.hs`
- Fix: `2026-08-25T101500Z-…-hpc-bin-app-include-attached` (`2ac2acc0…`)

See `diagnosis.md`, `measurements.json`, captured Cabal-syntax and hpc-bin logs.
