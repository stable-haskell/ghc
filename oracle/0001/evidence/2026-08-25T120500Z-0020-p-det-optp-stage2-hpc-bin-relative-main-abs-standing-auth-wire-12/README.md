<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth semantic wire 12 (120500Z) — valid supervision, gate unevaluated

**Supervision valid.** Foreground Cursor-managed launch; heartbeats through
`done exit=1`. Script-written `launch-verification.json` audits `ok` in
complete mode. Helper `a8dcd96f…` (103500Z). Semantic `.#native-ghc` only.

**Build failed** at stage2 `host:libffi-clib` (`ar` missing `prep_cif.o`) after
Cabal-syntax completed. **hpc-bin / 103500Z not reached** — relative main-is
fix remains unevaluated in production.

See `diagnosis.md`, `measurements.json`.
