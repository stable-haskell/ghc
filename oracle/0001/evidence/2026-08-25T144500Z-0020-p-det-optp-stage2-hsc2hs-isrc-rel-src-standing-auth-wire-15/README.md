<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth semantic wire 15 (144500Z) — Revision 38 production-falsified

Valid-supervised wire 15 under helper `dad2c192…` (Revision 38 / parent
`0be3306`). Exit 1. Same falsifier: `host:hsc2hs` configure GHC-82272.

| Field | Value |
|-------|--------|
| Incomplete out | `794y7zb9ichcbkn6q39kadzp8m2p5sm6-ghc-jvm-native-oracle-9.14` |
| Wall | 2756.0s |
| Supervision | Valid (`launch-verification.json` ok; heartbeats; `done exit=1`) |
| libffi-clib / hpc-bin | Completed |
| hsc2hs | GHC-82272 (same error class as wires 13–14) |

**Hold:** two consecutive production falsifications (Rev 37 wire 14, Rev 38
wire 15) on the same `host:hsc2hs` GHC-82272 class. No Revision 39 helper edit
and no wire 16 until a fresh read-only adversarial review reports.

Post-run interface map + fact classes:
`../2026-08-25T155200Z-0020-p-det-optp-stage2-hsc2hs-rev38-wire-15-post/`.
