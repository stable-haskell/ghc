<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth semantic wire 17 (174600Z) — Revision 40 bare `-i` reset

Production falsifier for Revision 40 (`88f79035…`): bare `-i` is GHC
import-path reset; attached `-isrc/` absolutizes. Not diagnostic-only.

| Field | Value |
|-------|--------|
| Parent evidence | `2026-08-25T174500Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset` |
| Wire 16 out (prior) | `vf3s0kqn…` |
| Profile | stable-ghc-9.14 / `.#native-ghc` |
| Network | offline |
| Jobs / cores | 1 / 4 |
| Wall / no-output | 14400s / 3600s |
| `--rebuild` | forbidden |
| Label | **semantic** (not diagnostic) |

`AUTHORIZED` is local only (not committed). `launch-verification.json` from
`scripts/verify_supervisor_launch.py`.
