<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 stage1 ComponentsGraph flags-member step (110000Z)

Read-only. One representative stage1 `ComponentsGraph.hi` (vbraz0ir vs 9v0a56s)
plus preserved setup-config / LBI render. No census, no nix-build, no code change.

## FACTS

- `.hi` differs only in **flag hash** (`b43d8aa3…` vs `13aa0237…`); abi/src/iface equal; show-iface body equal after hash-line strip.
- Existing `RenderLbiArgv`: host and build LBI library argv **byte-identical**; `-I` / `-optP` / `-outputdir`/`-stubdir` equal; both sides embed `vbraz0ir…` (0× `9v0a56s…`).
- setup-config unique strings: sandbox `-optc-ffile-prefix-map` and `-ghcversion-file` only — **not** `fingerprintDynFlags` cpp members (9.8.4 Flags.hs).
- No live ComponentsGraph ghc argv / `ghc*.rsp` preserved.

## Bounded result

**`evidence_gap_live_stage1_componentsgraph_argv`** — exact differing `fingerprintDynFlags` member **not verified**.

`fix_permitted` / code change: false. AC6: false.
