<!-- SPDX-License-Identifier: Apache-2.0 -->
# L1 same-drv `nix-build --check` (151800Z) — FAIL

**exit=1** wall 2127.2s. Drv `crac99dk…`; baseline `0rrzas9h…` preserved;
alternate `hnaca7la…` preserved. Nix: output differs. **AC6 false**.

## L1 result
Stage1 host `.hi` equal (incl. `NoRegs`); both outs `harvest_l1_usagefile`
`validation_ok`. Prior UsageFile/opaque iface_hash class **closed**.

## Residual
Smallest remaining root class: **stage1 tool Paths_*** (alex/happy/hsc2hs)
sticky `src_hash` vs final `.hs` (both `.hs` embed baseline `$out`). Stage2
Platform diffs are import-usage **propagation** (src_hash equal). Do not alter
L1; do not broaden Option A without review. No push.
