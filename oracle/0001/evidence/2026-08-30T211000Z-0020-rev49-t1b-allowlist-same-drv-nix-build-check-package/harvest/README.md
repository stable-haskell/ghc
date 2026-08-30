<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1b same-drv --check FAIL harvest (211000Z)

- exit 1 wall ~2376s; baseline `w83jjgvy…` vs check `rrg5ni7q…` (scratch MATCH; nix-invalid).
- Mirror: `.cache/preserved-check-rrg5ni7q/`.
- Census: 8613 md5 / 5682 .hi differ; **all Paths_*.hi equal** (T1+T1b closed); **all stage1 .hi equal**.
- Residual: stage1 `.o`/`.a` (~2013) + Mach-O UUID on `bin/ghc`; stage2 NoRegs/ComponentsGraph = ABI/iface propagation (src+opt equal).
- AC6 false. No Option A/T1b broaden. Independent residual review before fix/retry.
