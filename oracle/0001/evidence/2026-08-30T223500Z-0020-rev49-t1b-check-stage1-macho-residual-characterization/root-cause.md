<!-- SPDX-License-Identifier: Apache-2.0 -->
# Root cause notes — stage1 Mach-O residual

## Facts
- T1b same-drv `--check` exit 1; outs `w83jjgvy` vs `rrg5ni7q`.
- All `Paths_*.hi` equal; all stage1 `.hi` equal.
- Sampled stage1 `.o` differ outside LC_UUID/LC_CODE_SIGNATURE after masking.
- No sampled `.o` embeds check scratch hash `rrg5ni7q…`.
- Zeroing BSD `ar` date fields does not equalize differing `.a`.
- stage2 NoRegs/ComponentsGraph: src+opt equal, ABI+iface differ (propagation).

## Hypotheses (not decisions)
- Local NCG unique labels / reloc-table ordering nondeterminism in stage1 objects.
- Cascade: differing stage1 compiler objects → differing stage1 linked `ghc` → stage2 ABI.

## Non-goals / rejected as residual root
- UUID/codesig-only (wire-19: not AC6-sufficient; and stage1 `.o` are not UUID-only).
- Embedded scratch/build store-path sticky in Objects (not observed in sample).
- ar metadata-only.
- Broadening Option A / T1 / T1b Paths allowlist.
