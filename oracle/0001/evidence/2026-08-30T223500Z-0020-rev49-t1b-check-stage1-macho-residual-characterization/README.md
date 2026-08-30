<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1b --check stage1 Mach-O residual characterization (223500Z)

Baseline `w83jjgvy…` vs check scratch `rrg5ni7q…` after T1b Paths sticky closed.

## Facts
- stage1 `.o` differ: 1995; `.a`: 18; binish: 13
- Sampled `.o` (35): **0** UUID/codesig-only; 33 payload/codegen; 2 size_differs
- No scratch-hash embeds in sampled `.o`; store-path sets equal where present
- `.a` do **not** equalize after zeroing ar dates; member payloads differ
- Linked `bin/ghc` / stage1 `ghc` remain unequal after UUID+codesig mask (not UUID-only)

## Hypothesis (not a fix decision)
`stage1_object_payload_or_codegen_nondet_beyond_uuid` — cascades to stage2 ABI/iface with equal src+opt.

AC6 false. Option A / T1b untouched. No heavy build.
