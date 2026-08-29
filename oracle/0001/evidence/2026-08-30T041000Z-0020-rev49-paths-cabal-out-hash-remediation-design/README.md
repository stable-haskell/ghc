<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 Paths_* $out remediation design (041000Z)

Design-only. Causal class:
`stage1_paths_cabal_out_store_hash_self_reference` (040000Z ACCEPT).

## Options
- **A** placeholder/stable Paths_* generation (no nix `$out` in compile inputs)
- **B** fixed reference out for Paths_* under first build and `--check`
- **C** post-hoc .hi rewrite — not recommended

No build. No recipe edit. No fix authorization in this slice. No push.
