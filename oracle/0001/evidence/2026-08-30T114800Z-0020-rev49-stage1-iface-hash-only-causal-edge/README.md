<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage1 interface_hash_only causal-edge map (114800Z)

Parent: `2026-08-30T114500Z-0020-rev49-cabal-placeholder-same-drv-residual-characterization`.

Baseline out `jnl0d7i6…` vs preserved check copy `0jjr0d6j…` (no heavy rebuild).

## Verified first causal edge

Tool `Paths_*.hi` (`abi_or_src_changed`, realization `$out` embedded) → consumers in the
`interface_hash_only` set via unequal `import -/ Paths_*` usage hashes:

- `Paths_happy_lib` → `Happy.Backend.{GLR,LALR}.ProduceCode.hi` (6 mirrors)
- `Paths_alex` / `Paths_happy` / `Paths_hsc2hs` → tool `Main.hi` (6 mirrors)

**Non-goal:** do not re-placeholder alex/happy/hsc2hs Paths (datadir breakage).

## Dependency map (40)

| Bucket | Count | Class |
|--------|------:|-------|
| Paths_*-seeded propagation | 12 | `propagated_from_paths_usage_hash` |
| Intra iface-hash propagation | 4 | `Asm` / `StgToCmm.Layout` ← `Heap.Layout` |
| Opaque true roots | 24 | Platform/*, `Heap.Layout`, `TagCheck` |

## Opaque true roots

Direct resolved ghc `.hi` imports are byte-equal. Earliest differing dumped field is
`interface hash` (other header hashes + addDependentFile content hashes match).
No minimal fix proposed from this symptom alone.

## Status

AC6 false. No push. No heavy build.
