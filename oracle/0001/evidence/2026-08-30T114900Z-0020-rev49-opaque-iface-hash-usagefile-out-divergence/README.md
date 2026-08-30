<!-- SPDX-License-Identifier: Apache-2.0 -->
# Opaque iface-hash vs UsageFile `$out` divergence (114900Z)

Parent: `2026-08-30T114800Z-0020-rev49-stage1-iface-hash-only-causal-edge`.

No heavy rebuild. No Option A broadening. One-off GHC 9.8.4 readers only (not a framework).

## Proven edge

For the smallest opaque root `GHC.Platform.NoRegs.hi` (and all 12 cabal-store opaque
roots):

| Claim | Label |
|-------|-------|
| On-disk usages/deps/src/mod/hpc equal; baseline iface_hash consistent with 9.8.4 formula | FACT |
| Check stored `mi_iface_hash` ≠ recompute from its payload | FACT |
| Recompute after substituting baseline→check `$out` hash inside `UsageFile` paths = check stored hash | FACT |
| Written UsageFile paths still embed baseline `$out` (`jnl0d7i6…`), not check (`0jjr0d6j…`) | FACT |
| Hash-time vs write-time `$out` path divergence | INFERENCE |
| Exact nix/`--check`/GHC rewrite locus | HYPOTHESIS |

## Writer

Stage1 `.hi` written by **bootstrap GHC 9.8.4**:

`iface_hash = fingerprint(mod_hash, src_hash, module_anns, usages, deps, hpc)`

Pinned `stable-ghc-9.14` `addFingerprints` formula differs and does not apply to these artifacts.

## Status

AC6 false. No fix proposed. Independent review required before any minimal fix / Rule-14.
No push.
