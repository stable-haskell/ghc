<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-placeholder same-drv residual characterization (114500Z)

After 104500Z `nix-build --check` nondeterminism (jnl0d7i6 vs 0jjr0d6j):

- Check candidate preserved under `.cache/forensics/rev49-104500Z/` (store path invalid).
- **Cabal placeholder invariant holds** on both outs.
- **Paths_Cabal.hi byte-identical** (0 in stage1 changed set).
- Smallest verified residual class: **`stage1_interface_hash_only`** (40/55 stage1 changed),
  with remaining Paths_* drift only in alex/happy/hsc2hs (intentional real $out).
- AC6 false. No heavy rebuild launched.
