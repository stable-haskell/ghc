<!-- SPDX-License-Identifier: Apache-2.0 -->
# Option A sibling-install standing-auth validation (053000Z)

One Rule-14 supervised `nix build .#native-ghc` of drv `cwd3zgsb…`.

**Outcome:** build **exit=0** (out `njahz9aa…`, wall 2421s). Sibling module present in
e4 farms. Harvest **negative**: 0× `eeee…` in Paths_*.hs/.hi/.o — Cabal `--make`
passes bare `Paths_*` module names; argv `.hs` collector never fired. See
`conclusion.json`. Same-drv `--check` **not** prepared. AC6 false. No push.
