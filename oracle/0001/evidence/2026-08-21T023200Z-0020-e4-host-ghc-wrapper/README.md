<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 host-GHC wrap investigation (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe is unchanged.
Failed drvs `7kfih24k` and `wbjzpip6` are preserved.

Read-only investigation of a Cabal-supported way to apply
`-fobject-determinism` only to host units compiled by `--with-compiler`
GHC 9.14, never to build units compiled by `--with-build-compiler`
GHC 9.8.4.

**Proposal:** `proposal.md` (`P-DET-HOST-GHC-WRAP`). Not wired into
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`.
Do not start E5. Do not run a compiler build from this slice.
