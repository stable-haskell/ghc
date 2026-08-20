<!-- SPDX-License-Identifier: Apache-2.0 -->
# CI job 85750584380 solver-input matrix (research)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
No Nix/flake/Makefile edit. No fetch. No compiler build.
The stage1 `hpc-0.7.0.2` packages: injection is **preserved**.

| Item | Value |
|---|---|
| CI job | 85750584380 / head `2c2ebfa8` |
| Stage1 index downloads | hpc-0.7.0.2, happy-lib-2.1.7, happy-2.1.7, alex-3.5.4.0 |
| Stage2 index | none (`active-repositories: :none`) |
| Stage2 tool URLs | alex-3.5.2.0, happy-2.1.5, happy-lib-2.1.5 |
| cabal-317 alex | nixpkgs **3.5.4.2** (P-ALEX-TOOL), not a GHC stage |
| Proposal | **P-STAGE1-INDEX-UNITS** (not executed) |

Hashes for 2.1.7 / 3.5.4.0 come from the local host-bootstrap cabal
cache. The hpc tarball in that cache matched the flake hash
`f081380becd2836416eaa7cca507a124e1207bb2f825427ddf9151ca8f76b69d`.
They are **not** yet Nix fixed-outputs. The next write must prefetch
and require those hashes.

The full CI job log (831726 bytes, sha256 `8954aaaa…`) is still not in
tree (F20-HPC-3). This record uses the local 12596-byte stage1 plan
cache and a stage2/index slice.
