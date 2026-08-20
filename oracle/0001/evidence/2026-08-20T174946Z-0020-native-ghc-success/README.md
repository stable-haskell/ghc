<!-- SPDX-License-Identifier: Apache-2.0 -->
# Offline native GHC 9.14 success (P-GHCBOOT-GITENV)

Goal 0020 stays **active** until isolated provenance review. Goal 0001
stays **blocked**. `oracle/expected/0001/` is absent.

At HEAD `47d2a23`, one supervised `nix build .#native-ghc --offline`
completed. Cabal-6666 did not recur. `ghc-boot-9.14` Completed.
`ghc --info` `Project Git commit id` remains `GIT_COMMIT_ID`.

Artifact bind: `artifacts/native-ghc/manifest.json`.
