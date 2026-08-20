<!-- SPDX-License-Identifier: Apache-2.0 -->
# F13 native GHC binary provenance (blocker)

This directory is evidence. It is not an oracle and not a trusted
capture. Goal 0001 stays `ready`.

## Question

Can we bind the exact file
`.cache/ghc-native/src/_build/dist/bin/ghc` to pinned
`github:stable-haskell/ghc` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd` with a reproducible hash
chain?

## Facts

1. `flake.lock` `nodes.ghc-src.locked` is GitHub
   `stable-haskell/ghc` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`
   with `narHash` `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`.
2. `sources/manifest.json` `ghc-src` records the same origin, rev, and
   narHash. File SHA-256
   `199551855c1383aef0db67cbaee991e40588a879a9ad8149e3f1d1a2416bac85`.
   That file is unchanged since Goal 0000 completion commit `244aa76`.
3. `nix develop` sets `GHC_JVM_SRC` to
   `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`.
   `nix hash path` of that store path equals the flake `narHash`.
4. The local bootstrap tree `.cache/ghc-native/src`, excluding `_build`
   and `*.bak`, contains every store file. The only content changes are
   the four `cabal.project.stage*` files, each rewriting
   `tag: stable-haskell/master` to
   `tag: 01d053ac98e93b24f2f93234f0dbf185c63f1a88` as
   `scripts/build_native_ghc.sh` documents. Extra files are generated
   configure/cabal/autom4te outputs.
5. The binary exists. SHA-256
   `f7e764dcba6aa2893c11fa71087bbba4dd83001edeb31abec4bd320f8af4641d`
   (170970224 bytes, Mach-O arm64).
6. `ghc --info` `Project Git commit id` is the literal placeholder
   `GIT_COMMIT_ID`. `strings` of the binary contains `GIT_COMMIT_ID`
   and does not contain `2c2ebfa8`.
7. `libraries/ghc-boot/GHC/Version.hs` in the store and in the local
   tree is identical and sets `cProjectGitCommitId = "GIT_COMMIT_ID"`
   unless `GIT_COMMIT_ID` is defined at compile time. The bootstrap
   copy has no `.git`. `scripts/build_native_ghc.sh` does not set that
   environment variable.
8. `.cache/ghc-native/build.log` starts
   `2026-08-20T08:50:49Z` and records live GitHub/Hackage fetches.
   Goal 0000 already recorded that `cabal update` used index-state
   `2026-08-20T06:49:36Z` rather than the tree's
   `2025-10-26T19:17:08Z`.
9. No committed Goal 0000 artifact lists the binary SHA-256.
   `MANIFEST.json` / `SHA256SUMS` skip `.cache`.
   `oracle/expected/smoke.json` stores `ghc_rev` from the pin and
   `compiler_version` from `--version`. That is not a binary bind.

## Inferences (not used as identity)

- The superproject sources used for this host bootstrap are the pinned
  flake input plus the documented Cabal SRP rewrite.
- The binary is a product of that tree and of unpinned Cabal/Hackage
  resolution. A rebuild is not shown to reproduce
  `f7e764dcba6aa2893c11fa71087bbba4dd83001edeb31abec4bd320f8af4641d`.

## Decision

Fail closed on a trusted native capture and on Goal 0001 activation.

Do not invent identity from `version 9.14 (Stable Haskell Edition)`.
Do not set `GIT_COMMIT_ID` in the environment and rebuild to make
`--info` print the rev. That would label the binary, not prove it.

Goal 0000 `artifact_manifest` is set to the existing
`sources/manifest.json` (source pins only). That file does not identify
the oracle binary.

## What this does not authorize

- `oracle/expected/0001/`
- Goal 0001 `active`
- Treating `oracle/expected/smoke.json` `ghc_rev` as a binary hash
