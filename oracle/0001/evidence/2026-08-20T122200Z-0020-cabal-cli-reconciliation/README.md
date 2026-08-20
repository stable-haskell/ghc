<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal CLI mismatch vs pinned Makefile and GitHub CI job 85750584380

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No derivation edit. No second
compiler build. This is not an oracle.

## Question

Which cabal-install did the successful compiler build on
`stable-haskell/ghc` at `2c2ebfa8` use, and does that binary accept
`--with-build-compiler`?

## Facts (CI job 85750584380)

Job
[85750584380](https://github.com/stable-haskell/ghc/actions/runs/28905176254/job/85750584380)
(`aarch64-darwin / ghc 98 / dynamic=0`, HEAD `2c2ebfa8`):

1. **Cache miss:** `Cache not found for input keys: cabal-v1-aarch64-darwin-3b4c9712bf36e3d2b15aa55c4cf3af149dae51adfc986fd76a1bad75ba9ec566`.
2. Build step ran `make QUIET=1 DYNAMIC=0` **without** `USE_SYSTEM_CABAL`.
3. Stage0 built **cabal-install-3.17.0.1 (exe:cabal)** from
   `cabal.project.stage0` and installed it to `_build/cabal/bin/`.
4. The Cabal git checkout used for that tree is
   `01d053a Register: print --print-ipid output unconditionally`,
   which is flake-locked `cabal-src`
   `01d053ac98e93b24f2f93234f0dbf185c63f1a88`.
5. Stage1 then ran `_build/cabal/bin/cabal … --with-compiler=ghc-9.8.4 --with-build-compiler=ghc-9.8.4 …`.
   Cabal accepted the flag (`- build compiler ghc-9.8.4`,
   `Build profile: -w ghc-9.8.4 -W ghc-9.8.4`).
   `stage1.executables` completed (11m 4s, OK).
6. The compiler **build** succeeded. The job failed later in the
   testsuite. Dist was uploaded.

Pinned `cabal-src` `cabal-install.cabal` has `Version: 3.17.0.1`.
`Setup.hs:1051` defines `--with-build-compiler`.

## Facts (our failed Nix attempt)

nixpkgs cabal-install **3.16.1.0** was copied to `_build/cabal/bin/cabal`.
GHC Makefile `STAGE1_CABAL_BUILD` always passes `--with-build-compiler`.
3.16.1.0 rejected that option. Exit 2. Evidence
`oracle/0001/evidence/2026-08-20T120620Z-0020-ci-path-nix-failure/`.

## Rejected fixes (not selected)

- Guess a replacement flag (`--with-compiler` only). CI uses **both**.
- Patch the GHC Makefile to drop `--with-build-compiler`.
- Keep nixpkgs 3.16.1.0 as Makefile `CABAL`.
- Add `git` to the Nix sandbox.
- Depend on floating `devx@latest`.

## Proposed fix (pending isolated review; not executed)

Put **cabal-install 3.17.0.1** from flake-locked `cabal-src`
`01d053ac98e93b24f2f93234f0dbf185c63f1a88`
(`narHash sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=`)
at `_build/cabal/bin/cabal`. Keep `make QUIET=1 DYNAMIC=0`, keep
`--with-build-compiler`, keep GHC0 = nixpkgs GHC 9.8.4, keep
flake-locked SRPs, keep the Nix build offline. Do not treat
`GIT_COMMIT_ID` as the bind.

Obtain that binary the way CI does on cache miss: do **not** set
`USE_SYSTEM_CABAL`; let `stable-cabal` install `cabal-install:exe:cabal`
from rewritten `cabal.project.stage0`. Whether nixpkgs cabal 3.16.1.0
can perform that install offline after the SRP rewriter fix is
**untested**. Do not start that build in this commit.

## Log provenance

Full CI log SHA-256
`8954aaaa909bfe5d46cc64d3642da83bc0651efd6172f6b2a50f6a34465b80f6`
(831726 bytes). Fetch:
`gh run view 28905176254 --repo stable-haskell/ghc --job 85750584380 --log`.
Excerpt in `ci-job-85750584380-excerpt.txt`.
