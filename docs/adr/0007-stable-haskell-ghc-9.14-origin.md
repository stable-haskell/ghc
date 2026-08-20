# ADR 0007 — Pin the source profile to Stable Haskell GHC 9.14

- **Status:** accepted
- **Date:** 2026-08-20
- **Goal:** 0000

## Context

Goal 0000 required pinning GHC 9.14.1 unless that source was unavailable
or invalid, with any substitution recorded as an ADR. The operator
instruction is to use `github:stable-haskell/ghc` and to build on the
Stable Haskell GHC, not `gitlab.haskell.org/ghc/ghc`.

Two candidates exist on that GitHub repository:

- tag `ghc-9.14.1-release` (`902339d332fb4ce2b3c87dcac1ee6495d41ad886`)
  is the upstream 9.14.1 release commit mirrored onto GitHub;
- branch `stable-ghc-9.14` is the Stable Haskell Edition (cabal-first
  `cabal.project.stage*`, `make CABAL=...`, ProjectVersion `9.14`).

Using the mirrored 9.14.1 tag would satisfy the version string and still
avoid GitLab as the fetch URL, but it would not be the Stable Haskell
compiler we intend to extend.

## Decision

1. The GHC superproject origin is `https://github.com/stable-haskell/ghc`.
   `gitlab.haskell.org/ghc/ghc` is not a source of truth for this project.
2. The initial source profile is **`stable-ghc-9.14`**, frozen at
   revision `2c2ebfa8a18a017f023d3681efc98e6731281abd` (verified
   2026-08-20). Compatibility claims name this profile, not unversioned
   “GHC 9.14.1”.
3. The native-GHC oracle is that same compiler.
4. Goal 0002’s integration route is an in-tree post-unarise backend hook
   on this tree, applied as a patch overlay in this repository until
   Goal 0019 lands it on Stable Haskell.
5. Floating `source-repository-package` branch tags in the GHC tree
   (notably Cabal `stable-haskell/master`) are resolved to immutable
   git revisions in `sources/manifest.json` and `flake.lock`.

This is a source-origin and tree substitution relative to upstream
GHC 9.14.1, not an opportunistic version upgrade.

## Consequences

- Nixpkgs `haskell.compiler.ghc914` is not the oracle.
- Hadrian is not the GHC build system for this pin; the cabal-first
  Makefile is.
- Bootstrap GHC is 9.8.4, as required by that Makefile (`GHC0`).
- `.gitmodules` at the pinned revision is empty; boot libraries live
  in-tree or as declared Hackage/SRP fetches.
- Rebase onto a newer `stable-ghc-9.14` commit requires an explicit
  pin-bump with hash verification.

## Rejected alternatives

- Fetching `gitlab.haskell.org/ghc/ghc` (operator prohibition; GitLab
  is not the Stable Haskell origin).
- Pinning `ghc-9.14.1-release` on GitHub (wrong tree).
- Using a nixpkgs bindist of upstream 9.14.1 as a silent substitute.
