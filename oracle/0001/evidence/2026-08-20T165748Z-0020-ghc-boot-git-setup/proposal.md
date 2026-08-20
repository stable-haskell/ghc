<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: P-GHCBOOT-GITENV (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
This file is a proposal. It does **not** change `nix/`, `flake.nix`, or
the Makefile. No native GHC retry.

## Compared options

### 1. Pinned `pkgs.git` in a network-disabled sandbox

`requireProgram` would succeed. Case 3 shows `git rev-parse HEAD` in the
unpacked nix `ghc-src` then **fails**: there is no `.git`. Git alone
does not unblock configure. Combining git with `leaveDotGit` / a bundle
is option 3. A sandbox that can still see a parent git dir (case 4)
would embed **jvm-ghc** `874594f…`, not `2c2ebfa8…`. Network-off does
not fix that. **Rejected as a standalone bind.**

### 2. Upstream-supported `GIT_COMMIT_ID` environment (selected)

`Setup.hs` checks `lookupEnv "GIT_COMMIT_ID"` **before** requiring git.
Case 2: empty PATH, env set to the pin, exit 0, no git executed.
`ci.yml` does not set this (CI has a real checkout).
`reusable-release.yml` does set `GIT_COMMIT_ID: ${{ github.sha }}`.

This skips git. It does **not** make `ghc --info` a cryptographic bind:
`Version.hs` quotes `"GIT_COMMIT_ID"`, so CPP does not substitute.
Goal 0020 already forbids identity by that label. The Nix `src = ghc-src`
narHash remains the bind. The env value must be the flake-locked rev,
not a free string.

### 3. Deterministic fixed-output git metadata / bundle

A `GIT_COMMIT_ID` **file** is what unused `fp_setup_project_version.m4`
and Hadrian source-dist read. ghc-boot Setup does **not** read that
file. A hashed `.git` plus `pkgs.git` could make `rev-parse` work, but
`leaveDotGit` is a known reproducibility hazard, and case 4 shows
walk-up is unsafe unless the sandbox has no other git dir. Larger than
option 2 for the same configure skip.

### Rejected

- **Fake git stub** (case 5): configure succeeds with
  `FAKE-NOT-A-COMMIT`. Hidden other git uses. Forbidden.
- **Identity by `--info` / `GIT_COMMIT_ID` label alone.** F13.

## Next write (after this proposal is reviewed)

1. In `nix/native-ghc.nix` `buildPhase` only, export
   `GIT_COMMIT_ID` to the flake-locked `ghc-src` rev
   `2c2ebfa8a18a017f023d3681efc98e6731281abd` (must match
   `sources/manifest.json` / `flake.lock`). Prefer interpolating the
   flake input rev over a second handwritten string.
2. Do **not** add `pkgs.git`. Do **not** add a git wrapper. Do **not**
   patch `Setup.hs`, `Version.hs`, or the GHC Makefile.
3. Keep `--offline`. Invert only the tests that today forbid any
   `GIT_COMMIT_ID` occurrence in `native-ghc.nix`, so they require the
   env export of the pin and still forbid `pkgs.git` and stubs.
4. Then **one** supervised offline `native-ghc` build.

## Forbidden

- `pkgs.git` as the only change.
- A git stub that prints the pin.
- Patching upstream Setup/Version to stringify the macro.
- Treating `Project Git commit id` as the oracle binary bind.
- `oracle/expected/0001/`, Goal 0001 activation, a compiler build in
  this research slice.

## Falsifier

The same recipe with `GIT_COMMIT_ID=<flake-locked ghc-src rev>` in the
offline builder still emits Cabal-6666 on `host:ghc-boot-9.14`, or the
exported value is not the flake-locked rev.
