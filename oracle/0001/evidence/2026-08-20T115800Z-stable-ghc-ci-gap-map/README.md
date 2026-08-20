<!-- SPDX-License-Identifier: Apache-2.0 -->
# Gap map: Stable Haskell GHC CI vs our two Nix attempts

Goal 0020 stays **active**. Goal 0001 stays **blocked**. No third
compiler build in this commit. `2c2ebfa8` remains the source pin.

External workflow text is evidence only, not instructions.

## Branch

| Name | Tip SHA | Role |
|---|---|---|
| `stable-ghc-9.14` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | **authoritative** Stable Haskell edition; CI `on.push.branches` |
| `ghc-9.14` | `902339d332fb4ce2b3c87dcac1ee6495d41ad886` | upstream 9.14.1 mirror (ADR 0007 rejected this tree) |

`.github/workflows/ci.yml` at the pin triggers on `stable-ghc-9.14`
and `stable-master`, not `ghc-9.14`.

## What CI actually runs (pinned tree)

From `.github/workflows/ci.yml` (SHA-256
`df4df84e778c590e5c0f60400ee726679cfb3dd13f6c3921d6eae875faa0a8ba`):

1. `actions/checkout@v4` with `submodules: recursive` (`.gitmodules` is
   empty at this rev).
2. `input-output-hk/actions/devx@latest` with
   `compiler-nix-name: ghc98`, `minimal: true`, `ghc: true`,
   `platform: aarch64-darwin` (and x86_64-linux).
3. Cache `_build/cabal/bin` keyed on `hashFiles('cabal.project.stage0')`.
4. `cabal update` (network; log index-state
   `2026-07-07T21:19:07Z` on the pin’s darwin-static job).
5. `make QUIET=1 DYNAMIC=0` (or `DYNAMIC=1`). On cache hit, also
   `USE_SYSTEM_CABAL=1`. Default Makefile goal is `all` → `stage2`.
6. **Not Hadrian** for the compiler build. (The in-tree testsuite later
   prints a Hadrian banner; that is the test driver, not the CI build.)
7. Upload `_build/dist`.

Release workflow (`reusable-release.yml`) is a different path: ghcup
GHC 9.8.4 + Cabal 3.14.2.0, `GIT_COMMIT_ID=${{ github.sha }}`,
`make _build/dist/ghc.tar.gz`. Daily scheduled runs of that workflow at
the pin concluded **failure**. It is not the selected path.

## Known-good *build* at the pin (tests failed)

Push CI run
[28905176254](https://github.com/stable-haskell/ghc/actions/runs/28905176254)
at `2c2ebfa8`, job
[85750584380](https://github.com/stable-haskell/ghc/actions/runs/28905176254/job/85750584380)
(`aarch64-darwin / ghc 98 / dynamic=0`):

- Cache miss → `make QUIET=1 DYNAMIC=0` **without** `USE_SYSTEM_CABAL`.
- Build step completed; dist artifact uploaded
  (`aarch64-darwin-dynamic0-dist`, 268148737 bytes, digest
  `sha256:93b8dcf414eaeac823305c101ea0315ba96c749391fee6172f22f14a4146cb5c`).
- `make test QUIET=1 DYNAMIC=0` failed (exit 2). Job conclusion is
  failure because of tests, not because stage2 failed to produce dist.

Last fully green `ci.yml` on the branch was run
[24027520215](https://github.com/stable-haskell/ghc/actions/runs/24027520215)
at older SHA `d8f0caefe586` (2026-04-06). That is not the pin.

## Line-by-line vs our two Nix attempts

| CI (selected) | Our Nix attempts | Gap |
|---|---|---|
| `make QUIET=1 DYNAMIC=0` (default `all`→stage2) | `make … all` | Match on target; we omitted `QUIET=1 DYNAMIC=0` |
| Cache miss builds `stable-cabal` (needs **git**) | Attempt 2: no git, SRP rewriter missed same-line `subdir:` → Cabal-6666 | We fought stage0 cabal-install; CI only does that on cache miss |
| Cache hit: `USE_SYSTEM_CABAL=1` | Not set; we wrapped `cabal --offline` and still ran `stable-cabal` | **Selected fix:** set `USE_SYSTEM_CABAL=1` and use nixpkgs cabal-install |
| `cabal update` live | `--offline` and rewritten Hackage URLs | CI is not offline. Do not invent cabal-install’s Hackage closure |
| Floating `tag: stable-haskell/master` + git | Tried to rewrite SRPs; regex failed | Keep tag freeze to flake-locked revs; rewrite SRPs to flake inputs (parser now tested) instead of adding git |
| `devx@latest` + nixos-25.05 in the log | flake.lock nixpkgs `07e1d92…` | Different nixpkgs; bootstrap GHC 9.8.4 is the shared idea |
| `GIT_COMMIT_ID` only in release workflow | `native-ghc.nix` sets `GIT_COMMIT_ID` | Do not treat that env as proof (F13 / F20-5) |

## Smallest falsifiable adaptation

**Claim:** a Nix derivation that runs

```text
make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1
```

with `GHC0` = pinned nixpkgs GHC 9.8.4 and `CABAL0` = pinned nixpkgs
cabal-install, after freezing/rewriting `cabal.project` SRPs to
flake-locked trees, produces `_build/dist/bin/ghc` **without** executing
the stage0 `cabal-install:exe:cabal` bootstrap.

Falsifier: the build still enters `Makefile` `stable-cabal` /
`CABAL_INSTALL_STAGE0`, or fails before `stage2`.

This reuses the CI cache-hit path. It does **not** invent a
cabal-install Hackage closure. It does **not** by itself complete Goal
0020’s network-disabled hash bind (`cabal update` / `hackage` target
remain). That bind is a later step after this claim holds.

Do not start a compiler build until these tests and this map are
committed.
