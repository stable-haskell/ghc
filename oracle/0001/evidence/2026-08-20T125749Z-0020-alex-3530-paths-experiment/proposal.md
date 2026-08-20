<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-ALEX-TOOL — smallest remediation (proposal only)

Status: **not executed**. Awaits isolated read-only review. Do not
edit `nix/cabal-install-317.nix` or retry `nix build .#cabal-install-317`
until that review is accepted.

## Constraint

Makefile `CABAL` must still be cabal-install **3.17.0.1** from
flake-locked `cabal-src` `01d053ac`. This proposal only changes how
**bootstrap tools** are obtained while compiling that binary.

## Do not

- Patch generated `Paths_alex.hs`.
- Patch alex / Cabal / GHC Makefile source to add `getDataDir`.
- Use live `cabal update`, git, or `devx@latest`.
- Start a native GHC build.
- Unblock Goal 0001 or write `oracle/expected/0001/`.

## Do

1. Treat `alex` as a **nativeBuildInput tool** from pinned nixpkgs
   (`pkgs.alex`, version **3.5.4.2** on flake.lock nixpkgs
   `07e1d92…`). That version satisfies Cabal-syntax
   `alex:alex < 3.5.4.1 || > 3.5.4.1`.
2. Use GHC 9.8.4’s bundled `hsc2hs` instead of compiling
   `hsc2hs-0.68.10` from the bootstrap plan with patched Cabal Setup.
3. Skip `exe:alex` and `exe:hsc2hs` units when running
   `bootstrap.py` (filter the plan or equivalent), so those tools are
   not built with nixpkgs Cabal 3.10 Setup.
4. Keep hashed Hackage sdists for **libraries** in the plan. Keep
   local Cabal / cabal-install packages from `cabal-src`.
5. Invert any test that requires compiling alex-3.5.3.0 as part of
   the cabal-install-317 derivation, in the same commit as the recipe
   change.

## Why this is smaller than rebuilding Cabal 3.17 first

Building local Cabal 3.17 with the same patched Setup might still
need alex to process `Lexer.x`. Supplying a pinned alex tool unblocks
that without compiling alex via the patched Paths generator.

## Falsifier after implementation (future)

`nix build .#cabal-install-317 --offline` no longer compiles
alex-3.5.3.0 Setup; `cabal --numeric-version` is 3.17.0.1; `cabal build
--help` lists `--with-compiler` and `--with-build-compiler`.
