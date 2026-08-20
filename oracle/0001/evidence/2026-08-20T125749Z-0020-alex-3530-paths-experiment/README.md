<!-- SPDX-License-Identifier: Apache-2.0 -->
# Narrow experiment: alex-3.5.3.0 Paths_alex.getDataDir

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` and
`nix/cabal-install-317.nix` were **not** edited. No Cabal-tool retry.
No native GHC build. Not an oracle.

## What was run

Hashed sdist `alex-3.5.3.0` (`sha256 a5cd52e2…`, matches
`bootstrap/linux-9.8.4.json`) plus revision-0 `alex.cabal`
(`sha256 f6fde8ff…`). GHC 9.8.4, Cabal library **3.10.3.0**.
`ghc --make Setup.hs`, then `Setup configure exe:alex` (cwd = sdist).
Configure does **not** write `Paths_alex.hs`. `Setup build` preprocesses
and writes `dist2/build/alex/autogen/Paths_alex.hs`, then fails at
`src/Main.hs:24`. Cabal itself and native GHC were not compiled.

## Verified cause

Generated `Paths_alex.hs` exports only `version` and `getBinDir` and
contains:

```text
The following functions have been omitted by a nixpkgs-specific patch
to Cabal: getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir
```

`libHSCabal-3.10.3.0` from nixpkgs GHC 9.8.4 contains that warning
string. `Main.hs` imports `getDataDir`. That is the GHC-61689 error.

This is **not** a missing tarball hash and **not** missing `data-files`
(alex.cabal lists `data-dir: data/` and template files).

## CI comparison (job 85750584380)

CI does **not** use `bootstrap.py`. Stage0 is
`cabal install cabal-install:exe:cabal` with PATH cabal (devx).
That cabal-install **3.17** built **alex-3.5.4.2** as a build-tool.
devx also provided `alex-3.5.4.0`. CI never compiled alex-3.5.3.0
with GHC’s bundled Cabal 3.10.

## Tool vs closure

`Cabal-syntax` has `Lexer.x` and `build-tool-depends: alex:alex < 3.5.4.1 || > 3.5.4.1`.
There is no committed `Lexer.hs`. alex is a **preprocessor tool**, not
a cabal-install library dependency. The bootstrap plan’s first hackage
unit is `exe:alex 3.5.3.0` so later local Cabal-syntax can run alex.
happy is not in the plan. `exe:hsc2hs` is; GHC already ships hsc2hs.

Pinned nixpkgs `alex` is **3.5.4.2**, which satisfies the Cabal-syntax
constraint.

## Proposal (not executed)

`P-ALEX-TOOL`: do not compile alex-3.5.3.0 (or hackage hsc2hs) with the
nixpkgs-patched Cabal Setup. Put pinned nixpkgs alex 3.5.4.2 on PATH as
`nativeBuildInputs`, use GHC hsc2hs, skip those `exe:` units in the
bootstrap plan. Do **not** patch generated `Paths_alex.hs` or alex
source. Do **not** patch the GHC Makefile. Review this proposal before
editing `nix/cabal-install-317.nix` or retrying the Cabal-tool build.
