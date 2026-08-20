<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0020 CI cache-hit Nix build failure

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No second compiler build in this
commit. `GIT_COMMIT_ID` is not a bind.

This directory is evidence. It is not an oracle and not a trusted
artifact manifest.

## Command

At HEAD `f950df4d192b97fcddd84cad2561a372829388f9`:

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline
```

| Item | Value |
|---|---|
| Started | `2026-08-20T12:06:20Z` |
| Log mtime | `2026-08-20T12:07:06Z` |
| Exit | 2 |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/ipvf1gazcs6qi1hb0nv1cm464z94262p-ghc-jvm-native-oracle-9.14.drv` |
| drv file SHA-256 | `bbdf270e1c123ba079b516b46aff0766db4b205b17d9a8630d1c0032c34a3fdc` |
| `nix-store --query --hash` | `sha256:170w5zsyvjw5irk08h24ijwbqnkbg2xs2j0xdiqp3zbgnc7bz7z1` |
| Failed output path | `/nix/store/cd9zw2sp5g61fdgwb2dz4kgshih6j4l6-ghc-jvm-native-oracle-9.14` |
| Log SHA-256 | `33cc96126f7271f945e310d12911b6cedf63664930574a64323adf24590b155a` (5197 bytes) |

Recipe at this HEAD: `make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1` with
`GHC0` = nixpkgs GHC 9.8.4 and `_build/cabal/bin/cabal` wrapping
nixpkgs `cabal-install` 3.16.1.0 `--offline`. Flake-locked SRPs. No
`GIT_COMMIT_ID`. No floating IOG devx input.

## Facts

1. `postPatch` rewrote every `cabal.project.stage*` file. The log does
   not report leftover `type: git`.
2. `USE_SYSTEM_CABAL=1` skipped `Makefile` `stable-cabal`. The log
   never prints `Building _build/cabal/bin/cabal` and never fails at
   `Makefile:555`.
3. `configure` produced `ghcversion.h` and the usual cabal files.
4. Stage1 invoked `_build/cabal/bin/cabal … build … --with-compiler=…/ghc-9.8.4/bin/ghc --with-build-compiler=…/ghc-9.8.4/bin/ghc …`.
5. nixpkgs cabal-install **3.16.1.0** answered:
   `unrecognized 'build' option '--with-build-compiler=…'`.
   `make: *** [Makefile:601: stage1] Error 1`.
6. Pinned ghc-src `Makefile` line 194 defaults `CABAL` to
   `_build/cabal/bin/cabal`. `USE_SYSTEM_CABAL` only guards
   `stable-cabal` (line 552) and `clean-stage0` (line 1138).
   `STAGE1_CABAL_BUILD` (lines 589–593) **always** passes
   `--with-build-compiler=$(GHC0)`, including when
   `USE_SYSTEM_CABAL=1`.
7. CI at the pin caches `_build/cabal/bin` under the step name
   **Cache stage0 cabal binary**, keyed on `cabal.project.stage0`.
   Cache hit adds `USE_SYSTEM_CABAL=1`. That restored binary is the
   in-tree stage0 cabal, not nixpkgs cabal-install.
8. Flake-locked `cabal-src` rev `01d053ac…` defines
   `--with-build-compiler` in
   `cabal-install/src/Distribution/Client/Setup.hs:1051`.
9. Repeating the flag against the same nixpkgs cabal outside Nix
   reproduces the same unrecognized-option error.
10. `artifacts/native-ghc/manifest.json` is still missing.
    `oracle/expected/0001/` is still absent.

## Inferences (not identity)

- Mapping nixpkgs cabal-install 3.16.1.0 onto CI `USE_SYSTEM_CABAL=1`
  is not equivalent to a CI cache hit. CI’s “system cabal” is the
  cached in-tree stage0 cabal that implements `--with-build-compiler`.
- The gap-map claim is **falsified** by its stated falsifier: the
  build failed before `stage2`.

## What this does not prove

- It does not prove that an in-tree stage0 cabal, built offline from
  flake-locked `cabal-src`, will complete `stage2`.
- It does not authorize dropping `--with-build-compiler` from the GHC
  Makefile.
- It does not bind a compiler binary to `2c2ebfa8`.
- It does not unblock Goal 0001.

## Goal 0020 two-attempt count

| Path | Attempts | Review |
|---|---:|---|
| stage0 `stable-cabal` + SRP rewriter | 2 | `2026-08-20T114521Z-0020-provenance-review` |
| CI cache-hit + nixpkgs cabal-install | 1 (this log) | not yet required for this path |

This turn runs no second compiler build. The next recipe change, if
any, must be committed with tests before another `nix build .#native-ghc`.
A second failure of this narrowed path requires a fresh read-only
adversarial review before a third compiler build.

## Protected surfaces unchanged

Goal 0001 acceptance criteria, `oracle/0001/src/`,
`oracle/0001/contract.json`, `sources/manifest.json` `ghc-src`
rev/narHash, and `oracle/expected/` were not edited.
