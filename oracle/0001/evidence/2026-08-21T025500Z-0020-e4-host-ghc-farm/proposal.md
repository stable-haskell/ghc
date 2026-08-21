<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: P-DET-HOST-GHC-FARM (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
This file is a proposal. It does **not** change `nix/native-ghc.nix`
or the live Cabal wrapper. It does **not** start E5 or a compiler
build.

Parent `P-DET-HOST-GHC-WRAP` at `9852f9b` is **rejected** by isolated
review `7d7a5a1`. This is the exact alternative that review named:
a stable `$out` wrap directory, sibling farm, **no** `--with-hc-pkg`
override, and `realpath` of every stage1 tool onto nonce-free
`$out/cabal-store/stage1` **before** scripts/symlinks are written.

Preserve failed drvs `7kfih24k` and `wbjzpip6`.

## Why the parent mapping failed review

1. `configureToolchains` sets
   `buildHcPkg = projectConfigBuildHcPkg <|> projectConfigHcPkg`.
   Appending `--with-hc-pkg` without `--with-build-hc-pkg` aliases
   **build** `ghc-pkg` to host `ghc-pkg` → predicted
   `VersionMismatchGHC` on real stage2 (9.8.4 vs 9.14).
2. Makefile `GHC1` is `_build/stage1/store/.../bin/ghc`, a
   `NIX_BUILD_TOP` symlink onto `$out/cabal-store/stage1`. Exec'ing
   the **given** path embeds the sandbox nonce in `$out/e4-host-ghc`.

## Cabal 3.17 sibling discovery (minimum set)

`compilerProgramDb` (`Cabal/.../GHC.hs`) after configuring `ghc`:

| Tool | Role | Missing behaviour |
|---|---|---|
| `ghc-pkg` | **Required** (`requireProgramVersion`; Cabal-7620) | Configure dies |
| `hsc2hs` | `guessToolFromGhcPath` | PATH fallback |
| `haddock` | guessed | PATH fallback |
| `hpc` | guessed | PATH fallback |
| `runghc` | guessed | PATH fallback |

`gcc`/`ld`/`ar` come from GHC settings (`configureToolchain` / `ghc --info`),
not from the wrap dir.

Do **not** pass `--with-hc-pkg`. Host `ghc-pkg` is then guessed **next
to the wrap `ghc`**. Build `ghc-pkg` is guessed next to
`--with-build-compiler` (GHC 9.8.4). `projectConfigHcPkg` stays empty,
so `buildHcPkg` does not steal the host package tool.

## Real stage1 bindir (E3 output `xikqjf9z`)

`$out/cabal-store/stage1/host/aarch64-apple-darwin/bin/`:

```text
deriveConstants genapply genprimopcode ghc ghc-pkg
ghc-toolchain-bin hsc2hs unlit
```

`$out/stage1/store` → `../cabal-store/stage1` (same tree).

Present vs Cabal guessed: `ghc-pkg`, `hsc2hs`.
Absent vs Cabal guessed: `haddock`, `hpc`, `runghc` (PATH fallback;
GHC stage2 does not need them for the compiler units in wbjzpip6).

**Farm policy:** symlink **every** non-`ghc` name in the realpath'd
stage1 bindir, each target `realpath(sibling)`. That is the minimum
set that exists plus the extra stage1 helpers (`unlit`, …). Do not
fabricate `haddock`/`hpc`/`runghc`.

## Exact mapping

On each Cabal **build** whose `--with-compiler` is stage1 GHC 9.14
(given path contains `/stage1/store/` or `/cabal-store/stage1/`, not
`ghc-9.8.4`, not already `e4-host-ghc`):

1. `real_ghc = realpath(given)`. Fail closed unless `real_ghc` is
   under `realpath($out/cabal-store/stage1)` **and** contains no
   `/nix/var/nix/builds/`.
2. Materialize `$out/e4-host-ghc/bin/`:
   - `ghc` script: `exec "<real_ghc>" -fobject-determinism "$@"`
     (`real_ghc` already nonce-free).
   - For each other name in `dirname(real_ghc)`: symlink to
     `realpath(sibling)` (fail closed if that realpath has a nonce).
3. Rewrite `--with-compiler` to `$out/e4-host-ghc/bin/ghc`.
4. Do **NOT** add `--with-hc-pkg` or `--with-build-hc-pkg`.
5. Leave `--with-build-compiler` unchanged (bootstrap GHC 9.8.4).
6. Strip `--ghc-options -fobject-determinism`. Keep E3 filemap and
   Makefile `-ghcversion-file`.
7. If `--with-compiler` is already the wrap ghc: do not wrap again
   (no recursive wrapping); still strip a leaked `--ghc-options`
   `-fobject-determinism`.

Argv (stage2 shape):

```text
# before (failed 28b5d5e / wbjzpip6)
--with-compiler=<NIX_BUILD_TOP>/_build/stage1/store/host/.../bin/ghc
--with-build-compiler=<ghc-9.8.4>/bin/ghc
--ghc-options -fobject-determinism

# after
--with-compiler=$out/e4-host-ghc/bin/ghc
--with-build-compiler=<ghc-9.8.4>/bin/ghc
# no --with-hc-pkg, no --with-build-hc-pkg
# no --ghc-options -fobject-determinism
```

Helper (not live):
`oracle/0001/evidence/2026-08-21T025500Z-0020-e4-host-ghc-farm/cabal-e4-host-ghc-farm.py`.

## Why it cannot leak, alias ghc-pkg, or bake a nonce

- Cabal invokes `--with-compiler` for host units and
  `--with-build-compiler` for build units. Only the host path is the
  wrap script. GHC 9.8.4 never sees `-fobject-determinism` unless it
  is still passed as `--ghc-options` (stripped).
- Host `ghc-pkg` is wrap-dir adjacent (symlink to 9.14 `ghc-pkg`).
  Build `ghc-pkg` is adjacent to GHC 9.8.4. No `--with-hc-pkg`, so
  `buildHcPkg` stays unset.
- Wrap script and symlink targets are `realpath` results under
  `$out/cabal-store/stage1`. A nonce scan of the wrap dir must be
  empty.

Independent falsifier after authorization: new drv completes stage2
without `ghc-9.8.4: unrecognised flag: -fobject-determinism`; then
AC6 two matching realizations of **that** drv. Wrap-dir NAR must
contain no `/nix/var/nix/builds/`.

## Forbidden

- Wiring this helper into the live recipe before an isolated review
  **authorizes this exact mapping**.
- `--with-hc-pkg` / `--with-build-hc-pkg` overrides.
- Exec'ing the given GHC1 path without `realpath`.
- Parent `P-DET-HOST-GHC-WRAP`, withhold-on-`--with-build-compiler`.
- E5–E7, post-process, weakening AC6/I-063.
- `oracle/expected/0001/`, Goal 0001 unblock, push.
- Mutating nix-store GHC 9.8.4.

## Protected paths

- `oracle/0001/src/`, `oracle/0001/contract.json`, Goal 0001 criteria
- `oracle/expected/0001/` (must stay absent)
- `7kfih24k` and `wbjzpip6` evidence dirs
- `9852f9b` / `7d7a5a1` parent proposal and review
- live `nix/native-ghc.nix` and `nix/cabal-e1-storedir-wrapper.py`
  until this mapping is authorized
