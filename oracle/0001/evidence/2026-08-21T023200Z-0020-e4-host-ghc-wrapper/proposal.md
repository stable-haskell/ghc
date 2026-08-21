<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: P-DET-HOST-GHC-WRAP (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
This file is a proposal. It does **not** change `nix/native-ghc.nix`
or the live Cabal wrapper. It does **not** start E5 or a compiler
build.

## Verified cause of wbjzpip6

Pinned cabal-install/Cabal 3.17 (`cabal-src` `01d053ac`) has **no**
host-only `ghc-options` channel.

CLI `--ghc-options` is `programDbOptions` for program `ghc`
(`Cabal/.../Setup/Common.hs`). `commandLineFlagsToProjectConfig`
puts those args in `projectConfigLocalPackages`, not a stage
(`ProjectConfig/Legacy.hs` `splitConfig`). `elabProgramArgs` then
merges `packageConfigProgramArgs` by package id with
**no `elabStage` filter** (`ProjectPlanning.hs`). A local package
compiled as `build:` therefore receives the same `--ghc-options` as
`host:`.

`--with-compiler` / `--with-build-compiler` only select **which
binary** (`configHcPath` vs `configBuildHcPath`). They do not split
program extra-args.

wbjzpip6 stage2 argv (nonce in sandbox path, compilers distinct):

```text
--with-compiler=.../_build/stage1/store/host/aarch64-apple-darwin/bin/ghc
--with-build-compiler=.../ghc-9.8.4/bin/ghc
--ghc-options -fobject-determinism
```

Failed units: `build:Cabal-syntax-3.17.0.0`,
`build:genprimopcode-0.1-genprimopcode`.
`ghc-9.8.4: unrecognised flag: -fobject-determinism`.

### Rejected Cabal channels (source + synthetic)

| Channel | Why it cannot be E4 |
|---|---|
| CLI `--ghc-options` / `program-options` | Local packages, both stages. Case A/E. |
| `package *` `ghc-options` | `projectConfigAllPackages`; every package, both stages. |
| `package genprimopcode` / per-component | Same `PackageName` is built as `build:` and `host:` (case A plan: `build setuplib` and `host setuplib`). |
| Withhold when `--with-build-compiler` is 9.8.4 | Forbidden by review `0d90ba2`; stage2 always pairs that with GHC 9.14. |
| `program-locations` `ghc-location` | Applied to both ProgramDbs then overridden by `--with-compiler` / `--with-build-compiler`. |

Setup **scripts** are a different path: compiling `Setup.hs` with the
build compiler did **not** receive CLI `--ghc-options` (experiment 1).
wbjzpip6 failed on **build: packages**, not on Setup.hs.

## Proposed mapping (smallest)

Dedicated wrapper around **only** the stage1 GHC 9.14 executable,
with explicit ghc-pkg / sibling-tool handling.

On each Cabal **build** whose `--with-compiler` is stage1 GHC 9.14:

1. Strip `--ghc-options -fobject-determinism` if present (stop the
   leak). Keep other `--ghc-options` (E3 `-optc-ffile-prefix-map`,
   Makefile `-ghcversion-file`).
2. Materialize `$out/e4-host-ghc/bin/`:
   - `ghc` script: `exec "<real-stage1-ghc>" -fobject-determinism "$@"`
   - symlink every other name from `dirname(real-ghc)` (`ghc-pkg`,
     `hsc2hs`, `runghc`, `haddock`, `hpc`, `unlit`, …).
3. Rewrite `--with-compiler` to `$out/e4-host-ghc/bin/ghc`.
4. If `--with-hc-pkg` is missing, append
   `--with-hc-pkg $out/e4-host-ghc/bin/ghc-pkg`.
5. Leave `--with-build-compiler` unchanged (bootstrap GHC 9.8.4).
6. Do not pass `--with-build-hc-pkg`. Do not add E5–E7.

`$out/e4-host-ghc` is nonce-free (E1/E2 already moved store/builddir
under `$out`). Wrap dir is not `$NIX_BUILD_TOP`.

Exact argv transformation (stage2 shape):

```text
# before (failed 28b5d5e / wbjzpip6)
--with-compiler=<stage1>/bin/ghc
--with-build-compiler=<ghc-9.8.4>/bin/ghc
--ghc-options -fobject-determinism

# after
--with-compiler=$out/e4-host-ghc/bin/ghc
--with-hc-pkg=$out/e4-host-ghc/bin/ghc-pkg
--with-build-compiler=<ghc-9.8.4>/bin/ghc
# no --ghc-options -fobject-determinism
```

Helper (not live):
`oracle/0001/evidence/2026-08-21T023200Z-0020-e4-host-ghc-wrapper/cabal-e4-host-ghc-wrapper.py`.

## Why it cannot leak to the build compiler

Cabal invokes **the path** in `--with-compiler` for host units and
**the path** in `--with-build-compiler` for build units
(`configureToolchains` / `configToolchains`). The wrap script is only
the host path. Case B: host wrapper injected `-Wunused-matches`;
`build setuplib` compiled SetupLib **without** that flag; exit 0.

ghc-pkg is not wrapped. Cabal `guessToolFromGhcPath` looks next to
the compiler path (`GHC.hs`). A wrap dir without siblings fails
Cabal-7620 (`The program 'ghc-pkg' is required but it could not be
found`, case C). `--with-hc-pkg` overrides that lookup (Cabal
`WithGhcPkg` test; case D exit 0). Sibling symlinks cover hsc2hs and
the other guessed tools for GHC stage2.

GHC 9.14 accepts `-fobject-determinism` on `--numeric-version`,
`--info`, `--print-libdir`, `--supported-extensions`, and `-c`.
GHC 9.8.4 accepts it on `--numeric-version` but **rejects it on
compile** (`unrecognised flag`), matching wbjzpip6.

## Independent falsifier (after authorization)

First realization of the **new** drv must complete stage2 without
`ghc-9.8.4: unrecognised flag: -fobject-determinism`. Then AC6:
two matching realizations of **that** drv. Do not compare to
`7152296f…`. Object falsifier remains `HS*.o` / archives after path
classes are stable.

## Forbidden

- Editing live `nix/cabal-e1-storedir-wrapper.py` / `nix/native-ghc.nix`
  before an isolated review **authorizes this exact mapping**.
- Withhold-on-`--with-build-compiler`.
- E5–E7, post-build UUID/`strip`/normalizer.
- Weakening AC6 / I-063.
- `oracle/expected/0001/`, Goal 0001 unblock, push.
- Treating wbjzpip6 stage2 flag-reject as AC6.
- Mutating nix-store GHC 9.8.4.

## Protected paths

- `oracle/0001/src/`, `oracle/0001/contract.json`, Goal 0001 criteria
- `oracle/expected/0001/` (must stay absent)
- `oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build/` (`7kfih24k`)
- `oracle/0001/evidence/2026-08-21T013900Z-0020-e4-ghc14-compiler-build/` (`wbjzpip6`)
- accepted ADRs, INV-TEST-001/002/003
- live recipe until this proposal is authorized
