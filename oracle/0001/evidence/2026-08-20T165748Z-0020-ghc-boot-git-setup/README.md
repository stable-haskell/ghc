<!-- SPDX-License-Identifier: Apache-2.0 -->
# ghc-boot-9.14 Custom Setup git requirement (read-only)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/`, `flake.nix`, and the Makefile
recipe were **not** edited. No native GHC retry. Not an oracle.

Pinned source: `github:stable-haskell/ghc` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd`
(`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`).

## Cabal declaration

`libraries/ghc-boot/ghc-boot.cabal.in`:

- `build-type: Custom`
- `custom-setup` `setup-depends`: base, Cabal, Cabal-syntax, directory,
  filepath. **No git.**
- **No** `build-tool-depends: git:git`.
- `source-repository head` is package metadata, not a build tool.

Cabal-6666 in the 16:46 failure is `requireProgram` from Setup.hs, not
a cabal build-tool stanza.

## Setup.hs (every git command)

After the ordinary `confHook`, Setup does:

1. `lookupEnv "GIT_COMMIT_ID"`. If set, use that string. **No git.**
2. Else `requireProgram … (simpleProgram "git")` then
   `getProgramOutput … git ["rev-parse", "HEAD"]`.
3. `info` `Git Commit Id = …`
4. Append ghc arg `"-D GIT_COMMIT_ID=" ++ gitCommitId` (space after
   `-D`).

That is the **only** git invocation in ghc-boot Setup. Working directory
is the process cwd (cabal package / Nix builder source). Git discovery
walks parents. Setup does **not** read a `GIT_COMMIT_ID` file.

`GHC/Version.hs` sets `cProjectGitCommitId = "GIT_COMMIT_ID"` as a
**quoted** literal. CPP does not expand macros inside that string.
Hadrian generates a different `Version.hs` with `show` of the commit.
The Makefile/CI path uses this quoted file.

## Environments

| Environment | `.git` | `git` on PATH | `GIT_COMMIT_ID` env | Result |
|---|---|---|---|---|
| Nix builder 16:46 | no (github fetcher unpack) | no (`pkgs.git` forbidden) | unset | Cabal-6666 |
| CI job 85750584380 | yes (`actions/checkout@v4`) | yes (runner/devx) | unset (`ci.yml`; only `reusable-release.yml` sets it) | `git rev-parse HEAD` → `2c2ebfa8…` |
| Host `.cache/ghc-native/src` | no | yes | unset | `git rev-parse` **walks up** to **jvm-ghc** `874594f…`, not `2c2ebfa8…`. `ghc --info` still `GIT_COMMIT_ID` |

Stable Haskell `configure.ac` at this pin does **not** call
`FP_SETUP_PROJECT_VERSION`. Top-level configure does not need git.
`m4/fp_setup_project_version.m4` is unused on this Makefile path.

## Narrow experiment (not a compiler build)

`GitProbe.hs` copies the Setup lookupEnv / requireProgram /
`rev-parse HEAD` control flow. GHC 9.8.4 + Cabal-3.10.3.0.

| Case | Result |
|---|---|
| 1 empty PATH, no env | `The program 'git' is required but it could not be found.` |
| 2 empty PATH, env = pin | `from-env:2c2ebfa8…` exit 0 |
| 3 real git, cwd = nix source | `fatal: not a git repository` |
| 4 real git, cwd = host ghc-boot | `from-git:874594f…` (**wrong repo**) |
| 5 fake `git` stub | `from-git:FAKE-NOT-A-COMMIT` — **rejected as a solution** |

## Options (not executed)

See `proposal.md`. **P-GHCBOOT-GITENV** is the single proposal:
export flake-locked `GIT_COMMIT_ID` in the builder. Do not add
`pkgs.git`. Do not stub git. Do not treat `--info` as identity.
