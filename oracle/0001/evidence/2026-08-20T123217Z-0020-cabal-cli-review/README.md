<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: cabal CLI review of HEAD 65b90f1

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was **not**
edited. No second compiler build. Not an oracle.

| Item | Value |
|---|---|
| Run | `0020-cabal-cli-review` |
| Subagent | `01a01f23-e33c-7413-b471-c616422d3602` |
| Report SHA-256 | `69239456b446375ed79aed653cd16888ee48058aac61bf60477b68346a26e062` |
| Task SHA-256 | `e1593b8655c8b8b66253af618cb668f364d8564deea0df0d3b91fa1592d62183` |
| Base commit | `65b90f16e7bf0da7887395be194d147a58ab759e` |
| `files_changed` | `[]` |
| `children_active` | `false` |

## Coordinator decision

Accept the review.

### Selected pinned identity (next recipe constraint)

Makefile `CABAL` (`_build/cabal/bin/cabal`) must be
**cabal-install 3.17.0.1** built from flake-locked `cabal-src`
rev `01d053ac98e93b24f2f93234f0dbf185c63f1a88`
(`narHash sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=`).

Keep:

- `make QUIET=1 DYNAMIC=0`
- `--with-build-compiler` (do not drop it; do not replace it with
  `--with-compiler` alone)
- GHC0 = nixpkgs GHC 9.8.4
- flake-locked SRPs
- Nix `--offline` / network disabled

Do **not**:

- use nixpkgs cabal-install **3.16.1.0** as Makefile `CABAL`
- patch the GHC Makefile
- add `git` to the Nix sandbox
- depend on floating `devx@latest`
- treat `GIT_COMMIT_ID` as the bind

This identity is what CI job 85750584380 built on cache miss and then
used for stage1, where `--with-build-compiler=ghc-9.8.4` was accepted.

### Not selected as proven (next experiment only)

`CABAL0` = nixpkgs cabal-install 3.16.1.0 installing 3.17.0.1 offline
from rewritten `cabal.project.stage0`. CI bootstrap `cabal` was PATH
cabal inside `devx@latest` after `cabal update`. That mapping is
untested (F20-CLI-2). F20-4 remains: the 31 stage\* tarballs and empty
`01-index.tar.gz` do not pin cabal-install’s Hackage closure.

`CABAL0` must not be the same path as `--installdir` /
`_build/cabal/bin/cabal` (F20-CLI-3). CI used PATH `cabal` vs
`--installdir _build/cabal/bin/`.

### High findings adopted

| ID | Verdict |
|---|---|
| F20-CLI-1 | Accepted. `USE_SYSTEM_CABAL=1` + nixpkgs 3.16 is not CI cache-hit cabal. Already falsified. |
| F20-CLI-2 | Accepted. Identity of 3.17.0.1 is evidenced; 3.16-as-CABAL0 install is not. |
| F20-CLI-3 | Accepted. Distinct bootstrap cabal vs installdir. |
| F20-4 | Still open. Do not start `nix build .#native-ghc` until a hashed stage0 plan exists. |
| F20-CLI-6 | Accepted as a commit-pairing rule: invert `USE_SYSTEM_CABAL=1` nix assertion in the same commit as the recipe change. Not done here. |

Medium F20-CLI-4 (full CI log not in-tree) is accepted as residual
uncertainty. The excerpt is enough for version and flag questions.
Do not treat the claimed full-log SHA-256 as independently rehashed
in the review.

## Next permitted work (not this commit)

A narrowed recipe plus failing-first tests that:

1. put 3.17.0.1 at `_build/cabal/bin/cabal`;
2. keep `--with-build-compiler`;
3. use a bootstrap `CABAL0` that is **not** that installdir;
4. pin whatever Hackage/index inputs that stage0 install actually needs;
5. invert the `USE_SYSTEM_CABAL=1` derivation test in the same commit.

Then at most one supervised `nix build .#native-ghc`. If that fails,
preserve evidence and obtain another review before a further compiler
build.

Do not capture `oracle/expected/0001/`. Do not unblock Goal 0001.
