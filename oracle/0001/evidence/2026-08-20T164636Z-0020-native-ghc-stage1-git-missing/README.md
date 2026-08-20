<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native GHC P-STAGE1-INDEX-UNITS — stage1 ghc-boot requires git (Cabal-6666)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No second native GHC compile.

Selected bind remains P-STAGE1-INDEX-UNITS: inject hashed
`hpc-0.7.0.2`, `happy-lib-2.1.7`, `happy-2.1.7`, and `alex-3.5.4.0`
into rewritten `cabal.project.stage1` `packages:`. Empty `01-index`
remains a Makefile stamp. Builder is `--offline`.

## Command

At HEAD `4a021ae51079f321d5039771fb5678d988ffdfd4` after the
transcription-only SHA-256 correction:

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --out-link .cache/native-ghc
```

| Item | Value |
|---|---|
| Started | `2026-08-20T16:41:36Z` |
| Ended | `2026-08-20T16:46:36Z` |
| Exit | 1 (builder 2) |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/nzdk7k9m3w5yvmrm9dkrkvq19l1wwcbm-ghc-jvm-native-oracle-9.14.drv` |
| `nix-store --query --hash` | `sha256:0b1fxhr8v0fqjl65dic7gk1vic7lfqy20gx60ww31xyfsffxcrsk` |
| drv file SHA-256 | `1d3e8e16c4efde84c1879aeee7a0fa6505a0639335657f217e26754f7e3e549e` |
| Failed output | `/nix/store/9nybqfjysmv41s6x3pwv5fms23qqqmam-ghc-jvm-native-oracle-9.14` (not realized) |
| Log SHA-256 | `e53412c58219b607a5ce45b3a1228b9aa60273f96ba3ee4c450298d104c374f8` (85560 bytes) |
| Peak RSS | 304414720 bytes |
| Cabal drv input | `/nix/store/dgrw15hw4pncxkw40jqi2z80791aygkr-cabal-install-3.17.0.1.drv` |
| Prefetched tarballs | `/nix/store/bfdrsqv8hr1h8z4anjri58jsl0bmh1l6-ghc-hackage-offline-tarballs` |

## Facts

1. The rewriter ran (`patched .../cabal.project.stage1`).
2. Stage1 **Completed** `happy-lib-2.1.7`, `happy-2.1.7` (exe:happy),
   `alex-3.5.4.0` (exe:alex), and `hpc-0.7.0.2` (lib). The log does
   **not** contain `Cabal-7107` or `unknown package: build:ghc:happy`.
3. Failure is **Cabal-6666** at `Makefile:601` stage1 while configuring
   `host:ghc-boot-9.14` (Custom setup): `The program 'git' is required
   but it could not be found.` Follow-on **Cabal-7125**.
4. `nix/native-ghc.nix` still has no `pkgs.git` and no `GIT_COMMIT_ID`.
   Recipe tests still forbid `pkgs.git`.
5. No leftover `nix build .#native-ghc` after exit.
6. `artifacts/native-ghc/manifest.json` is absent.

## Inferences (not a second measurement)

P-STAGE1-INDEX-UNITS unblocked the previous unknown-happy Cabal-7107.
The next closed-world failure is ghc-boot's Custom Setup requiring a
`git` executable in the Nix builder. That is not a solver/index gap.

## Stop

Preserve this evidence and stop for review. Do not start a second
native GHC compile. Do not add `pkgs.git` in this commit. Do not
capture `oracle/expected/0001/`. Do not complete Goal 0020 or unblock
Goal 0001.
