<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native GHC hpc packages: injection — stage1 happy-unknown (Cabal-7107)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No second native GHC compile.

Selected bind: inject hashed `hpc-0.7.0.2` into rewritten
`cabal.project.stage1` `packages:`. Empty `01-index` remains a Makefile
stamp.

## Command

At HEAD `9afa3866ab793fa203ba0ef9e0a31e5e67f374a3`:

Documented FOD prefetch (not `--offline`):

```text
nix build .#ghc-hackage-offline-tarballs -L --max-jobs 1
```

Then one supervised offline compiler build:

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --out-link .cache/native-ghc
```

| Item | Value |
|---|---|
| Started | `2026-08-20T15:04:56Z` |
| Ended | `2026-08-20T15:05:41Z` |
| Exit | 1 (builder 2) |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/inhsffjjj4vajg8x93iy3f9l7b2h49cz-ghc-jvm-native-oracle-9.14.drv` |
| `nix-store --query --hash` | `sha256:0kx2r005fyf17zpdaxvriscrsw0m509dhaqz4lb3vl3g7wrzkc1n` |
| drv file SHA-256 | `b4f4fa7a4442cd66b6875c29f40e6dc6743f725457281de82b6aa5e9752a8381` |
| Failed output | `/nix/store/ll4nzwv0d2ns0r46pfg87imgbkvpy8px-ghc-jvm-native-oracle-9.14` (not realized) |
| Log SHA-256 | `d5786a081d9224c178f8ce7e0db5cf1eb3f66c0e4a394b834cb26e7a9f9a965c` (10811 bytes) |
| Peak RSS | 100876288 bytes |
| Cabal drv input | `/nix/store/dgrw15hw4pncxkw40jqi2z80791aygkr-cabal-install-3.17.0.1.drv` |
| Prefetched tarballs | `/nix/store/bvggxl00x9ipzmklgp1fxi6mll4jlhi2-ghc-hackage-offline-tarballs` |

## Facts

1. Makefile CABAL was flake cabal-install 3.17.0.1. `--with-build-compiler` was accepted.
2. The rewriter ran (`patched .../cabal.project.stage1`).
3. The **14:12** conflict (`host:installed:hpc-0.7.0.0` vs
   `host:source:directory-1.3.10.0`) is **absent** from this log.
   The log does not mention `hpc-0.7.0.0`, `hpc-0.7.0.2`, `hpc-bin`,
   or `directory-1.3.10.0`.
4. Failure is **Cabal-7107** at `Makefile:601` stage1:
   `unknown package: build:ghc:happy:exe.happy` (dependency of
   `host:ghc +build-tool-depends -with-libzstd`).
5. Cabal still warned the Hackage index is empty / no index-state at
   `2025-10-26T19:17:08Z` (empty `01-index` stamp).
6. `compiler/ghc.cabal.in` has `build-tool-depends: alex:alex >= 3.2.6,
   happy:happy >= 1.20.0`. CI job 85750584380 stage1 selected
   `happy-2.1.7` and `alex-3.5.4.0` from Hackage. Stage1 project file
   lists neither. `nix/hackage-tarballs.nix` pins stage2 URLs
   `happy-2.1.5` / `alex-3.5.2.0`.
7. No leftover `nix build .#native-ghc` after exit.
8. `artifacts/native-ghc/manifest.json` is absent.

## Inferences (not Nix-printed hpc selection)

The missing installed-hpc conflict is high-confidence evidence that
the packages: injection unblocked **that** Cabal-7107. This log does
not print a `host hpc-0.7.0.2` plan line. Completing stage1 with only
hpc injected is **falsified**.

## Stop

Preserve this evidence and stop for review. Do not start a second
native GHC compile. Do not capture `oracle/expected/0001/`. Do not
complete Goal 0020 or unblock Goal 0001. The 50-commit review is due
after this evidence commit.
