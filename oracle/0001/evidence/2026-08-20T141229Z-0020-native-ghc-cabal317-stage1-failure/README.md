<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native GHC + cabal-install-317 offline build failure (Cabal-7107)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No second native GHC compile.

## Command

At HEAD `a457d8401f748c87592ca2c3491986211daedfaa`:

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --out-link .cache/native-ghc
```

| Item | Value |
|---|---|
| Started | `2026-08-20T14:12:31Z` |
| Ended | `2026-08-20T14:13:11Z` |
| Exit | 1 (builder 2) |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/2nis48g5wgdxvid32pnsiddwgw0kp2nq-ghc-jvm-native-oracle-9.14.drv` |
| `nix-store --query --hash` | `sha256:1bsmb6lnwpn5vj0rza3c6hia02vji845sz3h61hl1vg1hn792wd5` |
| drv file SHA-256 | `8d84b27aa441047c3eaf242d3b656925c0ebd082bd3079502a7fe223772d03d3` |
| Failed output | `/nix/store/c7z92b9b0f00fym5hr3j7ri289yh0fki-ghc-jvm-native-oracle-9.14` |
| Log SHA-256 | `07c2c0ee510218b5693d0571249a9a4aa68f52df183858142aaea4eff33b22c2` (6559 bytes) |
| Peak RSS | 100696064 bytes |
| Cabal drv input | `/nix/store/dgrw15hw4pncxkw40jqi2z80791aygkr-cabal-install-3.17.0.1.drv` |

## Facts

1. Makefile CABAL was flake cabal-install 3.17.0.1, not nixpkgs 3.16.1.0.
2. Stage1 passed `--with-compiler` and `--with-build-compiler` to that binary.
3. Cabal printed `build compiler ghc-9.8.4` / `host compiler ghc-9.8.4`.
4. The 3.16 unrecognized-flag failure did **not** recur.
5. Failure is **Cabal-7107** at `Makefile:601` stage1: in-tree
   `directory-1.3.10.0` conflicts with GHC 9.8.4 installed `hpc-0.7.0.0`
   (needs `directory-1.3.8.5`).
6. Cabal warned the Hackage index is empty / no index-state at
   `2025-10-26T19:17:08Z`.
7. No leftover `nix build .#native-ghc` after exit.
8. `artifacts/native-ghc/manifest.json` is absent.

## Stop

Preserve this evidence and stop for review. Do not start a second
native GHC compile. Do not capture `oracle/expected/0001/`.
