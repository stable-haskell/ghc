<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-install 3.17.0.1 offline bootstrap failure

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was not edited.
No second Cabal-tool build. No native GHC build. Not an oracle.

## Command

At HEAD `279ce90583861374cc51f0b7f5dff5390b337344`:

```text
nix build .#cabal-install-317 -L --max-jobs 1 --cores 4 --offline
```

Hashed bootstrap-sources were prefetched first
(`/nix/store/h9akixgc2zw7g60h8ijk33p4ba60nmyg-cabal-317-bootstrap-sources`).

| Item | Value |
|---|---|
| Started | `2026-08-20T12:44:50Z` |
| Ended | `2026-08-20T12:46:18Z` |
| Exit | 1 |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/4fb4s8037mz79mzag0dhs76272g04a2k-cabal-install-3.17.0.1.drv` |
| `nix-store --query --hash` | `sha256:1i61c593hcsj34xmv23g53r2n0glsdyf3rqldiwgcwcz85clb2i7` |
| drv file SHA-256 | `c5baeff5891447f2da879a1c968dbf1f51c2391ee1252f5ef9009adc279c4e82` |
| Log SHA-256 | `8b4935b4afb5ea0e5742cceaf79fbb923919ea216305e6fcc4c80e3be6096ebc` (12526 bytes) |

## Facts

1. GHC 9.8.4 builtins in `linux-9.8.4.json` matched `ghc-pkg describe`.
2. Bootstrap unpacked the hashed source archive (no Hackage index refresh).
3. Failure is **alex-3.5.3.0** `exe:alex`:
   `Module 'Paths_alex' does not export 'getDataDir'` (`src/Main.hs:24`).
4. Setup for alex was compiled with GHC 9.8.4 (`Cabal-3.10.3.0` is on that compiler).
5. No leftover `nix-build` / bootstrap process after exit.
6. `artifacts/cabal-install-317/manifest.json` is absent.

## Stop

Goal 0020 two-attempt / failure rule: preserve this evidence and stop
for review. Do not start a second Cabal-tool compile. Do not edit the
native GHC recipe. Do not capture `oracle/expected/0001/`.
