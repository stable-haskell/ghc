<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-install 3.17.0.1 offline bootstrap success (P-ALEX-TOOL)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was **not** edited.
This is a cabal-install **tool** bind, not a native GHC oracle bind.

## Command

At HEAD `049db669531f780c23b1789e3202354c060e8e07`:

```text
nix build .#cabal-install-317 -L --max-jobs 1 --cores 4 --offline --out-link .cache/cabal-install-317
```

Hashed bootstrap-sources were prefetched first
(`/nix/store/0d9j4h0mh42yc6n5qzwm1v6kfai0m3la-cabal-317-bootstrap-sources`).
Pinned nixpkgs alex 3.5.4.2 was realized first
(`/nix/store/i1p1nlqigci0rd7ibgakk3bw1ls4qy8z-alex-3.5.4.2`).

| Item | Value |
|---|---|
| Started | `2026-08-20T13:20:44Z` |
| Ended | `2026-08-20T13:33:05Z` |
| Exit | 0 |
| Network | disabled (`--offline`) |
| Derivation | `/nix/store/dgrw15hw4pncxkw40jqi2z80791aygkr-cabal-install-3.17.0.1.drv` |
| `nix-store --query --hash` (drv) | `sha256:03dkg13cmib42d5xwhvs7jd0sxvm7z6945mf0c62na7bx0xyysiy` |
| drv file SHA-256 | `ee0fdffc1ee29a1eae7b0fb2a388af317deffe1127ef82fb9da954ea6d04ef4d` |
| Output | `/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1` |
| Output NAR hash | `sha256:03k8ba38qwj9d4bk4mgpjjpk3l9hy8j6w8whsyk2v5djwm8bj5sa` |
| Binary SHA-256 | `874c094db690e4ffac8d70af992f9ede8fc07d0b4b2aa217a46065ddb641a28e` (89478016 bytes) |
| Runtime closure fingerprint | `9cc8418843634313d367e8d730844e9b9120bfc6406af6883b2e873304a55ff8` |
| Log SHA-256 | `b230e23e0bafe4a5806699b26361028ce6fc3b9be77093994a8370ebd607f238` (404782 bytes) |
| buildPhase | 12 minutes 11 seconds |

## Facts

1. `cabal --numeric-version` is `3.17.0.1`.
2. `cabal --version` reports `cabal-install version 3.17.0.1` compiled using Cabal 3.17.0.1.
3. `cabal build --help` lists `--with-compiler=PATH` and `--with-build-compiler=PATH`.
4. First compiled unit is `lib:Cabal-syntax`, not `exe:alex`.
5. Setup configure uses GHC-bundled `--with-hsc2hs=.../hsc2hs-ghc-9.8.4`.
6. Filtered plan skipped `exe:alex` 3.5.3.0 and `exe:hsc2hs` 0.68.10.
7. No leftover `nix build .#cabal-install-317` / `bootstrap.py` after exit.
8. Artifact manifest: `artifacts/cabal-install-317/manifest.json`.
9. The log still contains `getDataDir` only as Cabal-3.10 nixpkgs
   Paths deprecation warnings on `Paths_Cabal.version` imports. There
   is no `does not export getDataDir` compile error. `exe:alex` was
   not built.

## Stop

Do not edit `nix/native-ghc.nix` until a fresh isolated read-only
provenance review of this cabal-install-317 closure passes. Do not
start a native GHC build. Do not capture `oracle/expected/0001/`.
