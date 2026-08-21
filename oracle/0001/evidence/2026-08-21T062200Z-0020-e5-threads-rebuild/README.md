<!-- SPDX-License-Identifier: Apache-2.0 -->
# E5 P-DET-THREADS `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Failed drvs `7kfih24k`,
`wbjzpip6`, and farm AC6 `r92vgm4a`/`rxsnqlz7` are unchanged.

At HEAD `46de474` (recipe `e1c7d5f`, review-96), one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/0qpldaycnz8x9lych91rhbvlp35gwppw-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 2455.1s. Exit 1. `THREADS=1`.
`enableParallelBuilding = false`.

Nix error:

`may not be deterministic: output "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14" differs`

Check output
`/nix/store/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14`
is not a valid Nix path. Copied to
`.cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14`.

## Farm mapping and E5 settings held

- Wrap scripts are **byte-identical**. Both exec registered
  `llniv2pm…/cabal-store/stage1/.../bin/ghc -fobject-determinism`.
  Wrap-dir nonce scans are empty. No `--with-hc-pkg`. No shared CLI
  `--ghc-options -fobject-determinism`.
- Stage2 Toolchains: host GHC 9.14 via `$out/e4-host-ghc/bin/ghc`,
  build GHC 9.8.4.
- `cabal.project.common` `-j` was not removed.
- `Paths_Cabal.hi` and published `bin/ghc` have **zero** sandbox nonce
  on both realizations. Both embed registered `llniv2pm` (7 RelBin
  strings); neither embeds check `9zx9g6p3`.

## AC6 of this drv fails

Exact hash equality only. It did not hold.

- Binary SHA-256 `775adac5…` vs `6ec02fac…` (both 160999632 bytes;
  first difference offset 1864).
- `Paths_Cabal.hi` SHA-256 `6241cc1d…` vs `4b9ba6d3…` (10397 vs 10395
  bytes; first difference offset 13 RelBin). ABI/src/iface/flags
  hashes differ.
- `Dummy.hi` (ghc-bignum) first difference offset 13, −2 bytes
  (850 vs 848). Dummy ABI hash matches; raw bytes do not.

Do not treat wrap-script identity, nonce-free `$out`, or `THREADS=1`
as AC6. Do not add E6–E7 before a fresh isolated review. Do not
post-process. Do not complete Goal 0020. Do not unblock Goal 0001.
