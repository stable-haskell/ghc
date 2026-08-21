<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 host-GHC farm `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Failed drvs `7kfih24k` and
`wbjzpip6` are unchanged.

At HEAD `4bfa915` (recipe `54070a9`, review `282137c`), one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/r92vgm4azsixwwzp09hhxgsv4828m5hx-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 2193.8s. Exit 1.

Nix error:

`may not be deterministic: output "/nix/store/0khy52gh7rawsj07182rr04rdq6n2357-ghc-jvm-native-oracle-9.14" differs`

Check output
`/nix/store/rxsnqlz7i2jmn8sga8a1wvrnarw9mmnp-ghc-jvm-native-oracle-9.14`
is not a valid Nix path. Copied to
`.cache/forensics/rxsnqlz7i2jmn8sga8a1wvrnarw9mmnp-ghc-jvm-native-oracle-9.14`.

## Farm mapping held

- Wrap scripts are **byte-identical**. Both exec registered
  `0khy52gh…/cabal-store/stage1/.../bin/ghc -fobject-determinism`.
  Wrap-dir nonce scans are empty. No `--with-hc-pkg`.
- Stage2 Toolchains: host GHC 9.14, build GHC 9.8.4.
- Parent 9.8.4 flag leak remains absent.
- `Paths_Cabal.hi` and published `bin/ghc` have **zero** sandbox nonce
  on both realizations. Both embed registered `0khy52gh` (7 RelBin
  strings); neither embeds check `rxsnqlz7`.

## AC6 of this drv fails

- Binary SHA-256 `a4c9d794…` vs `8f23d3ed…` (both 160999632 bytes;
  first difference offset 1864).
- `Paths_Cabal.hi` SHA-256 `113a959e…` vs `691eaecc…` (10397 vs 10407
  bytes; first difference offset 13 RelBin). ABI/src/iface hashes
  differ.
- `Dummy.hi` (ghc-bignum) first difference offset 13, +2 bytes.

Do not treat wrap-script identity or nonce-free `$out` as AC6.
Do not add E5–E7 before a fresh isolated review. Do not post-process.
Do not complete Goal 0020. Do not unblock Goal 0001.
