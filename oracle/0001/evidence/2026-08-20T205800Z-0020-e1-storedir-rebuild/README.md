<!-- SPDX-License-Identifier: Apache-2.0 -->
# E1 `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `dbbac97`, one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/392yiy2v8ji83a41i41wk7np6v9nkc6h-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 1862.5s. Exit 1.

Nix error:

`may not be deterministic: output "/nix/store/04anny2204ni8a58ww8f1ic66xiaipqx-ghc-jvm-native-oracle-9.14" differs`

Check output
`/nix/store/1qrmcaaq0s1gmxdp9mavzcff4brj8rr6-ghc-jvm-native-oracle-9.14`
is not a valid Nix path. Binary SHA-256
`0e260bbd…` vs `9437544e…`.

`Paths_Cabal.hi` still has six nonce store strings
(`nix-39331-3375353739` vs `nix-15955-1533402957`). E1 primary
falsifier holds on both realizations. AC6 of this drv fails.
Do not implement E2 before review.
