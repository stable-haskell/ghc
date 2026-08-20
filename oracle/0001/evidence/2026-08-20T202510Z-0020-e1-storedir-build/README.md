<!-- SPDX-License-Identifier: Apache-2.0 -->
# E1 first realization (P-DET-STOREDIR)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `dbbac97`, one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/392yiy2v8ji83a41i41wk7np6v9nkc6h-ghc-jvm-native-oracle-9.14.drv`
to
`/nix/store/04anny2204ni8a58ww8f1ic66xiaipqx-ghc-jvm-native-oracle-9.14`.
Network disabled. Wall 1925.2s. Exit 0.

**Primary falsifier hit.** `Paths_Cabal.hi` still contains six
`/nix/var/nix/builds/nix-39331-3375353739/source/_build/stage2/store/...`
install-dir strings. Zero `cabal-store` strings. Cabal configure
`--prefix` used the Makefile STORE_DIR symlink path, not
`$out/cabal-store/stageN`. Do not proceed to E2 without review.
