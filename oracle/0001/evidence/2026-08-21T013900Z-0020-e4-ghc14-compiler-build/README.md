<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 GHC 9.14 `--with-compiler` remapping failed at stage2

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Failed drv `7kfih24k` is unchanged.

At HEAD `28b5d5e` (reviewed remapping from `4d1ef9c`), one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/wbjzpip6hgalky8lcviv2hfx20mmb5fn-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 1348.9s. Exit 1.

**Stage1 succeeded.** Bootstrap GHC 9.8.4 no longer received
`-fobject-determinism`.

**Stage2 failed.** The Cabal invocation uses `--with-compiler` =
stage1 GHC 9.14 **and** `--with-build-compiler` = GHC 9.8.4.
`--ghc-options -fobject-determinism` still reaches `build:` units
(`Cabal-syntax-3.17.0.0`, `genprimopcode-0.1`). GHC 9.8.4 reports
`unrecognised flag: -fobject-determinism`. Object falsifier not
evaluated. AC6 not run.

Do not treat this as AC6. Do not add E5–E7. Isolated review is
required before E5 or a further remapping.
