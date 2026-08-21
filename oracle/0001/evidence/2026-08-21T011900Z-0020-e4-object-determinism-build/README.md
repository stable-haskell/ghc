<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 first realization failed (P-DET-OBJECT-DETERMINISM)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `50cdd03` (reviewed mapping from `281da11`), one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/7kfih24kagrz9bkyhqb20s1qzllcd914-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 62.2s. Exit 1.

**Primary failure:** stage1 Cabal `build` is compiled with bootstrap
GHC 9.8.4. The wrapper injected `-fobject-determinism` on every
`build` invocation. GHC 9.8.4 reports
`unrecognised flag: -fobject-determinism` (genapply, ghc-boot-th-next,
ghc-platform, rts-fs, rts-headers). No stage2 objects exist.

This is **not** AC6. Do not run `--rebuild`. Do not treat a failed
stage1 as string-removal or as object-determinism success. Do not add
E5–E7. Preserve E1–E3 evidence. Isolated review is required before a
stage2-only remapping or E5.
