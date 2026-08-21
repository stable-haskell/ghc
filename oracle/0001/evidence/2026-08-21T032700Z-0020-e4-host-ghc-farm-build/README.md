<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 first realization succeeded (P-DET-HOST-GHC-FARM)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Failed drvs `7kfih24k` and
`wbjzpip6` are unchanged.

At HEAD `54070a9` (reviewed mapping from `282137c`), one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/r92vgm4azsixwwzp09hhxgsv4828m5hx-ghc-jvm-native-oracle-9.14.drv`
to
`/nix/store/0khy52gh7rawsj07182rr04rdq6n2357-ghc-jvm-native-oracle-9.14`.
Network disabled. Wall 2609.7s. Exit 0.

## Cabal tool selection

- Stage1 Toolchains: host **ghc-9.8.4**, build **ghc-9.8.4**.
- Stage2 Toolchains: host **ghc-9.14**, build **ghc-9.8.4**.
- Stage2 configure: `checking for ghc... $out/e4-host-ghc/bin/ghc`.
- Makefile stage2 still prints given GHC1 (`_build/stage1/store/.../bin/ghc`).
  The wrapper rewrites `--with-compiler` to the wrap ghc internally.
- No `--with-hc-pkg` / `--with-build-hc-pkg` in the log.
- Wrap dir siblings: `deriveConstants genapply genprimopcode ghc-pkg
  ghc-toolchain-bin hsc2hs unlit`. `ghc-pkg` is wrap-adjacent and
  realpath's onto `$out/cabal-store/stage1/.../bin/ghc-pkg`.
- Parent falsifiers `build:Cabal-syntax-3.17.0.0` and
  `build:genprimopcode` **completed**. No
  `ghc-9.8.4: unrecognised flag: -fobject-determinism`.

## Nonce

Wrap-dir nonce scan is empty. Wrap script exec's
`$out/cabal-store/stage1/.../bin/ghc -fobject-determinism` (no
`/nix/var/nix/builds/`). Nix fixup rewrote `#!/bin/sh` to store bash
and made sibling symlinks relative; both targets stay under `$out`.
`$out/bin/ghc` and `Paths_Cabal.hi` have zero sandbox nonce.

## Not AC6

A second realization of **this exact drv** is still required.
Do not treat first-realization success as AC6. Do not add E5–E7.
Do not post-process. Do not complete Goal 0020. Do not unblock Goal 0001.
