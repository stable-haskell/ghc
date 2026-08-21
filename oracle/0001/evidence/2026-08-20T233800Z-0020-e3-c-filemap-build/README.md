<!-- SPDX-License-Identifier: Apache-2.0 -->
# E3 first realization (P-DET-C-FILEMAP)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `1259b74` (reviewed mapping from `9ea6f83`), one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/rr05gxqd1cwmpyv6yrkvw5v85nyj9zf3-ghc-jvm-native-oracle-9.14.drv`
to
`/nix/store/xikqjf9zw2swy9schmfsspgc5fnzqxm7-ghc-jvm-native-oracle-9.14`.
Network disabled. Wall 2046.5s. Exit 0.

**Plan falsifier not hit on this realization.** `$out/bin/ghc`
`AutoApply.cmm.h` suffixes are the E2 `$out/stage2/store/...` path
(83). Zero `nix-PID-NONCE` / `/nix/var/nix/builds` in `$out/bin/ghc`
or `Paths_Cabal.hi`. Other C suffixes in `$out/bin/ghc` are relative
names (`Schedule.c`, `posix/OSMem.c`, …), not sandbox paths.

**Filemap applied on unstripped C objects.** Debug `libHSrts` archives
and unstripped `cabal-store/.../bin/ghc` contain `/build/source/rts`
(NIX_BUILD_TOP remapped). Nodebug `libHSrts` archives have zero
`/build/source/`. Nix `strip -S` of `$out/bin` removes that DWARF
prefix from the published oracle binary. Makefile echo is pre-wrapper,
so `nix-build.log` does not contain `-optc-ffile-prefix-map`.

This is **not** AC6. A second realization of this exact drv is
required. Do not treat string-removal or a `/build/` remap as AC6.
Do not add E4–E7. Preserve E1/E2 evidence.
