<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal Paths_* prefix bind (configure-time, no post-process)

Goal 0020 stays **active**. This note does **not** edit the derivation.

## FACT: why Paths_* embed the private build prefix

`Distribution.Simple.Build.PathsModule.generatePathsModule` sets

```
absolute = hasLibs pkg_descr || isNothing flat_bindirrel || not supportsRelocatableProgs
```

Libraries have `hasLibs = True`, so `absolute` is always true.
Relocatable Paths exist only for Windows executables.

When `absolute` is true, the generated module bakes
`absoluteInstallCommandDirs` strings: `prefix`, `bindir`, `libdir`,
`dynlibdir`, `datadir`, `libexecdir`, `sysconfdir`.

cabal-install v2 store layout does **not** honour user `install-dirs`
/`--prefix` for store-installed libraries.
`computeInstallDirs` sets `pkgroot = takeDirectory (storePackageDBPath ...)`
which is `storeDirectory stage toolchain`
= `$store-dir/<stage>/<toolchain>`
(`defaultStoreDirLayout` in `DistDirLayout.hs`).

The rebuild log matches that:

```
--store-dir /nix/var/nix/builds/nix-41031-19990418/source/_build/stage2/store
[runConfigureScript] arg = --prefix=/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2/store/host/aarch64-apple-darwin
```

Makefile:

```
STORE_DIR = $(STAGE_DIR)/store
CABAL_BUILD ... --store-dir $(CURDIR)/$(STORE_DIR)
```

`CURDIR` in this Darwin Nix sandbox is
`/nix/var/nix/builds/nix-PID-NONCE/source`.

`--show-iface` of `Paths_Cabal.hi` after replacing only the two `$out`
store prefixes still contains those six directory strings under
`/nix/var/nix/builds/nix-PID-NONCE/source/_build/stage2/store/host/aarch64-apple-darwin/{bin,lib,...}`.
`src hash` and `ABI hash` also differ, as expected for different
source literals. Pretty-print dumps differ by 6 bytes (39319 vs
39313): one extra nonce character (19 vs 18) in each of the six
directory CStrings. Raw `.hi` sizes differ by 8 (10126 vs 10118)
because RelBin/ULEB encoding also moves.

## FACT: how to set the prefix at configure/build time

Without post-processing `$out` and without patching the GHC Makefile:

1. Make `--store-dir` itself a nonce-free absolute path. `$out` is
   known in the Nix builder and is identical across rebuilds of the
   same input-addressed drv. A cabal wrapper (already used in
   `native-ghc.nix`) can rewrite the `--store-dir` argument that the
   Makefile concatenates as `$(CURDIR)/$(STORE_DIR)`.
2. There is **no** Cabal switch that emits relative Paths for
   libraries. `--enable-relocatable` does not apply (`hasLibs`).
3. `cabal.project` `install-dirs prefix:` does **not** override the
   store pkgroot (`computeInstallDirs` ignores it).
4. Passing a second `--prefix=$out` on `cabal build` is not shown to
   override `runConfigureScript --prefix=$store-dir/...` in this log.

So the configure-time lever is **the store-dir path**, not a later
rewrite of generated `Paths_*.hs`.

## Independent path class (not Paths_*)

`bin/ghc` also embeds `--builddir` paths:

```
source/_build/stage2/build/host/aarch64-apple-darwin/ghc-9.14/build/GHC/Cmm/Parser.hs
```

Makefile: `--builddir $(CURDIR)/$(STAGE_DIR)`. That is **not**
store-dir. A store-dir rewrite does not by itself rewrite Parser.hs
`__FILE__`/srcspan strings. RTS `AutoApply.cmm.h` strings **are**
under store-dir (`.../store/host/.../lib/rts-1.0.3/include/...`).
