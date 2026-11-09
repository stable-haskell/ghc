# ECO-GHCUP — system/archive/POSIX C-FFI slice (WT-5)

Compatibility profile: GHC source `GHC 9.14.1 (pinned oracle yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)`, JSTG `JSTG v2 (ghc-jvm-frontend --jstg-out, -O1 -no-link)`, RTS `ghcjvm-rts-v1`, JVM `Temurin 25.0.3 (major 25)`, machine `aarch64 64-bit`, platform profiles `pure + native (FFM user C-FFI opt-in)`.

## Inputs (pinned, offline)

- `bcprov_jar`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/deps/bcprov-jdk18on-1.83.jar`
- `bootlib_index`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/bootlib.index.json`
- `closure_dir`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure`
- `compiler_jar`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/jvm/ghc-jvm-compiler.jar`
- `frontend`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend`
- `happy_lib_src`: `/nix/store/2xcpznfscp1fcscm1qjm6sfgn1p9zki9-happy-lib-2.1.5-src`
- `happy_src`: `/nix/store/5r2pqc6mab7by03gfd1q3ri90zdjhbb0-happy-2.1.5-src`
- `hsc2hs`: `/nix/store/2z32yqrkxsvwbl6xyr14837yb2mb9avv-hsc2hs-exe-hsc2hs-0.68.10/bin/hsc2hs`
- `hsc2hs_src`: `/nix/store/6cn1xws76dxcz2xvv5jhjbwalb87903y-hsc2hs-0.68.10-src`
- `java`: `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`
- `java_version`: `openjdk version "25.0.3" 2026-04-21 LTS`
- `libiconv_lib`: `/nix/store/wl602np9yz9kw3a9ydpn68nqd63g0xda-libiconv-115.100.1/lib`
- `licenses_dir`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/licenses`
- `native_dir`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/native`
- `oracle_ghc`: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
- `oracle_ghc_version`: `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)`
- `pinned_source`: `/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source`
- `rts_classes`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/jvm/rts`
- `rts_jar`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/jvm/ghc-jvm-rts.jar`
- `tar_tarball`: `/nix/store/ba1pn6cgk3f204rmyk07yl04m76vpc0v-tar-0.7.2.0.tar.gz`
- `unlit`: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/cabal-store/stage2/host/aarch64-apple-darwin/bin/unlit`
- `zlib_tarball`: `/nix/store/vwmzkb4ahs8lgw9b4016kdpaxz2y1pxl-zlib-0.7.1.1.tar.gz`

## Module compilation (.jstg.json / .class)

| unit | kind | attempted | staged .hsc | emitted .jstg.json | status |
|---|---|---|---|---|---|
| ghc-platform-0.1.0.0 | platform-metadata | 1 | 0 | 1 | OK |
| ghc-toolchain-0.1.0.0 | platform-metadata | 3 | 0 | 16 | OK |
| time-1.15 | time-pure | 13 | 1 | 41 | OK |
| time-1.15-ffi | time-ffi | 2 | 1 | 2 | OK |
| tar-0.7.2.0 | archive-pure | 11 | 0 | 11 | OK |
| tar-0.7.2.0-pack | archive-io | 5 | 0 | 0 | FAIL Use -v to see a list of the files searched for.; |; 53 | import System.Directory.OsPath.Streaming (getDirectoryContentsR |
| zlib-0.7.1.1 | archive-pure | 6 | 1 | 6 | OK |
| unix-2.8.8.0 | posix-ffi | 53 | 48 | 53 | OK |
| file-io-0.1.5 | posix-pure | 4 | 0 | 5 | OK |
| directory-1.3.10.0 | posix-ffi | 8 | 2 | 8 | OK |
| process-1.6.29.0 | posix-ffi | 6 | 1 | 6 | OK |
| semaphore-compat-1.0.0 | posix-pure | 1 | 0 | 1 | OK |
| hsc2hs-0.68.10 | build-tool | 8 | 0 | 9 | OK |
| happy-lib-2.1.5 | build-tool | 7 | 0 | 7 | OK autogen: Happy.Paths |

Totals: 14 batches, 128 modules attempted, 166 `.jstg.json` emitted, 372 JVM classes, 608 compiler refusals (unreachable boot bindings stay refused per ADR 0012).

## JVM bytecode probe (`ghcjvm.compiler.Main`)

- ok: `True`, classes: `372`, refusals: `608`
- probe jar sha256: `bf230fda1c94c46dbb4cd5719f567e471342559da5450b16347d2067fb8cfb22`
- refusal samples:
  - `ghc-jvm-compiler: GHC.Internal.Bignum.BigNat: refused GHC.Internal.Bignum.BigNat.bigNatSubWord#: value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc`
  - `ghc-jvm-compiler: GHC.Internal.Bignum.BigNat: refused GHC.Internal.Bignum.BigNat.bigNatSub: value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc-inte`
  - `ghc-jvm-compiler: GHC.Internal.Bignum.Natural: refused GHC.Internal.Bignum.Natural.naturalSub: value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc-i`
  - `ghc-jvm-compiler: GHC.Internal.Bignum.WordArray: refused GHC.Internal.Bignum.WordArray.withNewWordArrayTrimmedMaybe#: value GHC.Internal.Prim.Panic.absentSumFie`
  - `ghc-jvm-compiler: GHC.Internal.Event.Manager: refused GHC.Internal.Event.Manager.step5: call of GHC.Internal.Prim.Panic.absentError from unit ghc-internal, whic`
  - `ghc-jvm-compiler: GHC.Internal.Event.Manager: refused GHC.Internal.Event.Manager.step4: call of GHC.Internal.Prim.Panic.absentError from unit ghc-internal, whic`
  - `ghc-jvm-compiler: GHC.Internal.Event.Manager: refused GHC.Internal.Event.Manager.$wstep: literal rubbish is not supported`
  - `ghc-jvm-compiler: GHC.Internal.Heap.Closures: refused GHC.Internal.Heap.Closures.$w$cshowsPrec: primcall operation aToWordzh`

## Runnable slices (native GHC 9.14 vs Temurin 25, byte-identical)

### ghcup-platform-tar-time

- ok/identical: `True/True`
- stdout sha256: `645efd88f2d6ad1fafa52b94a0b57dc5df2c46d332f871ba6b116d3935111847`
- slice jar sha256: `c0a766f67e2a649a1902e44940c16bae6c00b3d39d8c6dfa2ab57519da65f0dc`
- stdout:
```
platform: aarch64-apple-darwin
tar-entries: 1 tar-bytes: 1024
tar-checksum-ok: True
tar-payload-size: 532
date-2024-02-29-valid: True
days-before-2000: 730119
posix-env-probe: True
posix-file-roundtrip: True
slice: ghcup-platform-tar-time OK
```

### build-tool-hsc2hs-happy

- ok/identical: `True/True`
- stdout sha256: `0de1b61fdc36cd443f00f36a1e2182a71e4383960b0b0e01da60b6f219e9f479`
- slice jar sha256: `df85b9f1c5cd01e96165c24f05ba613951e2d2d04713ae7485b561f4380e625d`
- stdout:
```
hsc2hs-lines: 4
#const SIZEOF_INT = 4
#const MISSING_SYM = <unknown>
#field st_size off :: CInt
plain line
happy-nullable-E: False
happy-first-E: ["num"]
happy-lalr-states: 4
slice: build-tool-hsc2hs-happy OK
```

## C-FFI audit per package

| package | .hs | .hsc | .c | .h | foreign import | foreign export |
|---|---|---|---|---|---|---|
| directory | 41 | 3 | 0 | 1 | 9 | 0 |
| file-io | 11 | 1 | 0 | 0 | 3 | 0 |
| ghc-platform | 1 | 0 | 0 | 0 | 0 | 0 |
| happy-lib | 14 | 0 | 0 | 0 | 0 | 0 |
| hsc2hs | 11 | 0 | 0 | 0 | 2 | 0 |
| process | 12 | 2 | 5 | 3 | 24 | 0 |
| semaphore-compat | 1 | 0 | 0 | 0 | 0 | 0 |
| tar | 25 | 0 | 0 | 0 | 0 | 0 |
| time | 46 | 1 | 1 | 1 | 8 | 0 |
| unix | 26 | 50 | 2 | 2 | 261 | 0 |
| zlib | 11 | 1 | 1 | 1 | 12 | 0 |

Note: `ghcjvm.compiler.Main` has no `--allow-user-c-ffi` CLI flag; the slice flag `--allow-user-c-ffi` sets the JVM system property `-Dghcjvm.allowUserFfi=true` (cf. `Admission.java`, `UpstreamTestsuiteBatchDriver` warm-batch setup). Without it, user C-FFI bindings are refused; with it, reachable user C-FFI test bindings compile while unreachable boot C bindings stay refused.

## Methods (deterministic recipes)

- `.hsc` staging: pinned `hsc2hs` binary (executability-probed; the pin set mixes darwin/linux builds) with source `include/` dirs, oracle configure-output dirs (`HsTimeConfig.h`, `HsUnixConfig.h`, `HsDirectoryConfig.h`, `HsProcessConfig.h`), the RTS include dir, per-package oracle `cabal_macros.h` (`-optP-include` for GHC CPP, `--cflag=-include` for hsc2hs C compiles), plus the pinned zlib C headers for `zlib`.
- `happy` literate sources go through the pinned oracle `unlit`; the Cabal autogen `Happy.Paths` module (version parsed from `happy-lib.cabal`) is synthesized in the standard Cabal shape — recorded per batch under `autogen`.
- Slice links combine the verified 207-doc boot program with the 167-doc testsuite closure minus `GHC.Internal.PrimopWrappers` (its `PromptTag` reference fails `AssembleExecutable` class validation; unreachable from both slices). Slice sources import only linked modules (`Data.ByteString`, `Data.Char`, `Data.List`, `Text.Printf`, `GHC.Internal.System.Environment`, `GHC.Internal.System.IO`).
- Platform specificity: the oracle configure-output headers are aarch64-darwin artifacts; `.hsc` staging results are valid for the pinned darwin examined here and must be re-staged per target triple.

## Upstream ghcup dependency audit

- ghcup sources in `/nix/store`: `none`
- pinned-store dependency hits:
  - aeson: `True`
  - bytestring: `True`
  - containers: `True`
  - curl: `True`
  - directory: `True`
  - filepath: `True`
  - libarchive: `True`
  - mtl: `True`
  - optparse: `True`
  - process: `True`
  - tar: `True`
  - text: `True`
  - time: `True`
  - transformers: `True`
  - unix: `True`
  - vty: `False`
  - yaml: `True`
  - zlib: `True`
- oracle package set:
  - directory-1.3.10.0: `True`
  - file-io-0.1.5: `True`
  - filepath-1.5.4.0: `True`
  - process-1.6.29.0: `True`
  - time-1.15: `True`
  - unix-2.8.8.0: `True`
- upper ghcup deps missing from the oracle package db (store substring hits, where present, are C libs/build plans, not Haskell bindings):
  - aeson: missing
  - async: missing
  - curl-: missing
  - hackage-security: missing
  - libarchive: missing
  - optparse-applicative: missing
  - tar-: missing
  - unordered-containers: missing
  - vector: missing
  - vty: missing
  - yaml: missing
  - zlib-: missing

## Remaining blockers for full ghcup

1. No `ghcup` Haskell sources exist in `/nix/store` (offline pin set); only the dependency stack below it is compiled here.
2. Upper Haskell bindings absent from the oracle package db: `aeson, async, curl-, hackage-security, libarchive, optparse-applicative, tar-, unordered-containers, vector, vty, yaml, zlib-`; ghcup's YAML catalog parsing (`yaml`), downloader interface (`curl`), CLI parsing (`optparse-applicative`), JSON metadata (`aeson`), and TUI (`vty`) cannot link against this package set.
3. `terminfo` is present in the oracle but no `vty` Haskell package; terminal UI stays out of the slice.
4. `tar-0.7.2.0` pack/entry IO modules require `directory-ospath-streaming` (hidden); only the pure read/check/index core compiles here.
5. `zlib`/`unix`/`directory`/`process` C-FFI modules compile here to `.jstg.json`/`.class` under the user-C-FFI opt-in; linking them into executables additionally needs native companion libraries (`libz`, `libc`), and unreachable boot C bindings stay refused by design.
6. The `happy` executable driver (`app/Main.lhs`), the GLR backend, and `hsc2hs` cross-compilation modes are outside the batch (the LALR library module itself compiles); slice B models the template-expansion/table-generation workflow.

## Reproduce

```
python3 scripts/eco_ghcup.py --mode full --work /tmp/eco-ghcup-work
pytest tests/test_eco_ghcup.py
```
