# ECO-GHCUP — system/archive/POSIX C-FFI slice (WT-5)

Compatibility profile: GHC source `GHC 9.14.1 (pinned oracle yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)`, JSTG `jstg-2.2-draft`, RTS `ghc-jvm-rts-0.4-draft`, JVM `Temurin 25.0.3 (major 25)`, machine `aarch64 64-bit`, platform profiles `pure + native (FFM user C-FFI opt-in)`.
Exact ABI strings: ghc_source_profile `stable-ghc-9.14`, jstg_abi `jstg-2.2-draft`, rts_abi `ghc-jvm-rts-0.4-draft`, jvm_version `25`, machine_model `64-bit`.

## Inputs (pinned, offline)

- `bcprov_jar`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/deps/bcprov-jdk18on-1.83.jar`
- `bootlib_index`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/bootlib.index.json`
- `closure_dir`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure`
- `compiler_jar`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/jvm/ghc-jvm-compiler.jar`
- `frontend`: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend`
- `ghc_pkg`: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/e4-host-ghc/bin/ghc-pkg`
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
| time-1.15-ffi | time-ffi | 1 | 0 | 1 | OK |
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

Totals: 14 batches, 127 modules attempted, 165 `.jstg.json` emitted, 372 JVM classes (`207` boot + `165` ecosystem), 604 refused bindings (`590` ecosystem + `14` boot, by `.link.json` audit).

## JVM bytecode probe (`ghcjvm.compiler.Main`)

- ok: `True`, classes: `372` (boot `207`, ecosystem `165`), refusals: `604` (ecosystem `590`, boot `14`), admitted bindings: `17361` ecosystem + `55930` boot
- probe jar sha256: `e9f5e231464c2b1a92504b6fedb9447411e9445812c4bc153906e41bc61acbb1`
- refusal samples (unit: binding: reason):
  - `directory-1.3.10.0: System.Directory.getExecSearchPath2: call of System.OsString.Encoding.Internal.decodeWithBasePosix2 from unit os-string-2.0.8, which is not in the program`
  - `directory-1.3.10.0: System.Directory.withCurrentDirectory1: value Data.ByteString.Short.Internal.packCStringLen1 from unit bytestring-0.12.2.0 is not in the program`
  - `directory-1.3.10.0: System.Directory.getTemporaryDirectory1: call of System.OsString.Encoding.Internal.decodeWithBasePosix1 from unit os-string-2.0.8, which is not in the program`
  - `file-io-0.1.5: System.File.OsPath.Internal.any_: call of Data.ByteString.Short.Internal.any from unit bytestring-0.12.2.0, which is not in the program`
  - `file-io-0.1.5: System.File.OsPath.Internal.addFilePathToIOError: call of System.OsString.Encoding.Internal.decodeWithBasePosix2 from unit os-string-2.0.8, which is not in the program`
  - `file-io-0.1.5: System.File.OsPath.Internal.readFile1: value Data.ByteString.Lazy.getContents2 from unit bytestring-0.12.2.0 is not in the program`
  - `ghc-internal: GHC.Internal.Bignum.BigNat.bigNatSubWord#: value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc-internal is not in the program`
  - `ghc-internal: GHC.Internal.Bignum.BigNat.bigNatSub: value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc-internal is not in the program`

## Per-package admission/refusal accounting (`.link.json` audit)

Every `.link.json` manifest in the probe JAR is parsed: bindings with `kind == "refused"` count as refusals (with their `refusal` reason); every other binding counts as admitted. Refused bindings are unreachable from the probe entry points — overwhelmingly because a dependency is not in the program (e.g. `filepath`, `os-string`, `bytestring` or `containers` internals), not because of unreachable boot bindings: the boot set contributes only `14` refusals.

| unit | package | scope | manifests | admitted bindings | refused bindings |
|---|---|---|---|---|---|
| directory-1.3.10.0 | directory | ecosystem | 8 | 973 | 104 |
| file-io-0.1.5 | file-io | ecosystem | 5 | 195 | 19 |
| ghc-internal | ghc-internal | boot/base | 207 | 55930 | 14 |
| ghc-platform-0.1.0.0 | ghc-platform | ecosystem | 1 | 716 | 0 |
| ghc-toolchain-0.1.0.0 | ghc-toolchain | ecosystem | 16 | 2031 | 31 |
| happy-lib-2.1.5 | happy-lib | ecosystem | 7 | 586 | 17 |
| hsc2hs-0.68.10 | hsc2hs | ecosystem | 9 | 1694 | 10 |
| process-1.6.29.0 | process | ecosystem | 6 | 590 | 0 |
| semaphore-compat-1.0.0 | semaphore-compat | ecosystem | 1 | 103 | 4 |
| tar-0.7.2.0 | tar | ecosystem | 11 | 1341 | 114 |
| time-1.15 | time | ecosystem | 41 | 4161 | 185 |
| time-1.15-ffi | time | ecosystem | 1 | 33 | 0 |
| unix-2.8.8.0 | unix | ecosystem | 53 | 3942 | 76 |
| zlib-0.7.1.1 | zlib | ecosystem | 6 | 996 | 30 |

- top refusal reasons, `directory-1.3.10.0` (104 refused / 973 admitted):
  - `42x` `value Data.ByteString.Short.Internal.packCStringLen1 from unit bytestring-0.12.2.0 is not in the program`
  - `10x` `value Data.ByteString.Short.Internal.empty from unit bytestring-0.12.2.0 is not in the program`
  - `6x` `call of System.OsString.Encoding.Internal.decodeWithBasePosix2 from unit os-string-2.0.8, which is not in the program`
  - `6x` `call of System.OsString.Posix.decodeWith from unit os-string-2.0.8, which is not in the program`
  - `4x` `call of System.OsString.Encoding.Internal.decodeWithBasePosix1 from unit os-string-2.0.8, which is not in the program`
- top refusal reasons, `file-io-0.1.5` (19 refused / 195 admitted):
  - `4x` `call of Data.ByteString.Lazy.appendFile2 from unit bytestring-0.12.2.0, which is not in the program`
  - `4x` `call of Data.ByteString.appendFile2 from unit bytestring-0.12.2.0, which is not in the program`
  - `2x` `call of System.OsString.Encoding.Internal.decodeWithBasePosix2 from unit os-string-2.0.8, which is not in the program`
  - `2x` `value Data.ByteString.Lazy.getContents2 from unit bytestring-0.12.2.0 is not in the program`
  - `2x` `value Data.ByteString.getContents2 from unit bytestring-0.12.2.0 is not in the program`
- top refusal reasons, `ghc-internal` (14 refused / 55930 admitted):
  - `4x` `value GHC.Internal.Prim.Panic.absentSumFieldError from unit ghc-internal is not in the program`
  - `2x` `call of GHC.Internal.Prim.Panic.absentError from unit ghc-internal, which is not in the program`
  - `2x` `zero-width argument in an unknown/surplus application is not lowered (void arity, ADR pending)`
  - `1x` `literal rubbish is not supported`
  - `1x` `primcall operation aToWordzh`
- top refusal reasons, `ghc-toolchain-0.1.0.0` (31 refused / 2031 admitted):
  - `12x` `value System.FilePath.Posix.isPathSeparator from unit filepath-1.5.4.0 is not in the program`
  - `9x` `call of System.FilePath.Posix.addExtension from unit filepath-1.5.4.0, which is not in the program`
  - `2x` `call of System.FilePath.Posix.combine from unit filepath-1.5.4.0, which is not in the program`
  - `1x` `call of Data.Text.IO.readFile1 from unit text-2.1.3, which is not in the program`
  - `1x` `call of System.FilePath.Posix.normalise from unit filepath-1.5.4.0, which is not in the program`
- top refusal reasons, `happy-lib-2.1.5` (17 refused / 586 admitted):
  - `2x` `call of Data.IntSet.Internal.difference from unit containers-0.8, which is not in the program`
  - `2x` `call of Data.IntSet.Internal.toAscList from unit containers-0.8, which is not in the program`
  - `2x` `call of Data.IntSet.Internal.union from unit containers-0.8, which is not in the program`
  - `1x` `call of Control.Monad.Trans.Reader.$fMonadReaderT from unit transformers-0.6.1.2, which is not in the program`
  - `1x` `call of Data.IntSet.Internal.delete from unit containers-0.8, which is not in the program`
- top refusal reasons, `hsc2hs-0.68.10` (10 refused / 1694 admitted):
  - `4x` `call of Data.Sequence.Internal.viewl from unit containers-0.8, which is not in the program`
  - `1x` `call of Data.Sequence.Internal.$fEq1Seq_$cfoldr1 from unit containers-0.8, which is not in the program`
  - `1x` `call of Data.Sequence.Internal.$fIsListSeq_mkTree from unit containers-0.8, which is not in the program`
  - `1x` `call of System.FilePath.Posix.$wgo2 from unit filepath-1.5.4.0, which is not in the program`
  - `1x` `call of System.FilePath.Posix.normalise from unit filepath-1.5.4.0, which is not in the program`
- top refusal reasons, `semaphore-compat-1.0.0` (4 refused / 103 admitted):
  - `2x` `value Control.Monad.Catch.$fMonadCatchIO from unit exceptions-0.10.11 is not in the program`
  - `1x` `call of Control.Monad.Catch.$w$cgeneralBracket1 from unit exceptions-0.10.11, which is not in the program`
  - `1x` `value Control.Monad.Catch.$fMonadThrowIO2 from unit exceptions-0.10.11 is not in the program`
- top refusal reasons, `tar-0.7.2.0` (114 refused / 1341 admitted):
  - `6x` `value Data.ByteString.Internal.Type.$fEqByteString from unit bytestring-0.12.2.0 is not in the program`
  - `5x` `call of Data.IntMap.Internal.$wgo from unit containers-0.8, which is not in the program`
  - `5x` `value Data.ByteString.Short.Internal.packCStringLen1 from unit bytestring-0.12.2.0 is not in the program`
  - `4x` `call of Data.ByteString.Internal.Type.$wcompareBytes from unit bytestring-0.12.2.0, which is not in the program`
  - `4x` `value Data.Array.Base.$fIArrayUArrayWord32 from unit array-0.5.8.0 is not in the program`
- top refusal reasons, `time-1.15` (185 refused / 4161 admitted):
  - `70x` `value Data.Fixed.$fHasResolutionTYPEE12_$cresolution from unit base-4.22.0.0 is not in the program`
  - `27x` `call of GHC.Internal.TH.Syntax.$p1Quote from unit ghc-internal, which is not in the program`
  - `15x` `call of Data.Fixed.$wdivMod' from unit base-4.22.0.0, which is not in the program`
  - `13x` `value Data.Fixed.$fHasResolutionTYPEE5 from unit base-4.22.0.0 is not in the program`
  - `8x` `call of Data.Fixed.mod' from unit base-4.22.0.0, which is not in the program`
- top refusal reasons, `unix-2.8.8.0` (76 refused / 3942 admitted):
  - `15x` `call of Data.ByteString.$wpackCStringLen from unit bytestring-0.12.2.0, which is not in the program`
  - `9x` `call of Data.ByteString.Internal.Type.unpackChars from unit bytestring-0.12.2.0, which is not in the program`
  - `5x` `call of Data.ByteString.Internal.Type.$wunpackAppendCharsLazy from unit bytestring-0.12.2.0, which is not in the program`
  - `5x` `value Data.Fixed.$fHasResolutionTYPEE12_$cresolution from unit base-4.22.0.0 is not in the program`
  - `4x` `value Data.ByteString.Short.Internal.append1 from unit bytestring-0.12.2.0 is not in the program`
- top refusal reasons, `zlib-0.7.1.1` (30 refused / 996 admitted):
  - `6x` `value Data.ByteString.Internal.Type.empty from unit bytestring-0.12.2.0 is not in the program`
  - `4x` `call of Data.ByteString.Internal.Type.$wcompareBytes from unit bytestring-0.12.2.0, which is not in the program`
  - `4x` `call of Data.ByteString.moduleError from unit bytestring-0.12.2.0, which is not in the program`
  - `3x` `value Data.ByteString.Internal.Type.nullForeignPtr from unit bytestring-0.12.2.0 is not in the program`
  - `2x` `call of Data.ByteString.errorEmptyList from unit bytestring-0.12.2.0, which is not in the program`

## Runnable slices (native GHC 9.14 vs Temurin 25, byte-identical)

### ghcup-platform-tar-time

- ok/identical: `True/True`
- directly imported & executed ecosystem modules (verified refs in the compiled slice `Main.jstg.json`):
  - `ghc-platform-0.1.0.0 :: GHC.Platform.ArchOS`
  - `tar-0.7.2.0 :: Codec.Archive.Tar.Types`
  - `time-1.15 :: Data.Time.Calendar.Gregorian`
  - `time-1.15 :: Data.Time.Calendar.MonthDay`
  - `time-1.15 :: Data.Time.Calendar.OrdinalDate`
- link inputs: `207` boot + `166` closure + `165` ecosystem docs
- stdout sha256: `6eaf5f21be0dd23f615ac545a2af959a445b372d500e4fc21b5e6e54d66b75e3`
- slice jar sha256: `a33c4f9dea3f4311e25f65868544f99ca8e84677b3f123221cca27dee6b3df5d`
- stdout:
```
platform: ArchOS {archOS_arch = ArchAArch64, archOS_OS = OSDarwin}
day-2000-mjd: 51544
gregorian-roundtrip: (2000,1,1)
feb29-2024-valid: Just 2024-02-29
add100: (2000,4,10)
tar-perms: [420,493,493,511]
tar-formats: [V7Format,UstarFormat,GnuFormat]
tar-ustar-ne-gnu: True
posix-env-probe: True
posix-file-roundtrip: True
slice: ghcup-platform-tar-time OK
```

### build-tool-hsc2hs-happy

- ok/identical: `True/True`
- directly imported & executed ecosystem modules (verified refs in the compiled slice `Main.jstg.json`):
  - `happy-lib-2.1.5 :: Happy.Backend.LALR`
  - `happy-lib-2.1.5 :: Happy.Grammar`
- link inputs: `207` boot + `166` closure + `165` ecosystem docs
- stdout sha256: `c7d4923ce1c763f981748f80273158258ecfa325775bd022df60074714e1c439`
- slice jar sha256: `a2b6575a324d00d671abdd201256cbea4384bb371954280bf3be7d0304bca0d7`
- stdout:
```
happy-tokens: [MkName {getName = 4},MkName {getName = 1},MkName {getName = 3},MkName {getName = 0}]
happy-error-ne-dummy: True
lalr-magic-plain: happyParser
lalr-magic-name: fooFooX
lalr-imports-lines: 18
lalr-defines-lines: 1
hsc2hs-empty-mode: use-config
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
- Slice links combine the verified boot program (`207` docs) with the testsuite closure (`166` docs) minus `GHC.Internal.PrimopWrappers` (its `PromptTag` reference fails `AssembleExecutable` class validation; unreachable from both slices), plus the freshly compiled ecosystem documents (`165` docs). The slice frontend resolves ecosystem imports (`tar`, `happy-lib`, `hsc2hs`) against the ecosystem package db (`/tmp/eco-ghcup-full/eco-pkgdb`; packages `happy-lib-2.1.5, hsc2hs-0.68.10, tar-0.7.2.0, zlib-0.7.1.1`) so the link uses the compiled `.jstg.json` documents with real unit ids; slice A additionally imports installed `ghc-platform`/`time`, and each native oracle build compiles the same sources from the pinned trees (`-i` tar sources, merged happy tree, hsc2hs sources) for byte-identical stdout.
- Per-batch object dirs (`work/obj/<unit>`) keep `.hi` files hermetic: the failed `tar-pack` batch previously overwrote the successful `tar` batch's `.hi` files with the wrong `-this-unit-id`. The flat `.jstg.json` output dir is cleared at the start of every compile run so stale documents never linger.
- Slice B imports `Flags` (hsc2hs) in source; the frontend discharges the `emptyMode` case at compile time (no hsc2hs value references remain in the compiled slice `Main`), while the hsc2hs documents stay linked in the program. `tar` path entry points (`toTarPath`, `Read.read`) stay refused because `filepath` and `transformers`-`State` are absent from the link closure; slice A executes the admitted permission/format constants and the `Format` `Eq` instance instead.
- Subprocess isolation: every child process runs with a minimal allowlisted environment (`PATH`, `HOME`, `TMPDIR`, `LANG`, `LC_ALL`, `JAVA_HOME`, `GHC_PACKAGE_PATH`), its own process group (`start_new_session`), a bounded timeout with process-group `SIGKILL` cleanup, and an output size cap. Slice stdout is compared and hashed as raw bytes (no newline normalization).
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
python3 scripts/eco_ghcup.py --mode full --allow-user-c-ffi --work /tmp/eco-ghcup-work
python3 -m unittest discover -s tests -p "test_eco_ghcup.py" -v
```
