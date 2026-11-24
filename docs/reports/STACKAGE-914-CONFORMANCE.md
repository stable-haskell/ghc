# Stackage 9.14 Conformance Campaign

Snapshot: stackage-914 (nightly-2026-11-22)
Compiler: ghc-9.12.4 native oracle; target native-oracle-9.14+jvm-temurin-25+jvm-graalvm-25
Artifact ABI: artifact-abi-v5; seeds seed-42
Native legs passed: 30/31 (target JVM legs: available (temurin+graalvm))
Temurin 25 legs passed: 13 (GraalVM 25 legs: available)
GraalVM 25 legs passed: 13/45
CAS cache: 0 hits / 71 misses (ArtifactABI artifact-abi-v5 + MstgCasHasher build/test keys)

## Verdict taxonomy

pass-exact, pass-normalized, test-failure-parity, compile-failure:<bucket>,
semantic-mismatch:<detail>, timeout. Upstream suites are always preferred;
DriverSuite rows are bundled standalone drivers (origin=driver).

## Per-package results

| package | version | profile | wave | build | suite | origin | verdict |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Diff | 1.0.2 | pure | 2 | built | diff-tests-driver | driver | compile-failure:driver-compile:missing-module-dep |
| Glob | 0.10.2 | unknown | 6 | missing-sdist:pure:pure Haskell | - | - | - |
| HUnit | 1.6.2.0 | pure | 1 | build-failed:ghc-compile-failure:[1 of 5] Compiling Test.HUnit.Lang  ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/HUnit-1.6.2.0/src/Test/HUnit/Lang.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/HUnit-1.6.2.0/Test/HUnit/La | - | - | - |
| QuickCheck | 2.17.1.0 | pure-th | 3 | build-failed:ghc-compile-failure:
<no location info>: warning: [GHC-98887]
    -XGeneralizedNewtypeDeriving is not allowed in Safe Haskell; ignoring -XGeneralizedNewtypeDeriving

/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/Quic | - | - | - |
| ansi-terminal | 1.1.5 | pure | 2 | build-failed:ghc-compile-failure:[1 of 2] Compiling System.Console.ANSI.Internal ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/ansi-terminal-1.1.5/unix/System/Console/ANSI/Internal.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/b | - | - | - |
| ansi-terminal-types | 1.1.3 | unknown | 1 | missing-sdist:pure:pure Haskell | - | - | - |
| ansi-wl-pprint | 1.1.1 | unknown | 7 | missing-sdist:pure:pure Haskell | - | - | - |
| array | 0.5.8.0 | c-ffi | 0 | built | driver | driver | compile-failure:jvm-native-code-unsupported |
| atomic-counter | 0.1.2.4 | pure | 0 | built | test | unresolved | compile-failure:missing-deps:QuickCheck,async,tasty,tasty-quickcheck |
| base-compat | 0.14.1 | unknown | 0 | missing-sdist:posix-unix:depends: unix | - | - | - |
| base-orphans | 0.9.4 | pure | 0 | built | spec | unresolved | compile-failure:missing-deps:QuickCheck,hspec |
| base16-bytestring | 1.0.2.0 | pure | 2 | built | test-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| base64-bytestring | 1.2.1.0 | pure | 2 | built | test-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | 0.8.9.3 | c-ffi | 2 | built | qc-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | 0.8.9.3 | c-ffi | 2 | built | read-write-file-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| bytestring | 0.12.2.0 | c-ffi | 1 | built | bytestring-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| call-stack | 0.4.0 | pure | 0 | built | spec | unresolved | compile-failure:missing-deps:nanospec |
| code-page | 0.2.1 | unknown | 0 | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - | - |
| colour | 2.3.7 | unknown | 0 | missing-sdist:pure:pure Haskell | - | - | - |
| containers | 0.8 | pure-th | 1 | built | driver | driver | pass-exact |
| deepseq | 1.5.1.0 | pure | 0 | built | test | upstream | semantic-mismatch:native-exit=0 target-exit=4 |
| deepseq | 1.5.1.0 | pure | 0 | built | driver | driver | pass-exact |
| directory | 1.3.10.0 | posix-unix | 5 | built | test | upstream | compile-failure:jvm-native-code-unsupported |
| directory-ospath-streaming | 0.3 | posix-unix | 1 | build-failed:ghc-compile-failure:[1 of 7] Compiling System.Directory.OsPath.Types ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/directory-ospath-streaming-0.3/src/System/Directory/OsPath/Types.hs, /private/tmp/jvm-ghc-wo-stacka | - | - | - |
| dlist | 1.0 | unknown | 1 | missing-sdist:pure:pure Haskell | - | - | - |
| doctest-parallel | 0.4.1 | unknown | 7 | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - | - |
| edit-distance | 0.2.2.1 | posix-unix | 3 | build-failed:ghc-compile-failure:[1 of 7] Compiling Text.EditDistance.ArrayUtilities ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/edit-distance-0.2.2.1/Text/EditDistance/ArrayUtilities.hs, /private/tmp/jvm-ghc-wo-stackage-w2/w | driver | driver | compile-failure:driver-compile:ghc-compile-failure |
| exceptions | 0.10.11 | pure-th | 2 | built | exceptions-tests-driver | driver | compile-failure:jvm-frontend-no-docs |
| file-embed | 0.0.16.0 | pure-th | 6 | built | test | upstream | compile-failure:ghc-compile-failure |
| filepath | 1.5.4.0 | pure-th | 4 | built | filepath-tests-driver | driver | pass-exact |
| filepath | 1.5.4.0 | pure-th | 4 | built | filepath-equivalent-tests-driver | driver | pass-exact |
| filepath | 1.5.4.0 | pure-th | 4 | built | abstract-filepath-driver | driver | pass-exact |
| generic-deriving | 1.14.7 | pure-th | 3 | build-failed:ghc-compile-failure:
<no location info>: warning: [GHC-98887]
    -XGeneralizedNewtypeDeriving is not allowed in Safe Haskell; ignoring -XGeneralizedNewtypeDeriving

<no location info>: warning: [GHC-98887]
    -XGeneral | - | - | - |
| generic-random | 1.5.0.1 | pure | 4 | build-failed:ghc-compile-failure:[1 of 5] Compiling Generic.Random.Internal.Generic ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/generic-random-1.5.0.1/src/Generic/Random/Internal/Generic.hs, /private/tmp/jvm-ghc-wo-stackage-w | - | - | - |
| ghc-exactprint | 1.12.1.0 | unknown | 2 | missing-sdist:ghc-internal:depends on GHC internals | - | - | - |
| ghc-paths | 0.1.0.12 | unknown | 0 | missing-sdist:pure:pure Haskell | - | - | - |
| hashable | 1.5.1.0 | unknown | 5 | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - | - |
| hostname | 1.0 | unknown | 0 | missing-sdist:pure:pure Haskell | - | - | - |
| mtl | 2.3.1 | pure | 1 | built | driver | driver | pass-exact |
| optparse-applicative | 0.19.0.0 | pure | 6 | build-failed:ghc-compile-failure:[ 1 of 17] Compiling Options.Applicative.Help.Levenshtein ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/optparse-applicative-0.19.0.0/src/Options/Applicative/Help/Levenshtein.hs, /private/tmp/jv | - | - | - |
| os-string | 2.0.8 | pure-th | 3 | built | bytestring-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| os-string | 2.0.8 | pure-th | 3 | built | encoding-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| parsec | 3.1.18.0 | pure | 4 | built | parsec-tests-driver | driver | pass-exact |
| parsec | 3.1.18.0 | pure | 4 | built | parsec-issue127 | upstream | semantic-mismatch:native-exit=1 target-exit=4 |
| parsec | 3.1.18.0 | pure | 4 | built | parsec-issue171-driver | driver | pass-exact |
| parsec | 3.1.18.0 | pure | 4 | built | parsec-issue175-driver | driver | pass-exact |
| pretty | 1.1.3.6 | pure | 1 | built | test-pretty-driver | driver | pass-exact |
| prettyprinter | 1.7.2 | unknown | 4 | missing-sdist:pure-th:uses TemplateHaskell/QuasiQuotes | - | - | - |
| prettyprinter-ansi-terminal | 1.1.4 | unknown | 5 | missing-sdist:pure:pure Haskell | - | - | - |
| prettyprinter-compat-ansi-wl-pprint | 1.1.1 | unknown | 6 | missing-sdist:pure:pure Haskell | - | - | - |
| quickcheck-classes-base | 0.6.2.0 | pure | 4 | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/quickcheck-classes-base-0.6.2.0/src/Test/QuickCheck/Classes/Base/IsList.hs:58:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is n | - | - | - |
| random | 1.3.1 | pure | 2 | build-failed:ghc-compile-failure:[1 of 6] Compiling System.Random.Array ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/random-1.3.1/src/System/Random/Array.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/random-1.3.1/System/R | - | - | - |
| regex-base | 0.94.0.3 | pure | 4 | build-failed:ghc-compile-failure:[1 of 5] Compiling Paths_regex_base ( /private/tmp/jvm-ghc-wo-stackage-w2/work/build/regex-base-0.94.0.3/Paths_regex_base.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/regex-base-0.94.0.3/Paths_r | - | - | - |
| regex-posix | 0.96.0.2 | unknown | 5 | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - | - |
| regex-tdfa | 1.3.2.7 | c-ffi | 5 | build-failed:ghc-compile-failure:[ 1 of 25] Compiling Data.IntMap.CharMap2 ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/regex-tdfa-1.3.2.7/lib/Data/IntMap/CharMap2.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/regex-tdfa- | driver | driver | compile-failure:driver-compile:ghc-compile-failure |
| splitmix | 0.1.3.2 | c-ffi | 1 | built | splitmix-examples | unresolved | compile-failure:missing-deps:HUnit |
| splitmix | 0.1.3.2 | c-ffi | 1 | built | splitmix-th-test | upstream | compile-failure:ghc-compile-failure |
| stm | 2.5.3.1 | pure | 1 | built | driver | driver | pass-exact |
| syb | 0.7.4 | pure | 0 | built | unit-tests | unresolved | compile-failure:missing-deps:tasty,tasty-hunit |
| tagged | 0.8.10 | pure-th | 1 | built | - | - | - |
| tar | 0.7.2.0 | pure | 6 | built | properties-driver | driver | compile-failure:driver-compile:ghc-compile-failure |
| tasty | 1.5.5 | posix-unix | 7 | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-1.5.5/Test/Tasty/Ingredients/ConsoleReporter.hs:271:5: error:
     error: function-like macro 'MIN_VERSION_ansi_terminal' is not defined
    |
 | - | - | - |
| tasty-hunit | 0.10.2 | pure | 8 | build-failed:ghc-compile-failure:[1 of 3] Compiling Test.Tasty.HUnit.Orig ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-hunit-0.10.2/Test/Tasty/HUnit/Orig.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/tasty-hunit-0.1 | - | - | - |
| tasty-quickcheck | 0.11.1 | pure | 8 | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-quickcheck-0.11.1/Test/Tasty/QuickCheck.hs:45:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is not defined
   |
45 | #if M | - | - | - |
| temporary | 1.3 | posix-unix | 6 | build-failed:ghc-compile-failure:[1 of 1] Compiling System.IO.Temp   ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/temporary-1.3/System/IO/Temp.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/temporary-1.3/System/IO/Temp.o ) | - | - | - |
| terminal-size | 0.3.4 | c-ffi | 0 | built | - | - | - |
| test-framework | 0.8.2.3 | pure | 8 | build-failed:ghc-compile-failure:[ 1 of 24] Compiling Test.Framework.Improving ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-0.8.2.3/src/Test/Framework/Improving.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build | - | - | - |
| test-framework-hunit | 0.3.0.3 | pure | 9 | build-failed:ghc-compile-failure:[1 of 1] Compiling Test.Framework.Providers.HUnit ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-hunit-0.3.0.3/Test/Framework/Providers/HUnit.hs, /private/tmp/jvm-ghc-wo-stackage-w | - | - | - |
| test-framework-quickcheck2 | 0.3.0.7 | pure | 9 | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-quickcheck2-0.3.0.7/Test/Framework/Providers/QuickCheck2.hs:47:28: error:
     error: token is not a valid binary operator in a prepro | - | - | - |
| text | 2.1.3 | c-ffi | 3 | built | tests | unresolved | compile-failure:missing-deps:QuickCheck,tasty,tasty-hunit,tasty-quickcheck,temporary |
| th-abstraction | 0.7.2.0 | pure-th | 2 | built | unit-tests | upstream | compile-failure:ghc-compile-failure |
| time | 1.15 | c-ffi | 1 | built | ShowDefaultTZAbbreviations | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | ShowTime | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | ForeignCalls | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-main-driver | driver | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-template-driver | driver | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-unix-driver | driver | compile-failure:jvm-native-code-unsupported |
| transformers | 0.6.1.2 | pure | 0 | built | driver | driver | pass-exact |
| transformers-compat | 0.7.2 | unknown | 1 | missing-sdist:pure:pure Haskell | - | - | - |
| unbounded-delays | 0.1.1.1 | pure | 0 | built | - | - | - |
| unordered-containers | 0.2.21 | unknown | 6 | missing-sdist:pure-th:uses TemplateHaskell/QuasiQuotes | - | - | - |
| utf8-string | 1.0.2 | unknown | 2 | missing-sdist:pure:pure Haskell | - | - | - |
| xhtml | 3000.2.2.1 | pure | 0 | built | driver | driver | pass-exact |
| xml | 1.3.14 | unknown | 4 | missing-sdist:pure:pure Haskell | - | - | - |
| zlib | 0.7.1.1 | system-c-lib | 2 | build-failed:hsc2hs-failure:hsc2hs-failure: Codec.Compression.Zlib.Stream:  compiling /private/tmp/jvm-ghc-wo-stackage-w2/work/build/zlib-0.7.1.1/hscgen/Codec/Compression/Zlib/Stream_hsc_make.c failed (exit code 1) rsp file was: | driver | driver | compile-failure:driver-compile:missing-module-dep |

## Per-target differential legs

| package | suite | native | jvm-temurin25 | jvm-graalvm25 |
| --- | --- | --- | --- | --- |
| Diff | diff-tests-driver | not-built | compile-failure:driver-compile:missing-module-dep | compile-failure:driver-compile:missing-module-dep |
| Glob | - | missing-sdist:pure:pure Haskell | - | - |
| HUnit | - | build-failed:ghc-compile-failure:[1 of 5] Compiling Test.HUnit.Lang  ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/HUnit-1.6.2.0/src/Test/HUnit/Lang.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/HUnit-1.6.2.0/Test/HUnit/La | - | - |
| QuickCheck | - | build-failed:ghc-compile-failure:
<no location info>: warning: [GHC-98887]
    -XGeneralizedNewtypeDeriving is not allowed in Safe Haskell; ignoring -XGeneralizedNewtypeDeriving

/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/Quic | - | - |
| ansi-terminal | - | build-failed:ghc-compile-failure:[1 of 2] Compiling System.Console.ANSI.Internal ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/ansi-terminal-1.1.5/unix/System/Console/ANSI/Internal.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/b | - | - |
| ansi-terminal-types | - | missing-sdist:pure:pure Haskell | - | - |
| ansi-wl-pprint | - | missing-sdist:pure:pure Haskell | - | - |
| array | driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| atomic-counter | test | not-built | compile-failure:missing-deps:QuickCheck,async,tasty,tasty-quickcheck | compile-failure:missing-deps:QuickCheck,async,tasty,tasty-quickcheck |
| base-compat | - | missing-sdist:posix-unix:depends: unix | - | - |
| base-orphans | spec | not-built | compile-failure:missing-deps:QuickCheck,hspec | compile-failure:missing-deps:QuickCheck,hspec |
| base16-bytestring | test-driver | pass | semantic-mismatch:native-exit=0 target-exit=3 | semantic-mismatch:native-exit=0 target-exit=3 |
| base64-bytestring | test-driver | pass | semantic-mismatch:native-exit=0 target-exit=3 | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | qc-driver | pass | semantic-mismatch:native-exit=0 target-exit=3 | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | read-write-file-driver | pass | semantic-mismatch:native-exit=0 target-exit=3 | semantic-mismatch:native-exit=0 target-exit=3 |
| bytestring | bytestring-tests-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| call-stack | spec | not-built | compile-failure:missing-deps:nanospec | compile-failure:missing-deps:nanospec |
| code-page | - | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - |
| colour | - | missing-sdist:pure:pure Haskell | - | - |
| containers | driver | pass | pass-exact | pass-exact |
| deepseq | test | pass | semantic-mismatch:native-exit=0 target-exit=4 | semantic-mismatch:native-exit=0 target-exit=4 |
| deepseq | driver | pass | pass-exact | pass-exact |
| directory | test | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| directory-ospath-streaming | - | build-failed:ghc-compile-failure:[1 of 7] Compiling System.Directory.OsPath.Types ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/directory-ospath-streaming-0.3/src/System/Directory/OsPath/Types.hs, /private/tmp/jvm-ghc-wo-stacka | - | - |
| dlist | - | missing-sdist:pure:pure Haskell | - | - |
| doctest-parallel | - | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - |
| edit-distance | driver | not-built | compile-failure:driver-compile:ghc-compile-failure | compile-failure:driver-compile:ghc-compile-failure |
| exceptions | exceptions-tests-driver | pass | compile-failure:jvm-frontend-no-docs | compile-failure:jvm-frontend-no-docs |
| file-embed | test | not-built | compile-failure:ghc-compile-failure | compile-failure:ghc-compile-failure |
| filepath | filepath-tests-driver | pass | pass-exact | pass-exact |
| filepath | filepath-equivalent-tests-driver | pass | pass-exact | pass-exact |
| filepath | abstract-filepath-driver | pass | pass-exact | pass-exact |
| generic-deriving | - | build-failed:ghc-compile-failure:
<no location info>: warning: [GHC-98887]
    -XGeneralizedNewtypeDeriving is not allowed in Safe Haskell; ignoring -XGeneralizedNewtypeDeriving

<no location info>: warning: [GHC-98887]
    -XGeneral | - | - |
| generic-random | - | build-failed:ghc-compile-failure:[1 of 5] Compiling Generic.Random.Internal.Generic ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/generic-random-1.5.0.1/src/Generic/Random/Internal/Generic.hs, /private/tmp/jvm-ghc-wo-stackage-w | - | - |
| ghc-exactprint | - | missing-sdist:ghc-internal:depends on GHC internals | - | - |
| ghc-paths | - | missing-sdist:pure:pure Haskell | - | - |
| hashable | - | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - |
| hostname | - | missing-sdist:pure:pure Haskell | - | - |
| mtl | driver | pass | pass-exact | pass-exact |
| optparse-applicative | - | build-failed:ghc-compile-failure:[ 1 of 17] Compiling Options.Applicative.Help.Levenshtein ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/optparse-applicative-0.19.0.0/src/Options/Applicative/Help/Levenshtein.hs, /private/tmp/jv | - | - |
| os-string | bytestring-tests-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| os-string | encoding-tests-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| parsec | parsec-tests-driver | pass | pass-exact | pass-exact |
| parsec | parsec-issue127 | exit-1 | semantic-mismatch:native-exit=1 target-exit=4 | semantic-mismatch:native-exit=1 target-exit=4 |
| parsec | parsec-issue171-driver | pass | pass-exact | pass-exact |
| parsec | parsec-issue175-driver | pass | pass-exact | pass-exact |
| pretty | test-pretty-driver | pass | pass-exact | pass-exact |
| prettyprinter | - | missing-sdist:pure-th:uses TemplateHaskell/QuasiQuotes | - | - |
| prettyprinter-ansi-terminal | - | missing-sdist:pure:pure Haskell | - | - |
| prettyprinter-compat-ansi-wl-pprint | - | missing-sdist:pure:pure Haskell | - | - |
| quickcheck-classes-base | - | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/quickcheck-classes-base-0.6.2.0/src/Test/QuickCheck/Classes/Base/IsList.hs:58:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is n | - | - |
| random | - | build-failed:ghc-compile-failure:[1 of 6] Compiling System.Random.Array ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/random-1.3.1/src/System/Random/Array.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/random-1.3.1/System/R | - | - |
| regex-base | - | build-failed:ghc-compile-failure:[1 of 5] Compiling Paths_regex_base ( /private/tmp/jvm-ghc-wo-stackage-w2/work/build/regex-base-0.94.0.3/Paths_regex_base.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/regex-base-0.94.0.3/Paths_r | - | - |
| regex-posix | - | missing-sdist:c-ffi:ForeignFunctionInterface/CApiFFI/c-sources/.hsc present | - | - |
| regex-tdfa | driver | not-built | compile-failure:driver-compile:ghc-compile-failure | compile-failure:driver-compile:ghc-compile-failure |
| splitmix | splitmix-examples | not-built | compile-failure:missing-deps:HUnit | compile-failure:missing-deps:HUnit |
| splitmix | splitmix-th-test | not-built | compile-failure:ghc-compile-failure | compile-failure:ghc-compile-failure |
| stm | driver | pass | pass-exact | pass-exact |
| syb | unit-tests | not-built | compile-failure:missing-deps:tasty,tasty-hunit | compile-failure:missing-deps:tasty,tasty-hunit |
| tagged | - | built | - | - |
| tar | properties-driver | not-built | compile-failure:driver-compile:ghc-compile-failure | compile-failure:driver-compile:ghc-compile-failure |
| tasty | - | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-1.5.5/Test/Tasty/Ingredients/ConsoleReporter.hs:271:5: error:
     error: function-like macro 'MIN_VERSION_ansi_terminal' is not defined
    |
 | - | - |
| tasty-hunit | - | build-failed:ghc-compile-failure:[1 of 3] Compiling Test.Tasty.HUnit.Orig ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-hunit-0.10.2/Test/Tasty/HUnit/Orig.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/tasty-hunit-0.1 | - | - |
| tasty-quickcheck | - | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/tasty-quickcheck-0.11.1/Test/Tasty/QuickCheck.hs:45:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is not defined
   |
45 | #if M | - | - |
| temporary | - | build-failed:ghc-compile-failure:[1 of 1] Compiling System.IO.Temp   ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/temporary-1.3/System/IO/Temp.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build/temporary-1.3/System/IO/Temp.o ) | - | - |
| terminal-size | - | built | - | - |
| test-framework | - | build-failed:ghc-compile-failure:[ 1 of 24] Compiling Test.Framework.Improving ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-0.8.2.3/src/Test/Framework/Improving.hs, /private/tmp/jvm-ghc-wo-stackage-w2/work/build | - | - |
| test-framework-hunit | - | build-failed:ghc-compile-failure:[1 of 1] Compiling Test.Framework.Providers.HUnit ( /private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-hunit-0.3.0.3/Test/Framework/Providers/HUnit.hs, /private/tmp/jvm-ghc-wo-stackage-w | - | - |
| test-framework-quickcheck2 | - | build-failed:ghc-compile-failure:
/private/tmp/jvm-ghc-wo-stackage-w2/work/unpacked/test-framework-quickcheck2-0.3.0.7/Test/Framework/Providers/QuickCheck2.hs:47:28: error:
     error: token is not a valid binary operator in a prepro | - | - |
| text | tests | not-built | compile-failure:missing-deps:QuickCheck,tasty,tasty-hunit,tasty-quickcheck,temporary | compile-failure:missing-deps:QuickCheck,tasty,tasty-hunit,tasty-quickcheck,temporary |
| th-abstraction | unit-tests | not-built | compile-failure:ghc-compile-failure | compile-failure:ghc-compile-failure |
| time | ShowDefaultTZAbbreviations | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| time | ShowTime | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| time | ForeignCalls | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| time | test-main-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| time | test-template-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| time | test-unix-driver | pass | compile-failure:jvm-native-code-unsupported | compile-failure:jvm-native-code-unsupported |
| transformers | driver | pass | pass-exact | pass-exact |
| transformers-compat | - | missing-sdist:pure:pure Haskell | - | - |
| unbounded-delays | - | built | - | - |
| unordered-containers | - | missing-sdist:pure-th:uses TemplateHaskell/QuasiQuotes | - | - |
| utf8-string | - | missing-sdist:pure:pure Haskell | - | - |
| xhtml | driver | pass | pass-exact | pass-exact |
| xml | - | missing-sdist:pure:pure Haskell | - | - |
| zlib | driver | not-built | compile-failure:driver-compile:missing-module-dep | compile-failure:driver-compile:missing-module-dep |

## Divergence reproducers

- base16-bytestring-1.0.2.0 test-driver: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/base16-bytestring-1.0.2.0-driver-test-driver/driver-test-driver --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/base16-bytestring-1.0.2.0/test-driver/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/base16-bytestring-1.0.2.0/test-driver/guest.jar Main.main
- base64-bytestring-1.2.1.0 test-driver: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/base64-bytestring-1.2.1.0-driver-test-driver/driver-test-driver --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/base64-bytestring-1.2.1.0/test-driver/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/base64-bytestring-1.2.1.0/test-driver/guest.jar Main.main
- binary-0.8.9.3 qc-driver: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/binary-0.8.9.3-driver-qc-driver/driver-qc-driver --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/binary-0.8.9.3/qc-driver/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/binary-0.8.9.3/qc-driver/guest.jar Main.main
- binary-0.8.9.3 read-write-file-driver: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/binary-0.8.9.3-driver-read-write-file-driver/driver-read-write-file-driver --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/binary-0.8.9.3/read-write-file-driver/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/binary-0.8.9.3/read-write-file-driver/guest.jar Main.main
- deepseq-1.5.1.0 test: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/deepseq-1.5.1.0/t-test --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/deepseq-1.5.1.0/test/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/deepseq-1.5.1.0/test/guest.jar Main.main
- parsec-3.1.18.0 parsec-issue127: native /private/tmp/jvm-ghc-wo-stackage-w2/work/build/parsec-3.1.18.0/t-parsec-issue127 --quickcheck-seed=42 --seed=42; jvm-temurin25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm/parsec-3.1.18.0/parsec-issue127/guest.jar Main.main; jvm-graalvm25 /private/tmp/jvm-ghc-wo-stackage-w2/work/jvm-graal/parsec-3.1.18.0/parsec-issue127/guest.jar Main.main

## Reproduction

Re-run the campaign with the same seeds and CAS receipts:

```
ghc-stackage-conformance run-all --snapshot nix/stackage-914-snapshot.json --work /private/tmp/wo71-stackage
```
