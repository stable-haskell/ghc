# Stackage 9.14 Conformance Campaign

Snapshot: stackage-914 (nightly-2026-11-22)
Compiler: ghc-9.12.4 native oracle; target native-oracle-9.14+jvm-temurin-25
Artifact ABI: artifact-abi-v4; seeds seed-42
Native legs passed: 28/29 (target JVM legs: available)

## Verdict taxonomy

pass-exact, pass-normalized, test-failure-parity, compile-failure:<bucket>,
semantic-mismatch:<detail>, timeout. Upstream suites are always preferred;
DriverSuite rows are bundled standalone drivers (origin=driver).

## Per-package results

| package | version | profile | wave | build | suite | origin | verdict |
| --- | --- | --- | --- | --- | --- | --- | --- |
| HUnit | 1.6.2.0 | pure | 1 | build-failed:ghc-compile-failure:[1 of 5] Compiling Test.HUnit.Lang  ( /private/tmp/wo71-stackage/unpacked/HUnit-1.6.2.0/src/Test/HUnit/Lang.hs, /private/tmp/wo71-stackage/build/HUnit-1.6.2.0/Test/HUnit/Lang.o ) | - | - | - |
| QuickCheck | 2.17.1.0 | pure-th | 3 | build-failed:ghc-compile-failure: | - | - | - |
| ansi-terminal | 1.1.5 | pure | 2 | build-failed:ghc-compile-failure:[1 of 2] Compiling System.Console.ANSI.Internal ( /private/tmp/wo71-stackage/unpacked/ansi-terminal-1.1.5/unix/System/Console/ANSI/Internal.hs, /private/tmp/wo71-stackage/build/ansi-terminal-1.1.5/Sys | - | - | - |
| ansi-terminal-types | 1.1.3 | pure | 1 | build-failed:ghc-compile-failure:[1 of 2] Compiling System.Console.ANSI.Types ( /private/tmp/wo71-stackage/unpacked/ansi-terminal-types-1.1.3/src/System/Console/ANSI/Types.hs, /private/tmp/wo71-stackage/build/ansi-terminal-types-1.1. | - | - | - |
| ansi-wl-pprint | 1.1.1 | pure | 5 | build-failed:ghc-compile-failure:[1 of 1] Compiling Text.PrettyPrint.ANSI.Leijen ( /private/tmp/wo71-stackage/unpacked/ansi-wl-pprint-1.1.1/Text/PrettyPrint/ANSI/Leijen.hs, /private/tmp/wo71-stackage/build/ansi-wl-pprint-1.1.1/Text/P | - | - | - |
| array | 0.5.8.0 | c-ffi | 0 | built | driver | driver | compile-failure:jvm-native-code-unsupported |
| atomic-counter | 0.1.2.4 | pure | 0 | built | test | unresolved | compile-failure:missing-deps:QuickCheck,async,tasty,tasty-quickcheck |
| base-orphans | 0.9.4 | pure | 0 | built | spec | unresolved | compile-failure:missing-deps:QuickCheck,hspec |
| base16-bytestring | 1.0.2.0 | pure | 2 | built | test-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| base64-bytestring | 1.2.1.0 | pure | 2 | built | test-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | 0.8.9.3 | c-ffi | 2 | built | qc-driver | driver | semantic-mismatch:native-exit=0 target-exit=3 |
| binary | 0.8.9.3 | c-ffi | 2 | built | read-write-file | upstream | compile-failure:ghc-compile-failure |
| bytestring | 0.12.2.0 | c-ffi | 1 | built | bytestring-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| call-stack | 0.4.0 | pure | 0 | built | spec | unresolved | compile-failure:missing-deps:nanospec |
| colour | 2.3.7 | pure | 0 | built | test-colour | unresolved | compile-failure:missing-deps:QuickCheck,random,test-framework,test-framework-quickcheck2,test-framework-hunit |
| containers | 0.8 | pure-th | 1 | built | driver | driver | pass-exact |
| deepseq | 1.5.1.0 | pure | 0 | built | test | upstream | semantic-mismatch:native-exit=0 target-exit=4 |
| deepseq | 1.5.1.0 | pure | 0 | built | driver | driver | pass-exact |
| directory-ospath-streaming | 0.3 | posix-unix | 1 | build-failed:ghc-compile-failure:[1 of 7] Compiling System.Directory.OsPath.Types ( /private/tmp/wo71-stackage/unpacked/directory-ospath-streaming-0.3/src/System/Directory/OsPath/Types.hs, /private/tmp/wo71-stackage/build/directory-o | - | - | - |
| edit-distance | 0.2.2.1 | posix-unix | 3 | build-failed:ghc-compile-failure:[1 of 7] Compiling Text.EditDistance.ArrayUtilities ( /private/tmp/wo71-stackage/unpacked/edit-distance-0.2.2.1/Text/EditDistance/ArrayUtilities.hs, /private/tmp/wo71-stackage/build/edit-distance-0.2. | driver | driver | compile-failure:driver-compile:ghc-compile-failure |
| exceptions | 0.10.11 | pure-th | 2 | built | exceptions-tests-driver | driver | compile-failure:jvm-frontend-no-docs |
| file-embed | 0.0.16.0 | pure-th | 5 | built | test | upstream | compile-failure:ghc-compile-failure |
| filepath | 1.5.4.0 | pure-th | 4 | built | filepath-tests-driver | driver | pass-exact |
| filepath | 1.5.4.0 | pure-th | 4 | built | filepath-equivalent-tests-driver | driver | pass-exact |
| filepath | 1.5.4.0 | pure-th | 4 | built | abstract-filepath-driver | driver | pass-exact |
| generic-deriving | 1.14.7 | pure-th | 3 | build-failed:ghc-compile-failure: | - | - | - |
| generic-random | 1.5.0.1 | pure | 4 | build-failed:ghc-compile-failure:[1 of 5] Compiling Generic.Random.Internal.Generic ( /private/tmp/wo71-stackage/unpacked/generic-random-1.5.0.1/src/Generic/Random/Internal/Generic.hs, /private/tmp/wo71-stackage/build/generic-random- | - | - | - |
| hostname | 1.0 | pure | 0 | built | - | - | - |
| mtl | 2.3.1 | pure | 1 | built | driver | driver | pass-exact |
| optparse-applicative | 0.19.0.0 | pure | 4 | build-failed:ghc-compile-failure:[ 1 of 17] Compiling Options.Applicative.Help.Levenshtein ( /private/tmp/wo71-stackage/unpacked/optparse-applicative-0.19.0.0/src/Options/Applicative/Help/Levenshtein.hs, /private/tmp/wo71-stackage/bu | - | - | - |
| os-string | 2.0.8 | pure-th | 3 | built | bytestring-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| os-string | 2.0.8 | pure-th | 3 | built | encoding-tests-driver | driver | compile-failure:jvm-native-code-unsupported |
| parsec | 3.1.18.0 | pure | 2 | built | parsec-tests-driver | driver | pass-exact |
| parsec | 3.1.18.0 | pure | 2 | built | parsec-issue127 | upstream | semantic-mismatch:native-exit=1 target-exit=4 |
| parsec | 3.1.18.0 | pure | 2 | built | parsec-issue171-driver | driver | pass-exact |
| parsec | 3.1.18.0 | pure | 2 | built | parsec-issue175-driver | driver | pass-exact |
| pretty | 1.1.3.6 | pure | 1 | built | test-pretty | upstream | compile-failure:ghc-compile-failure |
| pretty | 1.1.3.6 | pure | 1 | built | driver | driver | pass-exact |
| prettyprinter | 1.7.2 | pure-th | 0 | built | doctest | unresolved | compile-failure:missing-deps:doctest,QuickCheck |
| prettyprinter | 1.7.2 | pure-th | 0 | built | testsuite | unresolved | compile-failure:missing-deps:pgp-wordlist,quickcheck-instances,tasty,tasty-hunit,tasty-quickcheck |
| prettyprinter-ansi-terminal | 1.1.4 | pure | 3 | build-failed:ghc-compile-failure:[1 of 4] Compiling Prettyprinter.Render.Terminal.Internal ( /private/tmp/wo71-stackage/unpacked/prettyprinter-ansi-terminal-1.1.4/src/Prettyprinter/Render/Terminal/Internal.hs, /private/tmp/wo71-stack | - | - | - |
| prettyprinter-compat-ansi-wl-pprint | 1.1.1 | pure | 4 | build-failed:ghc-compile-failure:[1 of 1] Compiling Text.PrettyPrint.ANSI.Leijen ( /private/tmp/wo71-stackage/unpacked/prettyprinter-compat-ansi-wl-pprint-1.1.1/src/Text/PrettyPrint/ANSI/Leijen.hs, /private/tmp/wo71-stackage/build/pr | - | - | - |
| quickcheck-classes-base | 0.6.2.0 | pure | 4 | build-failed:ghc-compile-failure:
/private/tmp/wo71-stackage/unpacked/quickcheck-classes-base-0.6.2.0/src/Test/QuickCheck/Classes/Base/IsList.hs:58:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is not defined
    | - | - | - |
| random | 1.3.1 | pure | 2 | build-failed:ghc-compile-failure:[1 of 6] Compiling System.Random.Array ( /private/tmp/wo71-stackage/unpacked/random-1.3.1/src/System/Random/Array.hs, /private/tmp/wo71-stackage/build/random-1.3.1/System/Random/Array.o ) | - | - | - |
| regex-base | 0.94.0.3 | pure | 2 | build-failed:ghc-compile-failure:[1 of 5] Compiling Paths_regex_base ( /private/tmp/wo71-stackage/build/regex-base-0.94.0.3/Paths_regex_base.hs, /private/tmp/wo71-stackage/build/regex-base-0.94.0.3/Paths_regex_base.o ) | - | - | - |
| regex-posix | 0.96.0.2 | c-ffi | 3 | build-failed:ghc-compile-failure:[1 of 7] Compiling Paths_regex_posix ( /private/tmp/wo71-stackage/build/regex-posix-0.96.0.2/Paths_regex_posix.hs, /private/tmp/wo71-stackage/build/regex-posix-0.96.0.2/Paths_regex_posix.o ) | - | - | - |
| splitmix | 0.1.3.2 | c-ffi | 1 | built | splitmix-examples | unresolved | compile-failure:missing-deps:HUnit |
| splitmix | 0.1.3.2 | c-ffi | 1 | built | splitmix-th-test | upstream | compile-failure:ghc-compile-failure |
| stm | 2.5.3.1 | pure | 1 | built | driver | driver | pass-exact |
| syb | 0.7.4 | pure | 0 | built | unit-tests | unresolved | compile-failure:missing-deps:tasty,tasty-hunit |
| tagged | 0.8.10 | pure-th | 1 | built | - | - | - |
| tar | 0.7.2.0 | pure | 5 | built | properties-driver | driver | compile-failure:driver-compile:ghc-compile-failure |
| tasty | 1.5.5 | posix-unix | 5 | build-failed:ghc-compile-failure:
/private/tmp/wo71-stackage/unpacked/tasty-1.5.5/Test/Tasty/Ingredients/ConsoleReporter.hs:271:5: error:
     error: function-like macro 'MIN_VERSION_ansi_terminal' is not defined
    |
271 | #if MIN_ | - | - | - |
| tasty-hunit | 0.10.2 | pure | 6 | build-failed:ghc-compile-failure:[1 of 3] Compiling Test.Tasty.HUnit.Orig ( /private/tmp/wo71-stackage/unpacked/tasty-hunit-0.10.2/Test/Tasty/HUnit/Orig.hs, /private/tmp/wo71-stackage/build/tasty-hunit-0.10.2/Test/Tasty/HUnit/Orig.o  | - | - | - |
| tasty-quickcheck | 0.11.1 | pure | 6 | build-failed:ghc-compile-failure:
/private/tmp/wo71-stackage/unpacked/tasty-quickcheck-0.11.1/Test/Tasty/QuickCheck.hs:45:5: error:
     error: function-like macro 'MIN_VERSION_QuickCheck' is not defined
   |
45 | #if MIN_VERSION_Qui | - | - | - |
| temporary | 1.3 | posix-unix | 5 | build-failed:ghc-compile-failure:[1 of 1] Compiling System.IO.Temp   ( /private/tmp/wo71-stackage/unpacked/temporary-1.3/System/IO/Temp.hs, /private/tmp/wo71-stackage/build/temporary-1.3/System/IO/Temp.o ) | - | - | - |
| terminal-size | 0.3.4 | c-ffi | 0 | built | - | - | - |
| test-framework | 0.8.2.3 | pure | 6 | build-failed:ghc-compile-failure:[ 1 of 24] Compiling Test.Framework.Improving ( /private/tmp/wo71-stackage/unpacked/test-framework-0.8.2.3/src/Test/Framework/Improving.hs, /private/tmp/wo71-stackage/build/test-framework-0.8.2.3/Test | - | - | - |
| test-framework-hunit | 0.3.0.3 | pure | 7 | build-failed:ghc-compile-failure:[1 of 1] Compiling Test.Framework.Providers.HUnit ( /private/tmp/wo71-stackage/unpacked/test-framework-hunit-0.3.0.3/Test/Framework/Providers/HUnit.hs, /private/tmp/wo71-stackage/build/test-framework- | - | - | - |
| test-framework-quickcheck2 | 0.3.0.7 | pure | 7 | build-failed:ghc-compile-failure:
/private/tmp/wo71-stackage/unpacked/test-framework-quickcheck2-0.3.0.7/Test/Framework/Providers/QuickCheck2.hs:47:28: error:
     error: token is not a valid binary operator in a preprocessor subexpr | - | - | - |
| th-abstraction | 0.7.2.0 | pure-th | 2 | built | unit-tests | upstream | compile-failure:ghc-compile-failure |
| time | 1.15 | c-ffi | 1 | built | ShowDefaultTZAbbreviations | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | ShowTime | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | ForeignCalls | upstream | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-main-driver | driver | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-template-driver | driver | compile-failure:jvm-native-code-unsupported |
| time | 1.15 | c-ffi | 1 | built | test-unix-driver | driver | compile-failure:jvm-native-code-unsupported |
| transformers | 0.6.1.2 | pure | 0 | built | driver | driver | pass-exact |
| unbounded-delays | 0.1.1.1 | pure | 0 | built | - | - | - |
| xhtml | 3000.2.2.1 | pure | 0 | built | driver | driver | pass-exact |
| xml | 1.3.14 | pure | 2 | built | - | - | - |
| zlib | 0.7.1.1 | system-c-lib | 2 | build-failed:hsc2hs-failure:hsc2hs-failure: Codec.Compression.Zlib.Stream:  compiling /private/tmp/wo71-stackage/build/zlib-0.7.1.1/hscgen/Codec/Compression/Zlib/Stream_hsc_make.c failed (exit code 1) rsp file was: "/private/tmp | driver | driver | compile-failure:driver-compile:missing-module-dep |

## Reproduction

Re-run the campaign with the same seeds and CAS receipts:

```
ghc-stackage-conformance run-all --snapshot nix/stackage-914-snapshot.json --work /private/tmp/wo71-stackage
```
