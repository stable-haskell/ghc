# GHC Stock Testsuite Run (`runtests.py --threads=8`)

Unmodified pinned stock driver with the warm-JVM `$HC` loopback (Phase 28). Upstream `.T` / `.stdout` / `.stderr` / exit-code expectations are never weakened: every number below is parsed from the driver's own `summary.txt` and `junit.xml`.

## Compatibility profile (INV-COMP-003)

- GHC source profile: `GHC 9.14.1`
- JSTG ABI: `jstg-2.2-draft`
- RTS ABI: `ghc-jvm-rts-0.4-draft`
- JVM version: `openjdk version "25.0.3" 2026-04-21 LTS`
- 64-bit machine model: `darwin64-aarch64`
- Platform profile: `native`
- Driver capabilities: `compile_only, tcp-loopback`
- Driver: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/driver/runtests.py`
  (`sha256:213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013`)
- Upstream config: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/config/ghc`
  (`sha256:ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08`)
- Threads: `8`
- Declarations: `1174` across 34 suites

## Invocation

```
/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3 -B /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/driver/runtests.py --top /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite \
  --config-file /Users/angerman/Projects/zw3rk/jvm-ghc/tests/ghc-testsuite/jvm-fast-config.py \
  --threads 8 --way normal \
  --rootdir codeGen/should_run \
  --rootdir codeGen/should_compile \
  --rootdir codeGen/should_fail \
  --rootdir primops/should_run \
  --rootdir primops/should_compile \
  --rootdir numeric/should_run \
  --rootdir numeric/should_compile \
  --rootdir simplCore/should_run \
  --rootdir concurrent/should_run \
  --rootdir ffi/should_run \
  --rootdir array/should_run \
  --rootdir deSugar/should_run \
  --rootdir deriving/should_run \
  --rootdir typecheck/should_run \
  --rootdir cpranal/should_run \
  --rootdir dmdanal/should_run \
  --rootdir arityanal/should_run \
  --rootdir callarity/should_run \
  --rootdir simplStg/should_run \
  --rootdir mdo/should_run \
  --rootdir arrows/should_run \
  --rootdir patsyn/should_run \
  --rootdir overloadedlists/should_run \
  --rootdir overloadedrecflds/should_run \
  --rootdir overloadedstrings/should_run \
  --rootdir qualifieddo/should_run \
  --rootdir type-data/should_run \
  --rootdir unlifted-datatypes/should_run \
  --rootdir linear/should_run \
  --rootdir dependent/should_run \
  --rootdir indexed-types/should_run \
  --rootdir parser/should_run \
  --rootdir partial-sigs/should_run \
  --rootdir simd/should_run \
  --target-wrapper "" \
  --summary-file <scratch>/summary.txt --junit <scratch>/junit.xml \
  -e config.timeout=35 --config timeout_prog=<scratch>/timeout
```

## Verbatim `summary.txt`

```

Unexpected results from:
TEST="AtomicPrimops GMapAssoc GMapTop MultilineStringsOverloaded PopCnt T10518 T12355 T12757 T12855 T13688 T13825-unit T14624 T15696_3 T16650c T16650d T17551b T17920 T18227A T19667 T21305 T22500 T22671 T22798 T24598 T24598b T24598c T24818 T25364 T26537 T3286 T367_letnoescape T3731 T4809 T5149 T5719 T5742 T5913 T5920 T7126 T7574 T9274 T9329 TestTypeableBinary cgrun059 cgrun069 compareByteArrays dsrun023 ffi023 foundation mc03 overloadedlabelsrun04 overloadedlistsrun02 overloadedlistsrun04 overloadedrecfldsrun04 parser_unit_tests qdorun006 rts_clearMemory tcrun021 tcrun044"

SUMMARY for test run started at Thu Nov  5 01:50:10 2026 
0:05:31.800558 spent to go through
    1181 total tests, which gave rise to
    1351 test cases, of which
     458 were skipped
       0 had missing libraries

     827 expected passes
       5 expected failures

       0 caused framework failures
       0 caused framework warnings
       5 unexpected passes
      54 unexpected failures
       0 unexpected stat failures
       2 fragile tests

Unexpected passes:
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/overloadedrecflds/should_run/overloadedlabelsrun04.run   overloadedlabelsrun04 [unexpected] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/overloadedrecflds/should_run/overloadedrecfldsrun04.run  overloadedrecfldsrun04 [unexpected] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/qualifieddo/should_run/qdorun006.run                     qdorun006 [unexpected] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/patsyn/should_run/T13688.run                             T13688 [unexpected] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/overloadedrecflds/should_run/T17551b.run                 T17551b [unexpected] (normal)

Unexpected failures:
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/concurrent/should_run/AtomicPrimops.run              AtomicPrimops [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/cgrun059.run                      cgrun059 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/cgrun069.run                      cgrun069 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/compareByteArrays.run             compareByteArrays [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/deSugar/should_run/dsrun023.run                      dsrun023 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/ffi023.run                            ffi023 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/numeric/should_run/foundation.run                    foundation [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/indexed-types/should_run/GMapAssoc.run               GMapAssoc [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/indexed-types/should_run/GMapTop.run                 GMapTop [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/deSugar/should_run/mc03.run                          mc03 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/parser/should_run/MultilineStringsOverloaded.run     MultilineStringsOverloaded [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/overloadedlists/should_run/overloadedlistsrun02.run  overloadedlistsrun02 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/overloadedlists/should_run/overloadedlistsrun04.run  overloadedlistsrun04 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/parser/should_run/parser_unit_tests.run              parser_unit_tests [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/PopCnt.run                        PopCnt [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/rts_clearMemory.run                   rts_clearMemory [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T10518.run                    T10518 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T12355.run                    T12355 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T12757.run                        T12757 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T12855.run                        T12855 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T13825-unit.run                   T13825-unit [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T14624.run                            T14624 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T15696_3.run                      T15696_3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T16650c.run                           T16650c [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T16650d.run                           T16650d [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T17920.run                        T17920 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T18227A.run                   T18227A [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/T19667.run                      T19667 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T21305.run                            T21305 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/type-data/should_run/T22500.run                      T22500 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/numeric/should_run/T22671.run                        T22671 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T22798.run                        T22798 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T24598.run                            T24598 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T24598b.run                           T24598b [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T24598c.run                           T24598c [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T24818.run                            T24818 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T25364.run                        T25364 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T26537.run                        T26537 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T3286.run                     T3286 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/concurrent/should_run/T367_letnoescape.run           T367_letnoescape [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/T3731.run                       T3731 [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/T4809.run                       T4809 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_run/T5149.run                         T5149 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/indexed-types/should_run/T5719.run                   T5719 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/deSugar/should_run/T5742.run                         T5742 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/T5913.run                       T5913 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/simplCore/should_run/T5920.run                       T5920 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/T7126.run                       T7126 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T7574.run                     T7574 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/ffi/should_run/T9274.run                             T9274 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/codeGen/should_compile/T9329.run                     T9329 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/tcrun021.run                    tcrun021 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/tcrun044.run                    tcrun044 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T165003Z/tmp/ghctest-v6jo_tgd/test   spaces/typecheck/should_run/TestTypeableBinary.run          TestTypeableBinary [bad exit code (3)] (normal)
```

## Per-suite breakdown

| suite | declarations | expected passes | unexpected failures | unexpected passes | framework failures |
| --- | ---: | ---: | ---: | ---: | ---: |
| `codeGen/should_run` | 175 | 150 | 13 | 0 | 0 |
| `codeGen/should_compile` | 58 | 36 | 6 | 0 | 0 |
| `codeGen/should_fail` | 17 | 14 | 0 | 0 | 0 |
| `primops/should_run` | 53 | 52 | 0 | 0 | 0 |
| `primops/should_compile` | 11 | 11 | 0 | 0 | 0 |
| `numeric/should_run` | 69 | 64 | 2 | 0 | 0 |
| `numeric/should_compile` | 21 | 18 | 0 | 0 | 0 |
| `simplCore/should_run` | 90 | 7 | 1 | 0 | 0 |
| `concurrent/should_run` | 102 | 80 | 2 | 0 | 0 |
| `ffi/should_run` | 74 | 53 | 11 | 0 | 0 |
| `array/should_run` | 20 | 20 | 0 | 0 | 0 |
| `deSugar/should_run` | 63 | 58 | 3 | 0 | 0 |
| `deriving/should_run` | 40 | 40 | 0 | 0 | 0 |
| `typecheck/should_run` | 148 | 135 | 8 | 0 | 0 |
| `cpranal/should_run` | 2 | 0 | 0 | 0 | 0 |
| `dmdanal/should_run` | 28 | 0 | 0 | 0 | 0 |
| `arityanal/should_run` | 3 | 0 | 0 | 0 | 0 |
| `callarity/should_run` | 1 | 1 | 0 | 0 | 0 |
| `simplStg/should_run` | 6 | 0 | 0 | 0 | 0 |
| `mdo/should_run` | 5 | 5 | 0 | 0 | 0 |
| `arrows/should_run` | 6 | 6 | 0 | 0 | 0 |
| `patsyn/should_run` | 16 | 13 | 0 | 1 | 0 |
| `overloadedlists/should_run` | 5 | 3 | 2 | 0 | 0 |
| `overloadedrecflds/should_run` | 18 | 15 | 0 | 3 | 0 |
| `overloadedstrings/should_run` | 1 | 1 | 0 | 0 | 0 |
| `qualifieddo/should_run` | 7 | 6 | 0 | 1 | 0 |
| `type-data/should_run` | 5 | 3 | 1 | 0 | 0 |
| `unlifted-datatypes/should_run` | 3 | 3 | 0 | 0 | 0 |
| `linear/should_run` | 2 | 1 | 0 | 0 | 0 |
| `dependent/should_run` | 2 | 1 | 0 | 0 | 0 |
| `indexed-types/should_run` | 6 | 3 | 3 | 0 | 0 |
| `parser/should_run` | 31 | 28 | 2 | 0 | 0 |
| `partial-sigs/should_run` | 2 | 0 | 0 | 0 | 0 |
| `simd/should_run` | 84 | 0 | 0 | 0 | 0 |

## Failure / skip breakdown

- Skipped (harness conditions, ways, foreign builds): `458`
- Expected failures: `5`
- Missing libraries: `0`
- Unexpected stat failures: `0`
- Fragile: `2`
- Framework warnings: `0`

### Unexpected failures (54)

- `codeGen/should_compile/T10518`
- `codeGen/should_compile/T12355`
- `codeGen/should_compile/T18227A`
- `codeGen/should_compile/T3286`
- `codeGen/should_compile/T7574`
- `codeGen/should_compile/T9329`
- `codeGen/should_run/PopCnt`
- `codeGen/should_run/T12757`
- `codeGen/should_run/T12855`
- `codeGen/should_run/T13825-unit`
- `codeGen/should_run/T15696_3`
- `codeGen/should_run/T17920`
- `codeGen/should_run/T22798`
- `codeGen/should_run/T25364`
- `codeGen/should_run/T26537`
- `codeGen/should_run/T5149`
- `codeGen/should_run/cgrun059`
- `codeGen/should_run/cgrun069`
- `codeGen/should_run/compareByteArrays`
- `concurrent/should_run/AtomicPrimops`
- `concurrent/should_run/T367_letnoescape`
- `deSugar/should_run/T5742`
- `deSugar/should_run/dsrun023`
- `deSugar/should_run/mc03`
- `ffi/should_run/T14624`
- `ffi/should_run/T16650c`
- `ffi/should_run/T16650d`
- `ffi/should_run/T21305`
- `ffi/should_run/T24598`
- `ffi/should_run/T24598b`
- `ffi/should_run/T24598c`
- `ffi/should_run/T24818`
- `ffi/should_run/T9274`
- `ffi/should_run/ffi023`
- `ffi/should_run/rts_clearMemory`
- `indexed-types/should_run/GMapAssoc`
- `indexed-types/should_run/GMapTop`
- `indexed-types/should_run/T5719`
- `numeric/should_run/T22671`
- `numeric/should_run/foundation`
- `overloadedlists/should_run/overloadedlistsrun02`
- `overloadedlists/should_run/overloadedlistsrun04`
- `parser/should_run/MultilineStringsOverloaded`
- `parser/should_run/parser_unit_tests`
- `simplCore/should_run/T5920`
- `type-data/should_run/T22500`
- `typecheck/should_run/T19667`
- `typecheck/should_run/T3731`
- `typecheck/should_run/T4809`
- `typecheck/should_run/T5913`
- `typecheck/should_run/T7126`
- `typecheck/should_run/TestTypeableBinary`
- `typecheck/should_run/tcrun021`
- `typecheck/should_run/tcrun044`

### Unexpected passes (5)

- `overloadedrecflds/should_run/T17551b`
- `overloadedrecflds/should_run/overloadedlabelsrun04`
- `overloadedrecflds/should_run/overloadedrecfldsrun04`
- `patsyn/should_run/T13688`
- `qualifieddo/should_run/qdorun006`

### Framework failures (0)

- none

Per-test records: `886` (sorted by suite, test).

