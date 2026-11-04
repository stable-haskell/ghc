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
- Declarations: `670` across 10 suites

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
  --target-wrapper "" \
  --summary-file <scratch>/summary.txt --junit <scratch>/junit.xml \
  -e config.timeout=35 --config timeout_prog=<scratch>/timeout
```

## Verbatim `summary.txt`

```

Unexpected results from:
TEST="AtomicPrimops CarryOverflow CgStaticPointers CgStaticPointersNoFullLazyness PopCnt T10518 T12355 T12622 T12757 T12855 T13825-unit T14624 T15696_3 T17920 T18227A T21305 T22671 T22798 T23071 T24245 T24598 T24598b T24598c T24818 T25364 T26537 T3286 T367_letnoescape T5149 T5402 T5594 T5920 T7574 T8726 T9274 T9329 cgrun059 cgrun069 compareByteArrays ffi002 ffi023 foundation hs_try_putmvar002 massive_array rts_clearMemory"

SUMMARY for test run started at Wed Nov  4 20:11:15 2026 
0:04:42.961811 spent to go through
     677 total tests, which gave rise to
     858 test cases, of which
     332 were skipped
       0 had missing libraries

     475 expected passes
       4 expected failures

       0 caused framework failures
       0 caused framework warnings
       0 unexpected passes
      45 unexpected failures
       0 unexpected stat failures
       2 fragile tests

Unexpected failures:
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/concurrent/should_run/AtomicPrimops.run                AtomicPrimops [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/numeric/should_run/CarryOverflow.run                   CarryOverflow [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/cgrun059.run                        cgrun059 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/cgrun069.run                        cgrun069 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/CgStaticPointers.run                CgStaticPointers [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/CgStaticPointersNoFullLazyness.run  CgStaticPointersNoFullLazyness [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/compareByteArrays.run               compareByteArrays [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/ffi002.run                              ffi002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/ffi023.run                              ffi023 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/numeric/should_run/foundation.run                      foundation [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/concurrent/should_run/hs_try_putmvar002.run            hs_try_putmvar002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/massive_array.run               massive_array [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/PopCnt.run                          PopCnt [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/rts_clearMemory.run                     rts_clearMemory [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T10518.run                      T10518 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T12355.run                      T12355 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T12622.run                          T12622 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T12757.run                          T12757 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T12855.run                          T12855 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T13825-unit.run                     T13825-unit [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T14624.run                              T14624 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T15696_3.run                        T15696_3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T17920.run                          T17920 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T18227A.run                     T18227A [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T21305.run                              T21305 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/numeric/should_run/T22671.run                          T22671 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T22798.run                          T22798 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/primops/should_run/T23071.run                          T23071 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/numeric/should_run/T24245.run                          T24245 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T24598.run                              T24598 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T24598b.run                             T24598b [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T24598c.run                             T24598c [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T24818.run                              T24818 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T25364.run                          T25364 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T26537.run                          T26537 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T3286.run                       T3286 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/concurrent/should_run/T367_letnoescape.run             T367_letnoescape [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_run/T5149.run                           T5149 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T5402.run                               T5402 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T5594.run                               T5594 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/simplCore/should_run/T5920.run                         T5920 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T7574.run                       T7574 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/numeric/should_run/T8726.run                           T8726 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/ffi/should_run/T9274.run                               T9274 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261104T111106Z/tmp/ghctest-hzva1cwc/test   spaces/codeGen/should_compile/T9329.run                       T9329 [exit code non-0] (normal)
```

## Per-suite breakdown

| suite | declarations | expected passes | unexpected failures | unexpected passes | framework failures |
| --- | ---: | ---: | ---: | ---: | ---: |
| `codeGen/should_run` | 175 | 147 | 16 | 0 | 0 |
| `codeGen/should_compile` | 58 | 35 | 7 | 0 | 0 |
| `codeGen/should_fail` | 17 | 14 | 0 | 0 | 0 |
| `primops/should_run` | 53 | 51 | 1 | 0 | 0 |
| `primops/should_compile` | 11 | 11 | 0 | 0 | 0 |
| `numeric/should_run` | 69 | 61 | 5 | 0 | 0 |
| `numeric/should_compile` | 21 | 18 | 0 | 0 | 0 |
| `simplCore/should_run` | 90 | 7 | 1 | 0 | 0 |
| `concurrent/should_run` | 102 | 79 | 3 | 0 | 0 |
| `ffi/should_run` | 74 | 52 | 12 | 0 | 0 |

## Failure / skip breakdown

- Skipped (harness conditions, ways, foreign builds): `332`
- Expected failures: `4`
- Missing libraries: `0`
- Unexpected stat failures: `0`
- Fragile: `2`
- Framework warnings: `0`

### Unexpected failures (45)

- `codeGen/should_compile/T10518`
- `codeGen/should_compile/T12355`
- `codeGen/should_compile/T18227A`
- `codeGen/should_compile/T3286`
- `codeGen/should_compile/T7574`
- `codeGen/should_compile/T9329`
- `codeGen/should_compile/massive_array`
- `codeGen/should_run/CgStaticPointers`
- `codeGen/should_run/CgStaticPointersNoFullLazyness`
- `codeGen/should_run/PopCnt`
- `codeGen/should_run/T12622`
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
- `concurrent/should_run/hs_try_putmvar002`
- `ffi/should_run/T14624`
- `ffi/should_run/T21305`
- `ffi/should_run/T24598`
- `ffi/should_run/T24598b`
- `ffi/should_run/T24598c`
- `ffi/should_run/T24818`
- `ffi/should_run/T5402`
- `ffi/should_run/T5594`
- `ffi/should_run/T9274`
- `ffi/should_run/ffi002`
- `ffi/should_run/ffi023`
- `ffi/should_run/rts_clearMemory`
- `numeric/should_run/CarryOverflow`
- `numeric/should_run/T22671`
- `numeric/should_run/T24245`
- `numeric/should_run/T8726`
- `numeric/should_run/foundation`
- `primops/should_run/T23071`
- `simplCore/should_run/T5920`

### Unexpected passes (0)

- none

### Framework failures (0)

- none

Per-test records: `520` (sorted by suite, test).

