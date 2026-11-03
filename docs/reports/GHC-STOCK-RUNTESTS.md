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
TEST="AtomicPrimops CarryOverflow CgStaticPointers CgStaticPointersNoFullLazyness PopCnt T10518 T10667 T12355 T12622 T12757 T12855 T13825-unit T14624 T14664 T14754 T15301 T15696_3 T15892 T16293a T1679 T17303 T17920 T18227A T18359 T18499 T18509 T18604 T19237 T20291 T20735 T21141 T21305 T22671 T22798 T23071 T23146 T24245 T24314 T24598 T24598b T24598c T2469 T24818 T25364 T2594 T26230 T26537 T3132 T3207 T3286 T367_letnoescape T4030 T4038 T4221 T4442 T493 T5149 T5402 T5594 T5863 T5866 T5900 T5920 T7170 T7574 T7600 T7970 T8726 T9274 T9329 UnalignedAddrPrimOps allocLimit1 allocLimit2 allocLimit3 allocLimit4 arith011 arith016 capi_value cgrun022 cgrun025 cgrun026 cgrun044 cgrun058 cgrun059 cgrun066 cgrun069 cgrun070 compareByteArrays conc002 conc004 conc012 conc013 conc018 conc019 conc021 conc024 conc025 conc031 conc033 conc034 conc039 conc040 conc051 fed001 ffi002 ffi005 ffi006 ffi007 ffi008 ffi010 ffi011 ffi012 ffi013 ffi016 ffi019 ffi020 ffi021 ffi023 foundation hs_try_putmvar002 mask001 mask002 massive_array numrun016 quotRem2Large readMVar1 rts_clearMemory throwto002 throwto003 tryReadMVar2"

SUMMARY for test run started at Tue Nov  3 22:18:50 2026 
0:13:12.840487 spent to go through
     677 total tests, which gave rise to
     858 test cases, of which
     332 were skipped
       0 had missing libraries

     390 expected passes
       4 expected failures

       0 caused framework failures
       0 caused framework warnings
       0 unexpected passes
     130 unexpected failures
       0 unexpected stat failures
       2 fragile tests

Unexpected failures:
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/allocLimit1.run                  allocLimit1 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/allocLimit2.run                  allocLimit2 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/allocLimit3.run                  allocLimit3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/allocLimit4.run                  allocLimit4 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/arith011.run                        arith011 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/arith016.run                        arith016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/AtomicPrimops.run                AtomicPrimops [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/capi_value.run                          capi_value [bad exit code (134)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/CarryOverflow.run                   CarryOverflow [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun022.run                        cgrun022 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun025.run                        cgrun025 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun026.run                        cgrun026 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun044.run                        cgrun044 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun058.run                        cgrun058 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun059.run                        cgrun059 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun066.run                        cgrun066 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun069.run                        cgrun069 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/cgrun070.run                        cgrun070 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/CgStaticPointers.run                CgStaticPointers [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/CgStaticPointersNoFullLazyness.run  CgStaticPointersNoFullLazyness [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/compareByteArrays.run               compareByteArrays [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc002.run                      conc002 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc004.run                      conc004 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc012.run                      conc012 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc013.run                      conc013 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc018.run                      conc018 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc019.run                      conc019 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc021.run                      conc021 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc024.run                      conc024 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc025.run                      conc025 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc031.run                      conc031 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc033.run                      conc033 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc034.run                      conc034 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc039.run                      conc039 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc040.run                      conc040 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/conc051.run                      conc051 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/fed001.run                              fed001 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi002.run                              ffi002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi005.run                              ffi005 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi006.run                              ffi006 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi007.run                              ffi007 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi008.run                              ffi008 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi010.run                              ffi010 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi011.run                              ffi011 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi012.run                              ffi012 [ghc.stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi013.run                              ffi013 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi016.run                              ffi016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi019.run                              ffi019 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi020.run                              ffi020 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi021.run                              ffi021 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/ffi023.run                              ffi023 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/foundation.run                      foundation [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/hs_try_putmvar002.run            hs_try_putmvar002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/mask001.run                      mask001 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/mask002.run                      mask002 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/massive_array.run               massive_array [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/numrun016.run                       numrun016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/PopCnt.run                          PopCnt [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/quotRem2Large.run                   quotRem2Large [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/readMVar1.run                    readMVar1 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/rts_clearMemory.run                     rts_clearMemory [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T10518.run                      T10518 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T10667.run                      T10667 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T12355.run                      T12355 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T12622.run                          T12622 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T12757.run                          T12757 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T12855.run                          T12855 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T13825-unit.run                     T13825-unit [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T14624.run                              T14624 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/primops/should_run/T14664.run                          T14664 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T14754.run                          T14754 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T15301.run                          T15301 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T15696_3.run                        T15696_3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T15892.run                          T15892 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/primops/should_compile/T16293a.run                     T16293a [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T1679.run                               T1679 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T17303.run                          T17303 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T17920.run                          T17920 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T18227A.run                     T18227A [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T18359.run                          T18359 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T18499.run                          T18499 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T18509.run                          T18509 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T18604.run                          T18604 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T19237.run                              T19237 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T20291.run                          T20291 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T20735/T20735.run                   T20735 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T21141.run                          T21141 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T21305.run                              T21305 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T22671.run                          T22671 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T22798.run                          T22798 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/primops/should_run/T23071.run                          T23071 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T23146/T23146.run                   T23146 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T24245.run                          T24245 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T24314.run                              T24314 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T24598.run                              T24598 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T24598b.run                             T24598b [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T24598c.run                             T24598c [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T2469.run                               T2469 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T24818.run                              T24818 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T25364.run                          T25364 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T2594.run                               T2594 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T26230.run                          T26230 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T26537.run                          T26537 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T3132.run                       T3132 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T3207.run                           T3207 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T3286.run                       T3286 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/T367_letnoescape.run             T367_letnoescape [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/T4030.run                        T4030 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T4038.run                               T4038 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T4221.run                               T4221 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/primops/should_run/T4442.run                           T4442 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T493.run                                T493 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T5149.run                           T5149 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T5402.run                               T5402 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T5594.run                               T5594 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T5863.run                           T5863 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/T5866.run                        T5866 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T5900.run                           T5900 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/simplCore/should_run/T5920.run                         T5920 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T7170.run                               T7170 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T7574.run                       T7574 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_run/T7600.run                           T7600 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/T7970.run                        T7970 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/numeric/should_run/T8726.run                           T8726 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/ffi/should_run/T9274.run                               T9274 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/codeGen/should_compile/T9329.run                       T9329 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/throwto002.run                   throwto002 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/throwto003.run                   throwto003 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/concurrent/should_run/tryReadMVar2.run                 tryReadMVar2 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc/.build/tmp/stock-ghc-testsuite-20261103T131845Z/tmp/ghctest-y6esro8v/test   spaces/primops/should_run/UnalignedAddrPrimOps.run            UnalignedAddrPrimOps [bad exit code (4)] (normal)
```

## Per-suite breakdown

| suite | declarations | expected passes | unexpected failures | unexpected passes | framework failures |
| --- | ---: | ---: | ---: | ---: | ---: |
| `codeGen/should_run` | 175 | 132 | 31 | 0 | 0 |
| `codeGen/should_compile` | 58 | 33 | 9 | 0 | 0 |
| `codeGen/should_fail` | 17 | 14 | 0 | 0 | 0 |
| `primops/should_run` | 53 | 48 | 4 | 0 | 0 |
| `primops/should_compile` | 11 | 10 | 1 | 0 | 0 |
| `numeric/should_run` | 69 | 48 | 18 | 0 | 0 |
| `numeric/should_compile` | 21 | 18 | 0 | 0 | 0 |
| `simplCore/should_run` | 90 | 7 | 1 | 0 | 0 |
| `concurrent/should_run` | 102 | 51 | 31 | 0 | 0 |
| `ffi/should_run` | 74 | 29 | 35 | 0 | 0 |

## Failure / skip breakdown

- Skipped (harness conditions, ways, foreign builds): `332`
- Expected failures: `4`
- Missing libraries: `0`
- Unexpected stat failures: `0`
- Fragile: `2`
- Framework warnings: `0`

### Unexpected failures (130)

- `codeGen/should_compile/T10518`
- `codeGen/should_compile/T10667`
- `codeGen/should_compile/T12355`
- `codeGen/should_compile/T18227A`
- `codeGen/should_compile/T3132`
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
- `codeGen/should_run/T14754`
- `codeGen/should_run/T15696_3`
- `codeGen/should_run/T15892`
- `codeGen/should_run/T17920`
- `codeGen/should_run/T20735`
- `codeGen/should_run/T21141`
- `codeGen/should_run/T22798`
- `codeGen/should_run/T23146`
- `codeGen/should_run/T25364`
- `codeGen/should_run/T26537`
- `codeGen/should_run/T3207`
- `codeGen/should_run/T5149`
- `codeGen/should_run/T5900`
- `codeGen/should_run/T7600`
- `codeGen/should_run/cgrun022`
- `codeGen/should_run/cgrun025`
- `codeGen/should_run/cgrun026`
- `codeGen/should_run/cgrun044`
- `codeGen/should_run/cgrun058`
- `codeGen/should_run/cgrun059`
- `codeGen/should_run/cgrun066`
- `codeGen/should_run/cgrun069`
- `codeGen/should_run/cgrun070`
- `codeGen/should_run/compareByteArrays`
- `concurrent/should_run/AtomicPrimops`
- `concurrent/should_run/T367_letnoescape`
- `concurrent/should_run/T4030`
- `concurrent/should_run/T5866`
- `concurrent/should_run/T7970`
- `concurrent/should_run/allocLimit1`
- `concurrent/should_run/allocLimit2`
- `concurrent/should_run/allocLimit3`
- `concurrent/should_run/allocLimit4`
- `concurrent/should_run/conc002`
- `concurrent/should_run/conc004`
- `concurrent/should_run/conc012`
- `concurrent/should_run/conc013`
- `concurrent/should_run/conc018`
- `concurrent/should_run/conc019`
- `concurrent/should_run/conc021`
- `concurrent/should_run/conc024`
- `concurrent/should_run/conc025`
- `concurrent/should_run/conc031`
- `concurrent/should_run/conc033`
- `concurrent/should_run/conc034`
- `concurrent/should_run/conc039`
- `concurrent/should_run/conc040`
- `concurrent/should_run/conc051`
- `concurrent/should_run/hs_try_putmvar002`
- `concurrent/should_run/mask001`
- `concurrent/should_run/mask002`
- `concurrent/should_run/readMVar1`
- `concurrent/should_run/throwto002`
- `concurrent/should_run/throwto003`
- `concurrent/should_run/tryReadMVar2`
- `ffi/should_run/T14624`
- `ffi/should_run/T1679`
- `ffi/should_run/T19237`
- `ffi/should_run/T21305`
- `ffi/should_run/T24314`
- `ffi/should_run/T24598`
- `ffi/should_run/T24598b`
- `ffi/should_run/T24598c`
- `ffi/should_run/T2469`
- `ffi/should_run/T24818`
- `ffi/should_run/T2594`
- `ffi/should_run/T4038`
- `ffi/should_run/T4221`
- `ffi/should_run/T493`
- `ffi/should_run/T5402`
- `ffi/should_run/T5594`
- `ffi/should_run/T7170`
- `ffi/should_run/T9274`
- `ffi/should_run/capi_value`
- `ffi/should_run/fed001`
- `ffi/should_run/ffi002`
- `ffi/should_run/ffi005`
- `ffi/should_run/ffi006`
- `ffi/should_run/ffi007`
- `ffi/should_run/ffi008`
- `ffi/should_run/ffi010`
- `ffi/should_run/ffi011`
- `ffi/should_run/ffi012`
- `ffi/should_run/ffi013`
- `ffi/should_run/ffi016`
- `ffi/should_run/ffi019`
- `ffi/should_run/ffi020`
- `ffi/should_run/ffi021`
- `ffi/should_run/ffi023`
- `ffi/should_run/rts_clearMemory`
- `numeric/should_run/CarryOverflow`
- `numeric/should_run/T15301`
- `numeric/should_run/T17303`
- `numeric/should_run/T18359`
- `numeric/should_run/T18499`
- `numeric/should_run/T18509`
- `numeric/should_run/T18604`
- `numeric/should_run/T20291`
- `numeric/should_run/T22671`
- `numeric/should_run/T24245`
- `numeric/should_run/T26230`
- `numeric/should_run/T5863`
- `numeric/should_run/T8726`
- `numeric/should_run/arith011`
- `numeric/should_run/arith016`
- `numeric/should_run/foundation`
- `numeric/should_run/numrun016`
- `numeric/should_run/quotRem2Large`
- `primops/should_compile/T16293a`
- `primops/should_run/T14664`
- `primops/should_run/T23071`
- `primops/should_run/T4442`
- `primops/should_run/UnalignedAddrPrimOps`
- `simplCore/should_run/T5920`

### Unexpected passes (0)

- none

### Framework failures (0)

- none

Per-test records: `520` (sorted by suite, test).

