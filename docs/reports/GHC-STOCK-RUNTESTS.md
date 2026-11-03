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
  --config-file /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/tests/ghc-testsuite/jvm-fast-config.py \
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
TEST="AtomicPrimops CCallConv CarryOverflow CgStaticPointers CgStaticPointersNoFullLazyness CheckBoundsCompareByteArray CheckBoundsCompareByteArray2 CheckBoundsCompareByteArray3 CheckBoundsCopyByteArray CheckBoundsIndexArray CheckBoundsOK CheckBoundsReadInt64Array CheckBoundsReadInt8Array CheckBoundsReadSmallArray CheckBoundsReadWord64Array CheckBoundsReadWord8ArrayAsInt32 CheckBoundsReadWord8ArrayAsWord32 CheckBoundsWriteArray CheckOverlapCopyAddrToByteArray CheckOverlapCopyByteArray FMA_Primops PopCnt PrimFFIInt16 PrimFFIInt32 PrimFFIInt8 PrimFFIWord16 PrimFFIWord32 PrimFFIWord8 T10245 T10481 T10518 T10667 T10678 T10962 T12134 T12355 T12614 T12622 T12757 T12855 T1288 T13825-unit T14373 T14373b T14373c T14373d T14619 T14624 T14664 T14754 T15301 T15696_3 T15892 T16293a T16402 T16650a T16650b T16650c T16650d T1679 T16893 T17303 T17471 T17920 T18227A T18359 T18499 T18509 T18527 T18604 T19237 T19769 T1980 T20137 T20291 T20735 T21141 T21305 T22671 T2276 T22798 T23034 T23071 T23146 T24245 T24314 T24598 T24598b T24598c T2469 T24818 T25364 T2594 T26230 T26537 T2838 T2910 T2910a T2917a T3132 T3207 T3279 T3286 T367_letnoescape T4012 T4030 T4038 T4221 T4442 T457 T4811 T4813 T493 T5149 T5238 T5402 T5421 T5587 T5594 T5625 T5626 T5863 T5866 T5900 T5920 T7170 T7319 T7574 T7600 T7970 T8083 T8726 T9274 T9329 UnalignedAddrPrimOps UnliftedNewtypesByteArrayOffset allocLimit1 allocLimit2 allocLimit3 allocLimit4 allowinterrupt001 arith003 arith011 arith016 async001 capi_value cg007 cgrun016 cgrun022 cgrun025 cgrun026 cgrun035 cgrun044 cgrun045 cgrun051 cgrun058 cgrun059 cgrun066 cgrun069 cgrun070 cgrun078 compareByteArrays conc002 conc003 conc004 conc006 conc007 conc008 conc009 conc010 conc012 conc013 conc014 conc015a conc016 conc017 conc017a conc018 conc019 conc020 conc021 conc022 conc024 conc025 conc026 conc027 conc028 conc029 conc030 conc031 conc032 conc033 conc034 conc035 conc039 conc040 conc041 conc042 conc043 conc051 conc064 conc067 conc068 conc071 conc073 fed001 ffi002 ffi003 ffi005 ffi006 ffi007 ffi008 ffi010 ffi011 ffi012 ffi013 ffi015 ffi016 ffi018 ffi019 ffi020 ffi021 ffi023 ffi_parsing_001 foundation fptr01 fptr02 fptrfail01 hs_try_putmvar002 mask001 mask002 massive_array numrun009 numrun012 numrun016 quotRem2Large readMVar1 readMVar2 readMVar3 rts_clearMemory throwto002 throwto003 tryReadMVar1 tryReadMVar2"

SUMMARY for test run started at Tue Nov  3 19:07:09 2026 
0:20:18.713679 spent to go through
     677 total tests, which gave rise to
     858 test cases, of which
     334 were skipped
       0 had missing libraries

     274 expected passes
       4 expected failures

       0 caused framework failures
       0 caused framework warnings
       0 unexpected passes
     244 unexpected failures
       0 unexpected stat failures
       2 fragile tests

Unexpected failures:
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/allocLimit1.run                      allocLimit1 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/allocLimit2.run                      allocLimit2 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/allocLimit3.run                      allocLimit3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/allocLimit4.run                      allocLimit4 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/allowinterrupt001.run                allowinterrupt001 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/arith003.run                            arith003 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/arith011.run                            arith011 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/arith016.run                            arith016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/async001.run                         async001 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/AtomicPrimops.run                    AtomicPrimops [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/capi_value.run                              capi_value [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/CarryOverflow.run                       CarryOverflow [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/CCallConv.run                           CCallConv [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/cg007.run                           cg007 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun016.run                            cgrun016 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun022.run                            cgrun022 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun025.run                            cgrun025 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun026.run                            cgrun026 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun035.run                            cgrun035 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun044.run                            cgrun044 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun045.run                            cgrun045 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun051.run                            cgrun051 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun058.run                            cgrun058 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun059.run                            cgrun059 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun066.run                            cgrun066 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun069.run                            cgrun069 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun070.run                            cgrun070 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/cgrun078.run                            cgrun078 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/CgStaticPointers.run                    CgStaticPointers [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/CgStaticPointersNoFullLazyness.run      CgStaticPointersNoFullLazyness [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsCompareByteArray.run        CheckBoundsCompareByteArray [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsCompareByteArray2.run       CheckBoundsCompareByteArray2 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsCompareByteArray3.run       CheckBoundsCompareByteArray3 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsCopyByteArray.run           CheckBoundsCopyByteArray [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsIndexArray.run              CheckBoundsIndexArray [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/CheckBoundsOK.run                       CheckBoundsOK [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadInt64Array.run          CheckBoundsReadInt64Array [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadInt8Array.run           CheckBoundsReadInt8Array [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadSmallArray.run          CheckBoundsReadSmallArray [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadWord64Array.run         CheckBoundsReadWord64Array [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadWord8ArrayAsInt32.run   CheckBoundsReadWord8ArrayAsInt32 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsReadWord8ArrayAsWord32.run  CheckBoundsReadWord8ArrayAsWord32 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckBoundsWriteArray.run              CheckBoundsWriteArray [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckOverlapCopyAddrToByteArray.run    CheckOverlapCopyAddrToByteArray [bad exit code (0)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_fail/CheckOverlapCopyByteArray.run          CheckOverlapCopyByteArray [bad exit code (0)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/compareByteArrays.run                   compareByteArrays [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc002.run                          conc002 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc003.run                          conc003 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc004.run                          conc004 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc006.run                          conc006 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc007.run                          conc007 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc008.run                          conc008 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc009.run                          conc009 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc010.run                          conc010 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc012.run                          conc012 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc013.run                          conc013 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc014.run                          conc014 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc015a.run                         conc015a [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc016.run                          conc016 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc017.run                          conc017 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc017a.run                         conc017a [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc018.run                          conc018 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc019.run                          conc019 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc020.run                          conc020 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc021.run                          conc021 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc022.run                          conc022 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc024.run                          conc024 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc025.run                          conc025 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc026.run                          conc026 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc027.run                          conc027 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc028.run                          conc028 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc029.run                          conc029 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc030.run                          conc030 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc031.run                          conc031 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc032.run                          conc032 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc033.run                          conc033 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc034.run                          conc034 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc035.run                          conc035 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc039.run                          conc039 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc040.run                          conc040 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc041.run                          conc041 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc042.run                          conc042 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc043.run                          conc043 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc051.run                          conc051 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc064.run                          conc064 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc067.run                          conc067 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc068.run                          conc068 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc071.run                          conc071 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/conc073.run                          conc073 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/fed001.run                                  fed001 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi002.run                                  ffi002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi003.run                                  ffi003 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi005.run                                  ffi005 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi006.run                                  ffi006 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi007.run                                  ffi007 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi008.run                                  ffi008 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi010.run                                  ffi010 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi011.run                                  ffi011 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi012.run                                  ffi012 [ghc.stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi013.run                                  ffi013 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi015.run                                  ffi015 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi016.run                                  ffi016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi018.run                                  ffi018 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi019.run                                  ffi019 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi020.run                                  ffi020 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi021.run                                  ffi021 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi023.run                                  ffi023 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/ffi_parsing_001.run                         ffi_parsing_001 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/FMA_Primops.run                         FMA_Primops [bad exit code (1)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/foundation.run                          foundation [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/fptr01.run                                  fptr01 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/fptr02.run                                  fptr02 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/fptrfail01.run                              fptrfail01 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/hs_try_putmvar002.run                hs_try_putmvar002 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/mask001.run                          mask001 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/mask002.run                          mask002 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/massive_array.run                   massive_array [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/numrun009.run                           numrun009 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/numrun012.run                           numrun012 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/numrun016.run                           numrun016 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/PopCnt.run                              PopCnt [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIInt16.run                            PrimFFIInt16 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIInt32.run                            PrimFFIInt32 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIInt8.run                             PrimFFIInt8 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIWord16.run                           PrimFFIWord16 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIWord32.run                           PrimFFIWord32 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/PrimFFIWord8.run                            PrimFFIWord8 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/quotRem2Large.run                       quotRem2Large [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/readMVar1.run                        readMVar1 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/readMVar2.run                        readMVar2 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/readMVar3.run                        readMVar3 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/rts_clearMemory.run                         rts_clearMemory [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T10245.run                              T10245 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T10481.run                              T10481 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T10518.run                          T10518 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T10667.run                          T10667 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T10678.run                              T10678 [[Errno 2] No such file or directory: '/Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T10678.run/T10678.stats'] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T10962.run                              T10962 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T12134.run                                  T12134 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T12355.run                          T12355 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T12614.run                                  T12614 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T12622.run                              T12622 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T12757.run                              T12757 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T12855.run                              T12855 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T1288.run                                   T1288 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T13825-unit.run                         T13825-unit [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T14373.run                          T14373 [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T14373b.run                         T14373b [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T14373c.run                         T14373c [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T14373d.run                         T14373d [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T14619.run                              T14619 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T14624.run                                  T14624 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T14664.run                              T14664 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T14754.run                              T14754 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T15301.run                              T15301 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T15696_3.run                            T15696_3 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T15892.run                              T15892 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_compile/T16293a.run                         T16293a [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_compile/T16402.run                          T16402 [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T16650a.run                                 T16650a [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T16650b.run                                 T16650b [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T16650c.run                                 T16650c [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T16650d.run                                 T16650d [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T1679.run                                   T1679 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/simplCore/should_run/T16893/T16893.run                     T16893 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T17303.run                              T17303 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T17471.run                                  T17471 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T17920.run                              T17920 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T18227A.run                         T18227A [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T18359.run                              T18359 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T18499.run                              T18499 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T18509.run                              T18509 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T18527.run                              T18527 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T18604.run                              T18604 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T19237.run                                  T19237 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_compile/T19769.run                          T19769 [stderr mismatch] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T1980.run                            T1980 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T20137/T20137.run                       T20137 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T20291.run                              T20291 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T20735/T20735.run                       T20735 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T21141.run                              T21141 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T21305.run                                  T21305 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T22671.run                              T22671 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T2276.run                                   T2276 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T22798.run                              T22798 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T23034.run                              T23034 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T23071.run                              T23071 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T23146/T23146.run                       T23146 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T24245.run                              T24245 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T24314.run                                  T24314 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T24598.run                                  T24598 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T24598b.run                                 T24598b [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T24598c.run                                 T24598c [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T2469.run                                   T2469 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T24818.run                                  T24818 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T25364.run                              T25364 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T2594.run                                   T2594 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T26230.run                              T26230 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T26537.run                              T26537 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T2838.run                               T2838 [bad stdout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T2910.run                            T2910 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T2910a.run                           T2910a [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T2917a.run                                  T2917a [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T3132.run                           T3132 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T3207.run                               T3207 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T3279.run                            T3279 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T3286.run                           T3286 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T367_letnoescape.run                 T367_letnoescape [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T4012.run                                   T4012 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T4030.run                            T4030 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T4038.run                                   T4038 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T4221.run                                   T4221 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/T4442.run                               T4442 [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/simplCore/should_run/T457.run                              T457 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T4811.run                            T4811 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T4813.run                            T4813 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T493.run                                    T493 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T5149.run                               T5149 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T5238.run                            T5238 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T5402.run                                   T5402 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T5421.run                            T5421 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/simplCore/should_run/T5587.run                             T5587 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T5594.run                                   T5594 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/simplCore/should_run/T5625.run                             T5625 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T5626.run                               T5626 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T5863.run                               T5863 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T5866.run                            T5866 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T5900.run                               T5900 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/simplCore/should_run/T5920.run                             T5920 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T7170.run                                   T7170 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T7319.run                               T7319 [bad stderr] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T7574.run                           T7574 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_run/T7600.run                               T7600 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/T7970.run                            T7970 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T8083.run                                   T8083 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/numeric/should_run/T8726.run                               T8726 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/T9274.run                                   T9274 [bad exit code (3)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/codeGen/should_compile/T9329.run                           T9329 [exit code non-0] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/throwto002.run                       throwto002 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/throwto003.run                       throwto003 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/tryReadMVar1.run                     tryReadMVar1 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/concurrent/should_run/tryReadMVar2.run                     tryReadMVar2 [bad exit code (99): test timeout] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/primops/should_run/UnalignedAddrPrimOps.run                UnalignedAddrPrimOps [bad exit code (4)] (normal)
   /Users/angerman/Projects/zw3rk/jvm-ghc-wt-muse-scheduling-current-20261031/.build/tmp/stock-ghc-testsuite-20261103T100700Z/tmp/ghctest-aofqh7c2/test   spaces/ffi/should_run/UnliftedNewtypesByteArrayOffset.run         UnliftedNewtypesByteArrayOffset [exit code non-0] (normal)
```

## Per-suite breakdown

| suite | declarations | expected passes | unexpected failures | unexpected passes | framework failures |
| --- | ---: | ---: | ---: | ---: | ---: |
| `codeGen/should_run` | 175 | 115 | 46 | 0 | 0 |
| `codeGen/should_compile` | 58 | 28 | 14 | 0 | 0 |
| `codeGen/should_fail` | 17 | 0 | 14 | 0 | 0 |
| `primops/should_run` | 53 | 45 | 7 | 0 | 0 |
| `primops/should_compile` | 11 | 10 | 1 | 0 | 0 |
| `numeric/should_run` | 69 | 44 | 22 | 0 | 0 |
| `numeric/should_compile` | 21 | 16 | 2 | 0 | 0 |
| `simplCore/should_run` | 90 | 3 | 5 | 0 | 0 |
| `concurrent/should_run` | 102 | 10 | 72 | 0 | 0 |
| `ffi/should_run` | 74 | 3 | 61 | 0 | 0 |

## Failure / skip breakdown

- Skipped (harness conditions, ways, foreign builds): `334`
- Expected failures: `4`
- Missing libraries: `0`
- Unexpected stat failures: `0`
- Fragile: `2`
- Framework warnings: `0`

### Unexpected failures (244)

- `codeGen/should_compile/T10518`
- `codeGen/should_compile/T10667`
- `codeGen/should_compile/T12355`
- `codeGen/should_compile/T14373`
- `codeGen/should_compile/T14373b`
- `codeGen/should_compile/T14373c`
- `codeGen/should_compile/T14373d`
- `codeGen/should_compile/T18227A`
- `codeGen/should_compile/T3132`
- `codeGen/should_compile/T3286`
- `codeGen/should_compile/T7574`
- `codeGen/should_compile/T9329`
- `codeGen/should_compile/cg007`
- `codeGen/should_compile/massive_array`
- `codeGen/should_fail/CheckBoundsCompareByteArray`
- `codeGen/should_fail/CheckBoundsCompareByteArray2`
- `codeGen/should_fail/CheckBoundsCompareByteArray3`
- `codeGen/should_fail/CheckBoundsCopyByteArray`
- `codeGen/should_fail/CheckBoundsIndexArray`
- `codeGen/should_fail/CheckBoundsReadInt64Array`
- `codeGen/should_fail/CheckBoundsReadInt8Array`
- `codeGen/should_fail/CheckBoundsReadSmallArray`
- `codeGen/should_fail/CheckBoundsReadWord64Array`
- `codeGen/should_fail/CheckBoundsReadWord8ArrayAsInt32`
- `codeGen/should_fail/CheckBoundsReadWord8ArrayAsWord32`
- `codeGen/should_fail/CheckBoundsWriteArray`
- `codeGen/should_fail/CheckOverlapCopyAddrToByteArray`
- `codeGen/should_fail/CheckOverlapCopyByteArray`
- `codeGen/should_run/CCallConv`
- `codeGen/should_run/CgStaticPointers`
- `codeGen/should_run/CgStaticPointersNoFullLazyness`
- `codeGen/should_run/CheckBoundsOK`
- `codeGen/should_run/PopCnt`
- `codeGen/should_run/T10245`
- `codeGen/should_run/T12622`
- `codeGen/should_run/T12757`
- `codeGen/should_run/T12855`
- `codeGen/should_run/T13825-unit`
- `codeGen/should_run/T14619`
- `codeGen/should_run/T14754`
- `codeGen/should_run/T15696_3`
- `codeGen/should_run/T15892`
- `codeGen/should_run/T17920`
- `codeGen/should_run/T18527`
- `codeGen/should_run/T20137`
- `codeGen/should_run/T20735`
- `codeGen/should_run/T21141`
- `codeGen/should_run/T22798`
- `codeGen/should_run/T23034`
- `codeGen/should_run/T23146`
- `codeGen/should_run/T25364`
- `codeGen/should_run/T26537`
- `codeGen/should_run/T2838`
- `codeGen/should_run/T3207`
- `codeGen/should_run/T5149`
- `codeGen/should_run/T5626`
- `codeGen/should_run/T5900`
- `codeGen/should_run/T7319`
- `codeGen/should_run/T7600`
- `codeGen/should_run/cgrun016`
- `codeGen/should_run/cgrun022`
- `codeGen/should_run/cgrun025`
- `codeGen/should_run/cgrun026`
- `codeGen/should_run/cgrun035`
- `codeGen/should_run/cgrun044`
- `codeGen/should_run/cgrun045`
- `codeGen/should_run/cgrun051`
- `codeGen/should_run/cgrun058`
- `codeGen/should_run/cgrun059`
- `codeGen/should_run/cgrun066`
- `codeGen/should_run/cgrun069`
- `codeGen/should_run/cgrun070`
- `codeGen/should_run/cgrun078`
- `codeGen/should_run/compareByteArrays`
- `concurrent/should_run/AtomicPrimops`
- `concurrent/should_run/T1980`
- `concurrent/should_run/T2910`
- `concurrent/should_run/T2910a`
- `concurrent/should_run/T3279`
- `concurrent/should_run/T367_letnoescape`
- `concurrent/should_run/T4030`
- `concurrent/should_run/T4811`
- `concurrent/should_run/T4813`
- `concurrent/should_run/T5238`
- `concurrent/should_run/T5421`
- `concurrent/should_run/T5866`
- `concurrent/should_run/T7970`
- `concurrent/should_run/allocLimit1`
- `concurrent/should_run/allocLimit2`
- `concurrent/should_run/allocLimit3`
- `concurrent/should_run/allocLimit4`
- `concurrent/should_run/allowinterrupt001`
- `concurrent/should_run/async001`
- `concurrent/should_run/conc002`
- `concurrent/should_run/conc003`
- `concurrent/should_run/conc004`
- `concurrent/should_run/conc006`
- `concurrent/should_run/conc007`
- `concurrent/should_run/conc008`
- `concurrent/should_run/conc009`
- `concurrent/should_run/conc010`
- `concurrent/should_run/conc012`
- `concurrent/should_run/conc013`
- `concurrent/should_run/conc014`
- `concurrent/should_run/conc015a`
- `concurrent/should_run/conc016`
- `concurrent/should_run/conc017`
- `concurrent/should_run/conc017a`
- `concurrent/should_run/conc018`
- `concurrent/should_run/conc019`
- `concurrent/should_run/conc020`
- `concurrent/should_run/conc021`
- `concurrent/should_run/conc022`
- `concurrent/should_run/conc024`
- `concurrent/should_run/conc025`
- `concurrent/should_run/conc026`
- `concurrent/should_run/conc027`
- `concurrent/should_run/conc028`
- `concurrent/should_run/conc029`
- `concurrent/should_run/conc030`
- `concurrent/should_run/conc031`
- `concurrent/should_run/conc032`
- `concurrent/should_run/conc033`
- `concurrent/should_run/conc034`
- `concurrent/should_run/conc035`
- `concurrent/should_run/conc039`
- `concurrent/should_run/conc040`
- `concurrent/should_run/conc041`
- `concurrent/should_run/conc042`
- `concurrent/should_run/conc043`
- `concurrent/should_run/conc051`
- `concurrent/should_run/conc064`
- `concurrent/should_run/conc067`
- `concurrent/should_run/conc068`
- `concurrent/should_run/conc071`
- `concurrent/should_run/conc073`
- `concurrent/should_run/hs_try_putmvar002`
- `concurrent/should_run/mask001`
- `concurrent/should_run/mask002`
- `concurrent/should_run/readMVar1`
- `concurrent/should_run/readMVar2`
- `concurrent/should_run/readMVar3`
- `concurrent/should_run/throwto002`
- `concurrent/should_run/throwto003`
- `concurrent/should_run/tryReadMVar1`
- `concurrent/should_run/tryReadMVar2`
- `ffi/should_run/PrimFFIInt16`
- `ffi/should_run/PrimFFIInt32`
- `ffi/should_run/PrimFFIInt8`
- `ffi/should_run/PrimFFIWord16`
- `ffi/should_run/PrimFFIWord32`
- `ffi/should_run/PrimFFIWord8`
- `ffi/should_run/T12134`
- `ffi/should_run/T12614`
- `ffi/should_run/T1288`
- `ffi/should_run/T14624`
- `ffi/should_run/T16650a`
- `ffi/should_run/T16650b`
- `ffi/should_run/T16650c`
- `ffi/should_run/T16650d`
- `ffi/should_run/T1679`
- `ffi/should_run/T17471`
- `ffi/should_run/T19237`
- `ffi/should_run/T21305`
- `ffi/should_run/T2276`
- `ffi/should_run/T24314`
- `ffi/should_run/T24598`
- `ffi/should_run/T24598b`
- `ffi/should_run/T24598c`
- `ffi/should_run/T2469`
- `ffi/should_run/T24818`
- `ffi/should_run/T2594`
- `ffi/should_run/T2917a`
- `ffi/should_run/T4012`
- `ffi/should_run/T4038`
- `ffi/should_run/T4221`
- `ffi/should_run/T493`
- `ffi/should_run/T5402`
- `ffi/should_run/T5594`
- `ffi/should_run/T7170`
- `ffi/should_run/T8083`
- `ffi/should_run/T9274`
- `ffi/should_run/UnliftedNewtypesByteArrayOffset`
- `ffi/should_run/capi_value`
- `ffi/should_run/fed001`
- `ffi/should_run/ffi002`
- `ffi/should_run/ffi003`
- `ffi/should_run/ffi005`
- `ffi/should_run/ffi006`
- `ffi/should_run/ffi007`
- `ffi/should_run/ffi008`
- `ffi/should_run/ffi010`
- `ffi/should_run/ffi011`
- `ffi/should_run/ffi012`
- `ffi/should_run/ffi013`
- `ffi/should_run/ffi015`
- `ffi/should_run/ffi016`
- `ffi/should_run/ffi018`
- `ffi/should_run/ffi019`
- `ffi/should_run/ffi020`
- `ffi/should_run/ffi021`
- `ffi/should_run/ffi023`
- `ffi/should_run/ffi_parsing_001`
- `ffi/should_run/fptr01`
- `ffi/should_run/fptr02`
- `ffi/should_run/fptrfail01`
- `ffi/should_run/rts_clearMemory`
- `numeric/should_compile/T16402`
- `numeric/should_compile/T19769`
- `numeric/should_run/CarryOverflow`
- `numeric/should_run/T10962`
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
- `numeric/should_run/arith003`
- `numeric/should_run/arith011`
- `numeric/should_run/arith016`
- `numeric/should_run/foundation`
- `numeric/should_run/numrun009`
- `numeric/should_run/numrun012`
- `numeric/should_run/numrun016`
- `numeric/should_run/quotRem2Large`
- `primops/should_compile/T16293a`
- `primops/should_run/FMA_Primops`
- `primops/should_run/T10481`
- `primops/should_run/T10678`
- `primops/should_run/T14664`
- `primops/should_run/T23071`
- `primops/should_run/T4442`
- `primops/should_run/UnalignedAddrPrimOps`
- `simplCore/should_run/T16893`
- `simplCore/should_run/T457`
- `simplCore/should_run/T5587`
- `simplCore/should_run/T5625`
- `simplCore/should_run/T5920`

### Unexpected passes (0)

- none

### Framework failures (0)

- none

Per-test records: `520` (sorted by suite, test).

