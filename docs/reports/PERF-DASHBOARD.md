# JVM/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(JVM/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

## Snapshots

| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | Warm geomean | log10 | Cold geomean |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | 2026-11-09T00:00:00Z | `d860ad7db` | Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign) | 33 | 67.9x | 1.832 | 40.1x |
| `2026-11-10-post-wave2` | 2026-11-10T00:46:07Z | `000ccf3c7` | Post-Wave-1+2 master (WT-1A/1B/1C/2/LOCAL-LOOPS/6) | 33 | 56.8x | 1.754 | 26.8x |
| `2026-11-10-post-wave3` | 2026-11-11T03:39:35Z | `a8f18c6ca` | Post-Wave-3 master (W3-1..W3-7) | 33 | 48.3x | 1.684 | 37.4x |
| `2026-11-11-post-wave4` | 2026-11-11T07:40:14Z | `7d2f20860` | Post-Wave-4 (W4-1 direct call + W4-2b BigNat + W4-3 ByteArray + W4-6 MVar/Scheduler + nofib 112/118) | 33 | 50.3x | 1.702 | 33.2x |
| `2026-11-11-post-wave5` | 2026-11-11T15:29:01Z | `9ab3a14d0` | Post-Wave-5 (W5-1 -O2 closures + W5-2 44 BigNat intrinsics + W5-3 census/unwind + W5-4 nofib 114/118) | 33 | 51.0x | 1.708 | 35.4x |
| `2026-11-12-post-wave5-darwin3` | 2026-11-12T06:00:00Z | `9ab3a14d0` | Post-Wave-5 silent host (darwin-3: baseline re-measure @ 9ab3a14d0) | 35 | 24.7x | 1.393 | 19.2x |
| `2026-11-12-post-wave6-darwin3` | 2026-11-12T06:30:00Z | `a92d4580f` | Post-Wave-6 silent host (darwin-3: flat thunks + BigNat/Show + FFI/STM) | 35 | 24.7x | 1.393 | 20.0x |
| `2026-11-12-post-wave7-darwin3` | 2026-11-12T07:00:00Z | `54a43b33a` | Post-Wave-7 silent host (darwin-3: boot refresh + Con1/Con2 + STM/MVar + ByteArray/Addr) | 35 | 18.6x | 1.269 | 17.7x |
| `2026-11-12-post-wave8-darwin3` | 2026-11-12T08:00:00Z | `123316378` | Post-Wave-8 silent host (darwin-3: O(1) ThrowToWaitIndex + unboxed IS/NS + proven-WHNF/Thunk + FFI DowncallPlan) | 35 | 16.5x | 1.217 | 18.0x |
| `2026-11-12-post-wave9-darwin3` | 2026-11-12T16:14:44Z | `b096ae270` | Post-Wave-9 (darwin-3 contended load ~9: limb BigNat + List/ThreadId intrinsics + join/case regions + PAP/Stack fast paths + packaged fastRuntime) | 35 | 17.5x | 1.243 | 19.8x |
| `2026-11-13-post-wave10-darwin3` | 2026-11-13T04:01:37Z | `fd8a256c0` | Post-Wave-10 silent host (darwin-3: owner-inbox ingress + 511-rep PAP/Apply + BigNat Knuth-D/10^19 show + hoisted PAP/Addr scalarization + 1-downcall FFI + inline MVar) | 35 | 12.5x | 1.097 | 14.6x |
| `2026-11-13-post-wave11-darwin3` | 2026-11-13T08:56:32Z | `33d78098a` | Post-Wave-11 silent host (darwin-3: scalar $direct + tableswitch/lookupswitch + single-cast readFields + Base Int intrinsics + zero-box BigNat/Stein GCD/D&C show + FFM critical(false) + flat ContinuationCapture + flat 1-2 Pap/Apply + CompactObjectHeaders) | 35 | 11.7x | 1.067 | 15.2x |
| `2026-11-13-post-wave12-darwin3` | 2026-11-13T11:57:55Z | `549703040` | Post-Wave-12 (darwin-3: ParallelGC/ZGC/Graal25 matrix + FFM critical(true) heap ByteArray + alloc-charge coalescing/nursery + local fuel/cold outlining/multi-join/Info directEntry + slim Con/CHARLIKE/INTLIKE + BigNat Montgomery powMod + thin native launcher) | 35 | 15.0x | 1.175 | 11.9x |
| `2026-11-13-post-wave13-darwin3` | 2026-11-13T15:18:30Z | `609f39083` | Post Wave 13 (RtsSwitchPoints, ADR 0022 lock-free ByteArray, ADR 0012 invokedynamic PIC + slim/2-lane Addr#) | 35 | 16.1x | 1.208 | 18.1x |
| `2026-11-13-post-wave14-darwin3` | 2026-11-13T18:21:33Z | `7c77cb7b6` | Post Wave 14 (ADR 0013 24-32B sealed Thunk, GOAL-0023 Capability scratch + parked handoff, shadow frames + $pure workers) | 36 | 15.6x | 1.194 | 18.1x |
| `2026-11-13-post-wave15-darwin3` | 2026-11-13T22:37:53Z | `87abb8f82` | Post Wave 15 (PapSpecializer hidden-class specialization, Ennals-PJ OptimisticEval, CoW prompt-segmented stacks, lazy cold shards + Leyden AOTCache + Valhalla/Truffle R&D) | 35 | 13.9x | 1.144 | 16.2x |
| `2026-11-14-post-wave16-darwin3` | 2026-11-14T02:41:55Z | `0d51961b0` | Post Wave 16 (SHA-stamped boot-archive refresh, Con.boxInt EA, FFI leaf verifier, PapSpecializer $direct + CombinatorSpecializer, ADR 0022 D2b 2-obj ByteArray, BigNat/Ratio IS spec, $pureRec recursive workers, 16-stripe Weak) | 35 | 12.4x | 1.093 | 15.9x |
| `2026-11-14-post-wave17-darwin3` | 2026-11-14T11:23:11Z | `9688bc068` | Post Wave 17 + Hotfixes (ImportBootstrap, RegionEscape, SccSupermethod, Catch/MVar/STM, Fiber unwind gate, DirectCall $pureRec, local-binder WHNF fix) | 35 | 12.4x | 1.094 | 16.6x |
| `2026-11-14-post-wave18-darwin3` | 2026-11-14T12:38:13Z | `2c62191ce` | Post Wave 18 (MemchrIntrinsic, selective frontend co-tuning, native-hs fast-path parity + ghcd cache, opt-in Truffle PE & Valhalla) | 35 | 12.7x | 1.105 | 16.1x |
| `2026-11-14-post-wave19-darwin3` | 2026-11-14T14:54:13Z | `5cac04ee3` | wave-19 (Temurin warm 11.21x, cold 15.08x; Graal warm 12.37x, cold 15.57x — all-time bests) | 35 | 11.2x | 1.049 | 15.1x |
| `2026-11-14-post-wave20-darwin4` | 2026-11-14T17:25:00Z | `be1ad9bd2` | wave-20 (Temurin warm 11.25x / NoFib 5.33x; Graal warm 11.24x [-9.1%], cold 13.85x [-11.0%]) | 35 | 11.2x | 1.051 | 15.7x |
| `2026-11-15-post-wave21-darwin3` | 2026-11-14T20:35:00Z | `dc6dde888` | wave-21 (Temurin warm 11.15x, cold 12.24x [-21.9%], NoFib 6.41x [no-aot, -11.1% vs W18]; Graal warm 12.71x, cold 12.64x [-8.7%], NoFib 8.40x) | 35 | 11.1x | 1.047 | 12.2x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**
- `2026-11-13-post-wave10-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.90
- `2026-11-13-post-wave11-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=6.38
- `2026-11-13-post-wave12-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=5.77
- `2026-11-13-post-wave13-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.26, **[NOISY-HOST]**
- `2026-11-13-post-wave14-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-13-post-wave15-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.44
- `2026-11-14-post-wave16-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.52
- `2026-11-14-post-wave17-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.77
- `2026-11-14-post-wave18-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.70
- `2026-11-14-post-wave19-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.05
- `2026-11-14-post-wave20-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=3.16
- `2026-11-15-post-wave21-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.16


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13", "wave-14", "wave-15", "wave-16", "wave-17", "wave-18", "wave-19", "wave-20", "wave-21"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208, 1.194, 1.144, 1.093, 1.094, 1.105, 1.049, 1.051, 1.047]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257, 1.259, 1.209, 1.202, 1.219, 1.207, 1.178, 1.195, 1.088]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Per-wave optimizations

_High-level compiler & RTS optimizations per wave, with that wave's ingested warm/cold/NoFib geomeans._

| Wave | Commit | Warm geomean | Cold geomean | NoFib geomean | Optimizations |
| --- | --- | --- | --- | --- | --- |
| `baseline` | `d860ad7db` | 67.9x | 40.1x | 12.7x | Initial full-backend JVM baseline before optimization waves (boxing closures, reflective/table dispatch, `BigInteger` conversions, G1GC 12B headers). |
| `wave-2` | `000ccf3c7` | 56.8x | 26.8x | n/a | Wave 1 + Wave 2 — direct tail-call loops, basic constructor/thunk fast paths, initial RTS dispatch cleanup. |
| `wave-3` | `a8f18c6ca` | 48.3x | 37.4x | 13.1x | `-XX:-DontCompileHugeMethods` C2 cliff fix, initial primop & RTS dispatch specialization, first NoFib baseline (`111/118`). |
| `wave-4` | `7d2f20860` | 50.3x | 33.2x | 14.3x | Direct intra-module calls, `BigNat` fast paths, `ByteArray` bulk copy/compare intrinsics, `MVar`/`Scheduler` contention reduction (`112/118` NoFib). |
| `wave-5` | `9ab3a14d0` | 51.0x | 35.4x | 13.7x | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-5b` | `9ab3a14d0` | 24.7x | 19.2x | 7.56x | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-6` | `a92d4580f` | 24.7x | 20.0x | 7.15x | Flat-capture `Thunk` factories, `BigNat`/`Show` fast paths, FFI & `STM` contention improvements on silent host `darwin-3`. |
| `wave-7` | `54a43b33a` | 18.6x | 17.7x | 5.84x | Boot-archive refresh, specialized `Con1`/`Con2` constructors, `STM`/`MVar` wakeup fast paths, `ByteArray`/`Addr` bulk primitives. |
| `wave-8` | `123316378` | 16.5x | 18.0x | 5.83x | O(1) `ThrowToWaitIndex`, unboxed `Integer` (`IS`/`NS`) fast paths, proven-WHNF skip analysis, FFI `DowncallPlan` caching. |
| `wave-9` | `b096ae270` | 17.5x | 19.8x | 8.71x | Pure-limb `BigNat` arithmetic, `List`/`ThreadId` intrinsics, inline join/case regions, `PAP`/stack drain fast paths, packaged `fastRuntime` default. |
| `wave-10` | `fd8a256c0` | 12.5x | 14.6x | 7.03x | Capability owner-inbox ingress, 511-rep canonical `PAP`/`Apply`, Knuth-D `BigNat` division & 10¹⁹ `Show`, hoisted `PAP`/`Addr` scalarization, single-downcall FFI, inline `MVar`. |
| `wave-11` | `33d78098a` | 11.7x | 15.2x | 6.81x | Scalar `b<N>$direct` entrypoints, `tableswitch`/`lookupswitch` `case`, single-cast `readFields`, `Base` `Int` intrinsics, zero-box `BigNatOps` + Stein binary GCD + D&C `show`, FFM `critical(false)` + arity 0..6 unboxed downcalls, flat-slice `ContinuationCapture`, flat 1-2 capture `Pap`/`Apply`, JDK 25 `-XX:+UseCompactObjectHeaders`. |
| `wave-12` | `549703040` | 15.0x | 11.9x | 6.81x | JDK 25 GC/JIT matrix (`ParallelGC NewRatio=1`, `ZGC`, GraalVM 25 PEA), FFM `critical(true)` zero-pin heap `ByteArray` downcalls, basic-block allocation-charge coalescing & nursery buffering, hoisted local `fuel` + cold `reserveFailed` outlining + multi-join state machines + cross-module `Info` direct entries, 16-24B slim `Con` + `CHARLIKE`/`INTLIKE` tables, Montgomery `BigNat` `powMod`, thin native C launcher bypassing `Reexec`. |
| `wave-13` | `609f39083` | 16.1x | 18.1x | 5.91x | `RtsSwitchPoints` whole-world speculation, `ADR 0022` D2a lock-free unpinned `ByteArray` (striped-epoch + exact-width `MemorySegment` lanes), `ADR 0012` §1a/§3a `Loader` `BootstrapMethods` sandboxing + `invokedynamic` `ApplyBootstrap` PIC with bound `$direct` handles + 16-24B slim `Addr` & 2-lane `(owner, offset)` `Addr#` ABI, zero-alloc `Apply` saturation. |
| `wave-14` | `7c77cb7b6` | 15.6x | 18.1x | 6.16x | `ADR 0013` 24-32B sealed flat-capture `Thunk` + single-word multiplexed `stateOrPayload` `VarHandle` CAS + `SP_SINGLE_CAPABILITY`, `GOAL-0023` `Capability`-local 256-slot scratch registers + unmounted `Fiber` parked handoff slots, `SP_NO_PROMPTS` shadow-slot lazy frame materialization + `$pure` unboxed leaf workers. |
| `wave-15` | `87abb8f82` | 13.9x | 16.2x | 5.62x | Runtime `defineHiddenClass` `Pap`/dictionary specialization (`PapSpecializer`), Ennals–Peyton Jones optimistic evaluation (`SpeculationProfiler`), CoW O(1) prompt-segmented one-shot stacks, lazy cold-shard loading + JDK 25 Project Leyden `-XX:AOTCache` + Valhalla `value class` carrier probe + GraalVM Truffle Bytecode-DSL guest engine prototype. |
| `wave-16` | `0d51961b0` | 12.4x | 15.9x | 6.94x | Compiler+RTS SHA-stamped `boot-archive.jar` refresh, `Con.boxInt` C2 escape-analysis restoration, `ADR 0005` Mach-O/ELF binary-verified `critical(false)` leaf FFI + `FfiDowncallBootstrap`, `PapSpecializer` `BSM_CLASS_DATA` `$direct` dispatch + `CombinatorSpecializer` step-cloning, `ADR 0022` D2b zero-fence `ByteArray` + 2-object lazy `Pin` + SWAR `elemIndex`, inline `IS` `BigNat`/`Ratio` intrinsics, depth-bounded `$pureRec` recursive workers + 64-bit ALU/bitops, 16-stripe O(1) intrusive `Weak` registry. |
| `wave-17` | `9688bc068` | 12.4x | 16.6x | 6.90x | `ADR 0001`/`0010`/`0012` §1c `jstg-2.3` scalar optimization facts + cross-JAR `invokedynamic` `ImportBootstrap` `$direct` `ConstantCallSite` dispatch & WHNF `Enter` elision, intra-function `RegionEscapeLowering` constructor virtualization, multi-function `SccSupermethodLowering` `tableswitch` loops, range-unwind `CatchFrame` skipping + lock-free uncontended `MVar` CAS + pooled inline-scan `StmTxn`. |
| `wave-18` | `2c62191ce` | 12.7x | 16.1x | 7.21x | Owner-preserving `MemchrIntrinsic` (`MallocOps.memchrOffset`, zero pinning/FFI) + selective frontend `--frontend-cotune` (`-fdicts-strict -fspec-constr -flate-dmd-anal`), `native-hs` fast-path parity (`ApplyBootstrap`/`ImportBootstrap`, `$direct`, `$pure`, Tier-1 `OptimisticEval`) + `ghcd` `.jstg`->`.jar` cache + Stage-2 `--worker`, opt-in GraalVM Truffle PE `eff/*` tier & Valhalla `ValueMultiReturn`. |
| `wave-19` | `5cac04ee3` | 11.2x | 15.1x | 5.35x | Native JVM `double`/`float` register lanes (`dload`/`fload`) + `$pure` FP admission + `NativeMath` `critical(false)` + Hacker's Delight magic-multiply constant `div`/`mod`, fused `unpackCString#`/`unpackCStringUtf8#` intrinsics + ASCII `Char` tables + zero-alloc `MutVar.modify2` + 64KB buffered-FD stdout, zero-byte inline `Con.tag` in 4B slack + single-acquire `Thunk` WHNF peek, `SP_SINGLE_FIBER_UNBOUNDED` fuel/alloc elision + `<325B` `$direct` outlining + `Dispatcher` `pollFlags`, default Leyden `-XX:AOTCache`. |
| `wave-20` | `be1ad9bd2` | 11.2x | 15.7x | 5.33x | Zero-volatile `ByteArray` `long[] words` scalar fast path + `BigNatOps` direct limbs & Toom-3, `invokedynamic` `FfiDowncallBootstrap` + inline `checkPostCall` + small `memcmp`/`memcpy` intrinsics, lock-free single-carrier `Thunk.publish` + guarded `quot`/`rem` `OptimisticEval`, `ISSpec` bitwise/mod & ASCII `show` consumer fusion, unpoisoned `$pure`/`$pureRec` 64-bit/narrow/carry/quot ops, hoisted `NativeSegment` loop validation, cached `ALLOW_USER_FFI` + `Info.isUnwindSpecial` + `Pap` chain coalescing. |
| `wave-21` | `dc6dde888` | 11.1x | 12.2x | 6.41x | Flat `Con.W1R3`/`W1R4`/`W3`/`W4` shapes + zero-reclone `ConN` + escape-aware `boxCharW1`/`boxIntW1` + depth-1 `allowInlineCase`, SHA-256 content-addressed macOS AMFI native-asset cache + prefix-filtered `Main.readJar`, single-waiter `MVar` handoff + epoch-cached `listThreads#` + prefix `StmTxn.reset` + direct `byte[]` `VarHandle` atomics, pooled upcall `Fiber` + un-vararged FFI adapters + frozen `HsArray` plain loads, loop-invariant `$pureRec` ref specialization + binary-call guard amortization + `ComprehensionSumLowering`. |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13, wave-14, wave-15, wave-16, wave-17, wave-18, wave-19, wave-20, wave-21._


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 11.1x (6.09x ratio improvement, log10 Δ -0.785). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-15-post-wave21-darwin3` @ `dc6dde888`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||--------------------------------●-----------○----------|     526x →    92.9x (ratio gain 5.66x, JVM time 4.13x)
bignum-arith-show:show             ||--------------------------●--------○-------------------|     145x →    43.5x (ratio gain 3.33x, JVM time 6.14x)
bytearray-compare-copy:eq          ||-----------------------●----------○--------------------|     123x →    27.7x (ratio gain 4.45x, JVM time 4.06x)
bytearray-compare-copy:copy        ||-----------------------●--○----------------------------|    43.2x →    27.7x (ratio gain 1.56x, JVM time 2.20x)
bytearray-compare-copy:first-diff  ||-----------------------●-○-----------------------------|    34.6x →    27.0x (ratio gain 1.28x, JVM time 3.51x)
bytearray-compare-copy:last-diff   ||-----------------------●--○----------------------------|    40.1x →    26.9x (ratio gain 1.49x, JVM time 2.67x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    23.2x (ratio gain 2.63x, JVM time 4.83x)
higher-order-pap:opaque-pap        ||----------------------●--------○-----------------------|    79.3x →    22.7x (ratio gain 3.50x, JVM time 2.93x)
addr-scan-copy:default             ||---------------------●----○----------------------------|    41.1x →    21.5x (ratio gain 1.91x, JVM time 1.86x)
exception-catch-unwind:cancel-O0   ||---------------------●-----------------------○---------|     604x →    20.3x (ratio gain 29.78x, JVM time 30.89x)
exception-catch-unwind:async       ||---------------------●--------------------○------------|     399x →    19.6x (ratio gain 20.34x, JVM time 18.57x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------●----------------------○-----------|     413x →    18.9x (ratio gain 21.85x, JVM time 12.99x)
ffi-downcall-upcall:unsafe-downcall ||--------------------●---------------------○------------|     373x →    18.1x (ratio gain 20.65x, JVM time 22.12x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    17.7x (ratio gain 3.47x, JVM time 4.19x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    16.5x (ratio gain 3.25x, JVM time 3.82x)
word-bitops:direct                 ||-------------------●------○----------------------------|    39.3x →    15.0x (ratio gain 2.62x, JVM time 2.95x)
tail-sum:integer-tail              ||------------------●-----○------------------------------|    33.4x →    14.6x (ratio gain 2.29x, JVM time 3.74x)
thunk-sieve:default                ||------------------●-----------○------------------------|    70.5x →    14.0x (ratio gain 5.03x, JVM time 3.32x)
higher-order-pap:fusion            ||------------------●-------○----------------------------|    41.2x →    13.2x (ratio gain 3.13x, JVM time 1.78x)
integer-divmod:default             ||-----------------●-------------○-----------------------|    79.9x →    12.8x (ratio gain 6.24x, JVM time 6.73x)
tail-sum:int64                     ||-----------------●------○------------------------------|    29.9x →    11.8x (ratio gain 2.52x, JVM time 2.92x)
rb-tree-map:default                ||----------------●----○---------------------------------|    20.0x →    10.4x (ratio gain 1.93x, JVM time 3.17x)
carry-overflow:default             ||----------------●----------○---------------------------|    48.0x →    10.2x (ratio gain 4.68x, JVM time 9.25x)
json-parse-render:default          ||----------------●---------○----------------------------|    41.2x →    9.82x (ratio gain 4.20x, JVM time 4.89x)
mvar-pingpong:default              ||---------------●---------------------------------------|      n/a →    8.52x (ratio gain n/a, JVM time n/a)
thread-enumerate:default           ||--------------●---------------------------------○------|     862x →    8.39x (ratio gain 102.75x, JVM time 37.11x)
nqueens:default                    ||--------------●-------○--------------------------------|    22.8x →    8.35x (ratio gain 2.72x, JVM time 3.96x)
atomic-primops-cas:default         ||------------●----------○-------------------------------|    29.4x →    6.27x (ratio gain 4.69x, JVM time 4.99x)
stm-contended-bank:default         ||------------●----------------○-------------------------|    63.6x →    5.94x (ratio gain 10.71x, JVM time 7.19x)
ffi-downcall-upcall:callback       ||-----------●------○------------------------------------|    13.0x →    5.18x (ratio gain 2.52x, JVM time 2.87x)
thread-ring:default                ||----------●--------------------------------------------|      n/a →    4.82x (ratio gain n/a, JVM time n/a)
tak:default                        ||-●---------------------------○-------------------------|    60.7x →    1.37x (ratio gain 44.30x, JVM time 23.72x)
fib:default                        ||-●--------------------○--------------------------------|    25.3x →    1.31x (ratio gain 19.32x, JVM time 10.76x)
ffi-downcall-upcall:safe-downcall  ||●------------------------------○-----------------------|    85.4x →    1.10x (ratio gain 77.85x, JVM time 27.38x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.63x (ratio gain 14.40x, JVM time 7.96x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: baseline vs wave-21"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.332, 0.797, 1.968, 1.639, 1.443, 1.443, 1.432, 1.430, 1.248, 1.010, -0.199, 1.292, 1.307, 1.365, 0.714, 1.276, 0.040, 1.257, 0.118, 1.120, 1.355, 1.107, 0.992, 0.922, 1.016, 0.774, 1.074, 1.164, 0.136, 0.924, 1.146, 1.176, 1.219]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.36 | 145.8 | 8.39x | 102.75x | 37.11x | -2.012 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.859 | 0.858 | 1.10x | 77.85x | 27.38x | -1.891 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.172 | 0.192 | 1.37x | 44.30x | 23.72x | -1.646 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.47 | 28.69 | 20.3x | 29.78x | 30.89x | -1.474 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.073 | 1.17 | 18.9x | 21.85x | 12.99x | -1.339 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.073 | 1.11 | 18.1x | 20.65x | 22.12x | -1.315 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.828 | 14.70 | 19.6x | 20.34x | 18.57x | -1.308 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.38 | 1.64 | 1.31x | 19.32x | 10.76x | -1.286 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.47 | 3.46 | 0.63x | 14.40x | 7.96x | -1.158 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.662 | 3.37 | 5.94x | 10.71x | 7.19x | -1.030 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.65 | 20.17 | 12.8x | 6.24x | 6.73x | -0.795 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.011 | 0.868 | 92.9x | 5.66x | 4.13x | -0.753 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.63 | 21.75 | 14.0x | 5.03x | 3.32x | -0.702 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.935 | 5.36 | 6.27x | 4.69x | 4.99x | -0.671 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.28 | 105.3 | 10.2x | 4.68x | 9.25x | -0.671 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 21.90 | 607.7 | 27.7x | 4.45x | 4.06x | -0.648 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 322.8 | 3,170.2 | 9.82x | 4.20x | 4.89x | -0.623 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.458 | 9.31 | 22.7x | 3.50x | 2.93x | -0.544 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.70 | 136.3 | 17.7x | 3.47x | 4.19x | -0.540 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.027 | 0.955 | 43.5x | 3.33x | 6.14x | -0.522 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 29.92 | 495.1 | 16.5x | 3.25x | 3.82x | -0.513 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.525 | 5.89 | 13.2x | 3.13x | 1.78x | -0.495 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 7.51 | 62.74 | 8.35x | 2.72x | 3.96x | -0.435 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.64 | 130.5 | 23.2x | 2.63x | 4.83x | -0.420 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.87 | 267.8 | 15.0x | 2.62x | 2.95x | -0.419 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.62 | 42.74 | 11.8x | 2.52x | 2.92x | -0.401 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.72 | 8.90 | 5.18x | 2.52x | 2.87x | -0.401 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 8.73 | 127.4 | 14.6x | 2.29x | 3.74x | -0.359 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.34 | 34.52 | 10.4x | 1.93x | 3.17x | -0.286 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 14.82 | 318.6 | 21.5x | 1.91x | 1.86x | -0.281 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 21.87 | 606.7 | 27.7x | 1.56x | 2.20x | -0.193 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 21.91 | 589.8 | 26.9x | 1.49x | 2.67x | -0.174 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 21.79 | 588.6 | 27.0x | 1.28x | 3.51x | -0.108 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 1.03 | 7.86 | 8.52x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.97 | 14.14 | 4.82x | n/a | n/a | n/a |

## 4 · nofib distribution across waves

_Unified color-coded NoFib distribution: one sub-lane per wave in each category row (see HTML chart). Full snapshot ids stay in the Snapshots table._

| Wave | Passed/Total | Overall geomean | p10 | p50 | p90 | imaginary | spectral | shootout | real |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `baseline` | 101/118 | 12.7x | 7.85x | 13.4x | 19.4x | 11.1x | 12.9x | 12.3x | 13.5x |
| `wave-3` | 106/118 | 13.1x | 7.86x | 13.5x | 20.6x | 11.1x | 13.0x | 14.2x | 14.4x |
| `wave-4` | 112/118 | 14.3x | 7.88x | 13.6x | 27.6x | 11.1x | 13.0x | 21.6x | 17.2x |
| `wave-5` | 114/118 | 13.7x | 7.86x | 13.6x | 27.5x | 11.1x | 13.3x | 14.1x | 15.9x |
| `wave-5b` | 114/118 | 7.56x | 5.41x | 7.50x | 10.2x | 5.95x | 7.47x | 9.36x | 8.23x |
| `wave-6` | 114/118 | 7.15x | 5.02x | 6.92x | 10.5x | 5.72x | 6.82x | 9.22x | 8.16x |
| `wave-7` | 114/118 | 5.84x | 4.22x | 5.75x | 8.08x | 4.36x | 5.82x | 7.52x | 6.35x |
| `wave-8` | 114/118 | 5.83x | 4.24x | 5.74x | 7.98x | 4.69x | 5.73x | 8.00x | 6.20x |
| `wave-9` | 114/118 | 8.71x | 5.96x | 8.75x | 11.9x | 7.83x | 8.22x | 11.7x | 9.51x |
| `wave-10` | 114/118 | 7.03x | 5.03x | 6.87x | 9.68x | 5.47x | 7.17x | 10.0x | 7.06x |
| `wave-11` | 114/118 | 6.81x | 4.89x | 6.80x | 9.12x | 5.68x | 6.69x | 9.13x | 7.16x |
| `wave-12` | 114/118 | 6.81x | 4.38x | 6.86x | 9.70x | 5.61x | 6.40x | 9.07x | 7.81x |
| `wave-13` | 114/118 | 5.91x | 4.30x | 5.71x | 8.16x | 4.63x | 5.80x | 8.37x | 6.32x |
| `wave-14` | 114/118 | 6.16x | 4.43x | 5.98x | 8.28x | 5.10x | 5.90x | 8.22x | 6.80x |
| `wave-15` | 114/118 | 5.62x | 4.30x | 5.44x | 7.66x | 4.69x | 5.40x | 8.00x | 6.06x |
| `wave-16` | 114/118 | 6.94x | 4.85x | 7.04x | 9.75x | 5.62x | 6.83x | 8.25x | 7.57x |
| `wave-17` | 114/118 | 6.90x | 4.67x | 6.89x | 9.76x | 5.47x | 6.83x | 8.28x | 7.49x |
| `wave-18` | 114/118 | 7.21x | 5.03x | 7.24x | 9.84x | 5.91x | 7.11x | 8.46x | 7.84x |
| `wave-19` | 114/118 | 5.35x | 3.84x | 5.30x | 7.54x | 4.29x | 5.23x | 6.52x | 5.89x |
| `wave-20` | 114/118 | 5.33x | 3.87x | 5.25x | 7.66x | 4.31x | 5.21x | 6.10x | 5.96x |
| `wave-21` | 114/118 | 6.41x | 4.51x | 6.41x | 8.80x | 5.03x | 6.33x | 7.40x | 7.09x |


## Isolated & Feature-Toggle A/B Experiments

_Standalone paired A/B runs (baseline flags off vs a single feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` flags cells the experiment arm unilaterally dropped; `⚠ native drift >2%` flags native-denominator drift._

| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Key Cell Deltas / Notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `iso-01-scalar-return-abi` | ISO-01 · Scalar Product/Sum Return ABI (`-Dghcjvm.codegen.scalarReturnAbi=true`) | `d75ab3334` | 14.4x → 15.2x (+5.4%) | 14.4x → 15.1x (+4.4%) | 27.3x → 31.7x (+16.0%) | 34.7x → 39.0x (+12.3%) | **OPT-IN** | `tail-sum:int64` -8.6% · `bspt` +35.9%; Speeds up `tail-sum:int64` (`-8.4%`), but polymorphic return guards bloat mixed callers (`rb-tree-map`, `json-parse-render`); superseded by Wave 23 static `$unboxed` sibling workers. |
| `iso-02a-bounded-direct-tail` | ISO-02a · Depth-Bounded Direct Cross-Function Tail Calls (`-Dghcjvm.codegen.boundedDirectTail=true`, `tailBudget=24`) | `5fa39064d` | 14.4x → 14.0x (-2.9%) | 14.4x → 13.9x (-3.9%) | 27.3x → 26.6x (-2.5%) | 34.7x → 34.3x (-1.1%) | **PROMOTE** | `tail-sum:int64` -17.5% · `sorting` +3.4%; Across-the-board winner: `tail-sum:int64` `-17.5%`, `json-parse-render` `-5.2%`, `rewrite` `-8.5%` (faster on 9/10 NoFib); queued for Wave 22A promotion. |
| `iso-02b-immediate-return-cont` | ISO-02b · Immediate-Return Continuation Bypass (`-Dghcjvm.codegen.immediateReturnCont=true`) | `5fa39064d` | 14.4x → 14.4x (+0.1%) | 14.4x → 14.2x (-2.0%) | 27.3x → 28.5x (+4.4%) | 34.7x → 36.7x (+5.7%) | **OPT-IN** | `tail-sum:int64` -18.3% · `thunk-sieve:default` +14.9%; Speeds up tight scalar loops (`tail-sum:int64` `-18.2%`, `rewrite` `-16.0%`), but caller bytecode duplication hits C2 inline budgets on `thunk-sieve` and `opaque-pap`. |
| `iso-03a-single-entry-thunk` | ISO-03a · Non-Updating `"single-entry"` One-Shot Thunks (`-Dghcjvm.codegen.singleEntryThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.3%) | 14.4x → 13.7x (-4.9%) | 27.3x → 26.8x (-2.0%) | 34.7x → 34.6x (-0.2%) | **PROMOTE** | `tail-sum:int64` -23.6% · `anna` +3.8%; Strong winner across Temurin & GraalVM: `tail-sum:int64` `-21.0%` (`-23.5%` Graal), `higher-order-pap:fusion` `-3.7%`, `nqueens` `-2.5%`, `rewrite` `-18.6%`; queued for Wave 22A promotion. |
| `iso-03b-selector-thunk` | ISO-03b · RTS `SelectorThunk` Graph Shortening (`-Dghcjvm.codegen.selectorThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.1%) | 14.4x → 13.8x (-4.3%) | 27.3x → 27.3x (+0.0%) | 34.7x → 34.7x (+0.1%) | **PROMOTE** | `tail-sum:int64` -22.2% · `bspt` +4.9%; Strong warm winner: `higher-order-pap:fusion` `-6.8%`, `tail-sum:int64` `-20.5%`, `rewrite` `-7.1%` (`-15.7%` Graal); queued for Wave 22A promotion. |
| `iso-08-eval-bootstrap-pic` | ISO-08 · Polymorphic `EvalBootstrap` Force-Site Inline Caches (`-Dghcjvm.codegen.evalBootstrap=true`) | `b5a502aed` | 15.3x → 17.9x (+17.3%) | 15.3x → 17.5x (+14.2%) | 26.3x → 28.0x (+6.5%) | n/a | **REJECT** | `tail-sum:int64` -11.1% · `higher-order-pap:opaque-pap` +38.1%; Speeds up monomorphic `tail-sum:int64` (`-11.1%`), but `MethodHandle` PIC guards bloat C2/Graal inlining at polymorphic force sites (`opaque-pap`, `rb-tree-map`, `thunk-sieve`). |
| `iso-09-loader-condy-specialize` | ISO-09 `-Dghcjvm.loader.condySpecialize=true` (class-load Constant_Dynamic import fold) | `4fbdc6a96` | 11.1x → 10.8x (-3.2% ratio, -2.6% JVM) · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `exception-catch-unwind:async`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `fib:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `rb-tree-map:default`, `stm-contended-bank:default`, `tak:default`) | 11.9x → 11.1x (-7.0% ratio, -4.7% JVM) · ⚠ native drift >2% (`bignum-arith-show:show`, `exception-catch-unwind:async`, `higher-order-pap:opaque-pap`, `stm-contended-bank:default`, `thunk-sieve:default`) | 6.41x → 10.1x (+57.7% ratio, +57.8% JVM) · ⚠ native drift >2% (`banner`, `bernouilli`, `binary-trees`, `boyer`, `cryptarithm1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `eliza`, `exp3_8`, `fibheaps`, `fish`, `gg`, `grep`, `hartel/genfft`, `hartel/ida`, `hartel/parstof`, `hartel/sched`, `hartel/wave4main`, `knights`, `lambda`, `lcss`, `multiplier`, `para`, `pic`, `reverse-complement`, `rewrite`, `scc`, `simple`, `sorting`, `sphere`) | 8.40x → 12.4x (+47.9% ratio, +49.7% JVM) · ⚠ native drift >2% (`banner`, `boyer`, `cichelli`, `compress`, `cryptarithm2`, `digits-of-e2`, `eff/CS`, `eliza`, `fibheaps`, `gamteb`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/genfft`, `hartel/ida`, `hartel/listcopy`, `hartel/parstof`, `hartel/sched`, `hartel/typecheck`, `hartel/wang`, `hidden`, `infer`, `knights`, `lambda`, `life`, `maillist`, `mandel2`, `mkhprog`, `multiplier`, `paraffins`, `pidigits`, `pretty`, `primes`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `spectral-norm`, `symalg`, `tak`, `veritas`) | **OPT-IN** | `ffi-downcall-upcall:safe-downcall` -43.5% · `pretty` +136.1%; GraalVM 25 warm -12.6% (12.71x -> 11.11x; -13.1% direct JVM wall); Temurin 25 warm flat (+1.9%); runtime ClassFile.transformClass on class load regresses cold-start (+81.8% Temurin cold 12.24x -> 22.25x, +89.4% Graal cold 12.64x -> 23.94x, +57.7% Temurin NoFib 6.41x -> 10.11x) and bypasses -XX:AOTCache. Kept opt-in (default false); link-time specialization moves to Wave 22B. |
| `w18-frontend-cotune-shootout` | W18-Cotune · Selective GHC Frontend Passes (`--frontend-cotune`: `-fdicts-strict -fspec-constr -flate-dmd-anal`) | `2c62191ce` | n/a | n/a | 11.7x → 11.3x (-3.1%) | n/a | **PROMOTE** | `fasta` -6.6% · `reverse-complement` -1.1%; Paired 3-shootout A/B (`fasta` `5.51x`, `reverse-complement` `8.08x`, `k-nucleotide` `32.75x`); queued for boot-archive re-export & default enablement in Waves 22A/25. |


## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
