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
| `2026-11-15-post-wave25-darwin3` | 2026-11-15T04:28:29Z | `7c507cce2` | wave-25 (default frontend co-tuning, -funbox-small-strict-fields, wide flat Con shapes; Temurin NoFib 6.11x [-4.7%], Graal NoFib 7.97x [-5.1%], warm 34-cell 11.14x [-0.4%], cold 12.24x) | 34 | 11.1x | 1.047 | 12.2x |
| `2026-11-15-post-wave26b-darwin3` | 2026-11-15T06:08:46Z | `cdc3f83b8` | wave-26b (1-2 limb BigNat div/mod, ColdArmOutlining, NoFib --warmup-forks; Temurin NoFib 6.06x [-5.4% vs W21], Graal NoFib 7.94x [-5.4% vs W21], warm 34-cell 11.17x, cold 12.19x) | 34 | 11.2x | 1.048 | 12.2x |
| `2026-11-15-post-wave27-darwin3` | 2026-11-15T08:20:00Z | `d1c8060ee` | wave-27 (pure <init> EA, basic-block coalesced AllocationCharge, -XX:+UseCompactObjectHeaders; Temurin warm 11.09x [all-time best], cold 12.24x, NoFib 6.47x; Graal warm 12.06x [-5.1% vs W21], cold 12.64x, NoFib 8.34x) | 35 | 11.1x | 1.045 | 12.2x |
| `2026-11-15-post-wave22a-darwin3` | 2026-11-15T09:47:50Z | `970f60387` | wave-22a (JSTG 2.3-draft OptFacts, promoted ISO-02a/02b/03, BigNat AOT warmup) | 35 | 11.1x | 1.044 | 12.4x |
| `2026-11-15-post-wave21-5-darwin3` | 2026-11-15T11:23:44Z | `683b59065` | wave-21.5 (MutableCallSite RtsSwitchPoints, ByteArray.unpinnedAtBirth, W20 hooks, BigNat pow2; Temurin warm 11.02x [all-time best], cold 12.28x, NoFib 6.07x; Graal warm 11.80x [all-time best], cold 12.58x [all-time best], NoFib 8.08x) | 35 | 11.0x | 1.042 | 12.3x |
| `2026-11-15-post-wave28-darwin3` | 2026-11-15T12:51:20Z | `b0496b4fb` | wave-28 (typed fast-apply Closure receiver, MAX_DEPTH=2 bimorphic PIC, flat Pap shapeTag dispatch; Temurin warm 11.05x, cold 12.21x, NoFib 6.14x; Graal warm 11.82x, cold 12.72x, NoFib 8.10x) | 35 | 11.0x | 1.043 | 12.2x |
| `2026-11-15-post-wave26a-darwin4` | 2026-11-15T13:37:56Z | `a16101534` | wave-26a (LSE-safe Thunk claim, Con.TmcR2 TMC, flat-preserving Pap adopt, Double/nested stream fusion; darwin-4: Temurin warm 11.05x, cold 12.34x, NoFib 6.59x; Graal warm 11.75x, cold 12.72x, NoFib 8.55x) | 35 | 11.1x | 1.043 | 12.3x |
| `2026-11-16-post-wave24-darwin3` | 2026-11-17T01:12:15Z | `88b156a7c` | Post-Wave 22B+23+24 ($sdirect + $unboxed + $jvmDirect + SP_SINGLE_FIBER_UNBOUNDED, darwin-3; Temurin warm 9.45x [-14.5%], cold 12.46x, NoFib 114/118 6.36x; Graal warm 9.97x [-15.2%], cold 12.74x, NoFib 114/118 8.36x) | 35 | 9.45x | 0.975 | 12.5x |
| `2026-11-17-post-wave28d-darwin3` | 2026-11-17T05:18:51Z | `8fdb6b8e7` | Post-Wave 28A+28B+28D (JstgOpt Doc->Doc + StreamFoldFusion + LambdaLift + W25 full-backend cotune, darwin-3; Temurin warm 7.72x [-18.3%], cold 11.50x [-7.7%], NoFib 114/118 6.34x; Graal warm 8.30x [-16.7%], cold 11.74x [-7.8%], NoFib 114/118 8.27x) | 35 | 7.72x | 0.888 | 11.5x |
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
- `2026-11-15-post-wave25-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.14
- `2026-11-15-post-wave26b-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.76
- `2026-11-15-post-wave27-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.44
- `2026-11-15-post-wave22a-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.72
- `2026-11-15-post-wave21-5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.27
- `2026-11-15-post-wave28-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.36
- `2026-11-15-post-wave26a-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=3.41
- `2026-11-16-post-wave24-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.50
- `2026-11-17-post-wave28d-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.23


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13", "wave-14", "wave-15", "wave-16", "wave-17", "wave-18", "wave-19", "wave-20", "wave-21", "wave-25", "wave-26b", "wave-27", "wave-22a", "wave-21b", "wave-28", "wave-26a", "wave-24", "wave-28d"]
    y-axis "log10(JVM/Native)" 0.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208, 1.194, 1.144, 1.093, 1.094, 1.105, 1.049, 1.051, 1.047, 1.047, 1.048, 1.045, 1.044, 1.042, 1.043, 1.043, 0.975, 0.888]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257, 1.259, 1.209, 1.202, 1.219, 1.207, 1.178, 1.195, 1.088, 1.088, 1.086, 1.088, 1.092, 1.089, 1.087, 1.091, 1.096, 1.061]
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
| `wave-25` | `7c507cce2` | 11.1x | 12.2x | 6.11x | Default `-O1`/`-O2` frontend co-tuning + `-funbox-small-strict-fields` (including `boot-archive` re-export) + wide flat sealed `Con` shapes (`W3R1`, `R5..R8`) + peephole-clean `double`/`float` constructor lanes. |
| `wave-26b` | `cdc3f83b8` | 11.2x | 12.2x | 6.06x | Allocation-free 1-2 limb `BigNat` `div`/`mod`/`quot`/`rem` + `Rational` (`:%`), `<200B` `ColdArmOutlining` curing the GraalVM huge-method compile cliff, and NoFib `--warmup-forks`. |
| `wave-27` | `d1c8060ee` | 11.1x | 12.2x | 6.47x | Pure `Con`/`Pap` `<init>` constructors unlocking C2 escape analysis & Graal PEA scalar replacement, basic-block coalesced `Fiber` alloc-limit charges, compact 8B object headers + Generational ZGC. |
| `wave-22a` | `970f60387` | 11.1x | 12.4x | 6.17x | Step-0 harvest: JSTG `2.3-draft` `OptFacts` emission in `Export.hs` + `boot-archive` re-export with `--frontend-cotune`, promoted `boundedDirectTail` (`ISO-02a`) + `singleEntryThunk` & `selectorThunk` (`ISO-03`) + Leyden `BigNat` warmup, after the `Wave 22C` pre-benchmark trap fixes (`ISO-04..10`). |
| `wave-21b` | `683b59065` | 11.0x | 12.3x | 6.07x | Flat `Con.W1R3`/`W1R4`/`W3`/`W4` shapes + zero-reclone `ConN` + escape-aware `boxCharW1`/`boxIntW1` + depth-1 `allowInlineCase`, SHA-256 content-addressed macOS AMFI native-asset cache + prefix-filtered `Main.readJar`, single-waiter `MVar` handoff + epoch-cached `listThreads#` + prefix `StmTxn.reset` + direct `byte[]` `VarHandle` atomics, pooled upcall `Fiber` + un-vararged FFI adapters + frozen `HsArray` plain loads, loop-invariant `$pureRec` ref specialization + binary-call guard amortization + `ComprehensionSumLowering`. |
| `wave-28` | `b0496b4fb` | 11.0x | 12.2x | 6.14x | Typed virtual `Closure`/`Pap` `applyW`/`applyR`/`applyWW`/`applyRR` fast-apply entrypoints invoking `$jvmDirect` in registers with C2 bimorphic receiver inline caching across higher-order boundaries. |
| `wave-26a` | `a16101534` | 11.1x | 12.3x | 6.59x | L2/L5-safe `Thunk` fast path + flat `Pap` (`ISO-05` with `tableswitch (pap.shapeTag)`) + `Con.TmcR2` Tail-Modulo-Cons (`ISO-06`) + generalized `Double`/nested stream deforestation. |
| `wave-24` | `88b156a7c` | 9.45x | 12.5x | 6.36x | Integrated Wave 22B (`$sdirect` + `CafBootstrap`) + Wave 23 (`$unboxed` pure-`<init>` `UnboxedRet` carriers) + Wave 24 (`$jvmDirect` `MAX_JVM_DIRECT_DEPTH=64` structured ADT/lambda-lifted recursion) + runtime `SP_SINGLE_FIBER_UNBOUNDED` activation (`Scheduler.attachTimers` + `quantumSlowPath`). |
| `wave-28d` | `8fdb6b8e7` | 7.72x | 11.5x | 6.34x | Wave 28A guardrails + Wave 28B `opt :: MSTG -> MSTG` (`JstgOpt` `Doc -> Doc`, `LambdaLiftPass` `+600` boot workers, `PeepholeLicmPass`) + Wave 28D `StreamFoldFusionPass` + W25 full-backend co-tuning. |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13, wave-14, wave-15, wave-16, wave-17, wave-18, wave-19, wave-20, wave-21, wave-25, wave-26b, wave-27, wave-22a, wave-21b, wave-28, wave-26a, wave-24, wave-28d._


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 7.72x (8.79x ratio improvement, log10 Δ -0.944). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-17-post-wave28d-darwin3` @ `8fdb6b8e7`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||--------------------------------●-----------○----------|     526x →    95.7x (ratio gain 5.49x, JVM time 4.00x)
bytearray-compare-copy:eq          ||-----------------------●----------○--------------------|     123x →    29.1x (ratio gain 4.24x, JVM time 3.87x)
bytearray-compare-copy:copy        ||-----------------------●--○----------------------------|    43.2x →    29.0x (ratio gain 1.49x, JVM time 2.10x)
bytearray-compare-copy:first-diff  ||-----------------------●-○-----------------------------|    34.6x →    28.3x (ratio gain 1.23x, JVM time 3.35x)
bytearray-compare-copy:last-diff   ||-----------------------●--○----------------------------|    40.1x →    27.6x (ratio gain 1.46x, JVM time 2.60x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    23.6x (ratio gain 2.58x, JVM time 4.74x)
ffi-downcall-upcall:foreignptr-finalize ||---------------------●---------------------○-----------|     413x →    21.7x (ratio gain 19.02x, JVM time 11.31x)
higher-order-pap:opaque-pap        ||---------------------●---------○-----------------------|    79.3x →    19.5x (ratio gain 4.06x, JVM time 3.40x)
ffi-downcall-upcall:unsafe-downcall ||--------------------●---------------------○------------|     373x →    19.4x (ratio gain 19.24x, JVM time 20.61x)
exception-catch-unwind:async       ||--------------------●---------------------○------------|     399x →    18.9x (ratio gain 21.08x, JVM time 19.23x)
exception-catch-unwind:cancel-O0   ||--------------------●------------------------○---------|     604x →    17.6x (ratio gain 34.32x, JVM time 35.54x)
bignum-arith-show:show             ||--------------------●--------------○-------------------|     145x →    17.3x (ratio gain 8.35x, JVM time 15.41x)
bytestring-builder-binary:default  ||-------------------●---------○-------------------------|    61.4x →    17.0x (ratio gain 3.62x, JVM time 4.37x)
addr-scan-copy:default             ||-------------------●------○----------------------------|    41.1x →    15.1x (ratio gain 2.73x, JVM time 2.65x)
tail-sum:integer-tail              ||-------------------●----○------------------------------|    33.4x →    14.8x (ratio gain 2.25x, JVM time 3.68x)
integer-divmod:default             ||-----------------●-------------○-----------------------|    79.9x →    12.0x (ratio gain 6.68x, JVM time 7.19x)
thunk-sieve:default                ||-----------------●------------○------------------------|    70.5x →    12.0x (ratio gain 5.89x, JVM time 3.89x)
carry-overflow:default             ||----------------●----------○---------------------------|    48.0x →    10.3x (ratio gain 4.65x, JVM time 9.17x)
rb-tree-map:default                ||---------------●-----○---------------------------------|    20.0x →    9.54x (ratio gain 2.10x, JVM time 3.45x)
json-parse-render:default          ||---------------●----------○----------------------------|    41.2x →    9.48x (ratio gain 4.35x, JVM time 5.06x)
mvar-pingpong:default              ||---------------●---------------------------------------|      n/a →    8.94x (ratio gain n/a, JVM time n/a)
thread-enumerate:default           ||--------------●---------------------------------○------|     862x →    8.25x (ratio gain 104.44x, JVM time 37.68x)
atomic-primops-cas:default         ||-------------●---------○-------------------------------|    29.4x →    6.58x (ratio gain 4.47x, JVM time 4.75x)
stm-contended-bank:default         ||------------●----------------○-------------------------|    63.6x →    6.00x (ratio gain 10.60x, JVM time 7.12x)
word-bitops:wrapper                ||------------●---------------○--------------------------|    53.9x →    5.70x (ratio gain 9.44x, JVM time 11.04x)
ffi-downcall-upcall:callback       ||------------●-----○------------------------------------|    13.0x →    5.68x (ratio gain 2.29x, JVM time 2.62x)
thread-ring:default                ||----------●--------------------------------------------|      n/a →    4.84x (ratio gain n/a, JVM time n/a)
higher-order-pap:fusion            ||--------●-----------------○----------------------------|    41.2x →    3.50x (ratio gain 11.78x, JVM time 6.62x)
tak:default                        ||---●-------------------------○-------------------------|    60.7x →    1.81x (ratio gain 33.52x, JVM time 17.94x)
nqueens:default                    ||--●-------------------○--------------------------------|    22.8x →    1.46x (ratio gain 15.60x, JVM time 22.61x)
fib:default                        ||-●--------------------○--------------------------------|    25.3x →    1.32x (ratio gain 19.25x, JVM time 10.72x)
ffi-downcall-upcall:safe-downcall  ||●------------------------------○-----------------------|    85.4x →    1.19x (ratio gain 72.08x, JVM time 25.35x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.64x (ratio gain 14.11x, JVM time 7.80x)
tail-sum:int64                     |●------------------------○------------------------------|    29.9x →    0.58x (ratio gain 51.11x, JVM time 59.32x)
word-bitops:direct                 |●--------------------------○----------------------------|    39.3x →    0.13x (ratio gain 293.72x, JVM time 330.91x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: baseline vs wave-28d"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.178, 0.818, 1.981, 1.239, 1.462, 1.463, 1.451, 1.441, 1.229, 1.014, -0.190, 1.277, 1.245, 1.373, 0.755, 1.337, 0.074, 1.288, 0.119, 0.544, 1.291, 1.078, 0.977, 0.164, 0.979, 0.778, -0.234, 1.171, 0.258, 0.917, 1.078, -0.873, 0.756]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.87 | 2.39 | 0.13x | 293.72x | 330.91x | -2.468 |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.39 | 143.6 | 8.25x | 104.44x | 37.68x | -2.019 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.782 | 0.927 | 1.19x | 72.08x | 25.35x | -1.858 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.61 | 2.11 | 0.58x | 51.11x | 59.32x | -1.708 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.42 | 24.94 | 17.6x | 34.32x | 35.54x | -1.536 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.140 | 0.254 | 1.81x | 33.52x | 17.94x | -1.525 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.750 | 14.20 | 18.9x | 21.08x | 19.23x | -1.324 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.25 | 1.65 | 1.32x | 19.25x | 10.72x | -1.284 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.061 | 1.19 | 19.4x | 19.24x | 20.61x | -1.284 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.062 | 1.34 | 21.7x | 19.02x | 11.31x | -1.279 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 7.51 | 10.99 | 1.46x | 15.60x | 22.61x | -1.193 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.47 | 3.53 | 0.64x | 14.11x | 7.80x | -1.150 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.447 | 1.59 | 3.50x | 11.78x | 6.62x | -1.071 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.567 | 3.40 | 6.00x | 10.60x | 7.12x | -1.025 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 29.92 | 171.1 | 5.70x | 9.44x | 11.04x | -0.975 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.022 | 0.381 | 17.3x | 8.35x | 15.41x | -0.921 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.58 | 18.88 | 12.0x | 6.68x | 7.19x | -0.825 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.55 | 18.56 | 12.0x | 5.89x | 3.89x | -0.770 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.009 | 0.895 | 95.7x | 5.49x | 4.00x | -0.740 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.28 | 106.1 | 10.3x | 4.65x | 9.17x | -0.667 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.855 | 5.63 | 6.58x | 4.47x | 4.75x | -0.650 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 322.8 | 3,059.4 | 9.48x | 4.35x | 5.06x | -0.638 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 21.90 | 636.6 | 29.1x | 4.24x | 3.87x | -0.628 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.411 | 8.03 | 19.5x | 4.06x | 3.40x | -0.609 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.70 | 130.6 | 17.0x | 3.62x | 4.37x | -0.559 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 14.82 | 223.2 | 15.1x | 2.73x | 2.65x | -0.436 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.64 | 133.0 | 23.6x | 2.58x | 4.74x | -0.412 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.72 | 9.77 | 5.68x | 2.29x | 2.62x | -0.360 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 8.73 | 129.4 | 14.8x | 2.25x | 3.68x | -0.352 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.33 | 31.73 | 9.54x | 2.10x | 3.45x | -0.323 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 21.87 | 634.3 | 29.0x | 1.49x | 2.10x | -0.174 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 21.91 | 604.5 | 27.6x | 1.46x | 2.60x | -0.163 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 21.79 | 615.5 | 28.3x | 1.23x | 3.35x | -0.088 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.922 | 8.25 | 8.94x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.94 | 14.20 | 4.84x | n/a | n/a | n/a |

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
| `wave-25` | 114/118 | 6.11x | n/a | n/a | n/a | 4.95x | 6.28x | 7.20x | 6.16x |
| `wave-26b` | 114/118 | 6.06x | 3.66x | 6.29x | 8.51x | 4.92x | 6.26x | 7.07x | 6.09x |
| `wave-27` | 114/118 | 6.47x | 4.17x | 6.63x | 8.92x | 5.35x | 6.69x | 7.56x | 6.44x |
| `wave-22a` | 114/118 | 6.17x | 3.68x | 6.38x | 8.63x | 5.00x | 6.38x | 7.23x | 6.19x |
| `wave-21b` | 114/118 | 6.07x | 3.69x | 6.24x | 8.49x | 4.98x | 6.30x | 6.90x | 6.06x |
| `wave-28` | 114/118 | 6.14x | 3.70x | 6.35x | 8.63x | 5.03x | 6.36x | 7.00x | 6.14x |
| `wave-26a` | 114/118 | 6.59x | 4.24x | 6.77x | 9.05x | 5.41x | 6.82x | 7.50x | 6.58x |
| `wave-24` | 114/118 | 6.36x | 3.94x | 6.58x | 9.03x | 5.08x | 6.58x | 7.16x | 6.47x |
| `wave-28d` | 114/118 | 6.34x | 4.05x | 6.51x | 8.97x | 5.12x | 6.59x | 7.04x | 6.38x |


## Isolated & Feature-Toggle A/B Experiments

_Standalone paired A/B runs (baseline flags off vs a single feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` flags cells the experiment arm unilaterally dropped; `⚠ native drift >2%` flags native-denominator drift._

| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Key Cell Deltas / Notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `iso-01-scalar-return-abi` | ISO-01 · Scalar Product/Sum Return ABI (`-Dghcjvm.codegen.scalarReturnAbi=true`) | `d75ab3334` | 14.4x → 15.2x (+5.4%) | 14.4x → 15.1x (+4.4%) | 27.3x → 31.7x (+16.0%) | 34.7x → 39.0x (+12.3%) | **OPT-IN** | `tail-sum:int64` -8.6% · `bspt` +35.9%; Speeds up `tail-sum:int64` (`-8.4%`), but polymorphic return guards bloat mixed callers (`rb-tree-map`, `json-parse-render`); superseded by Wave 23 static `$unboxed` sibling workers. |
| `iso-02a-bounded-direct-tail` | ISO-02a · Depth-Bounded Direct Cross-Function Tail Calls (`-Dghcjvm.codegen.boundedDirectTail=true`, `tailBudget=24`) | `5fa39064d` | 14.4x → 14.0x (-2.9%) | 14.4x → 13.9x (-3.9%) | 27.3x → 26.6x (-2.5%) | 34.7x → 34.3x (-1.1%) | **PROMOTE** | `tail-sum:int64` -17.5% · `sorting` +3.4%; Across-the-board winner: `tail-sum:int64` `-17.5%`, `json-parse-render` `-5.2%`, `rewrite` `-8.5%` (faster on 9/10 NoFib); queued for Wave 22A promotion. |
| `iso-02b-immediate-return-cont` | ISO-02b · Immediate-Return Continuation Bypass (`-Dghcjvm.codegen.immediateReturnCont=true`) | `5fa39064d` | 14.4x → 14.4x (+0.1%) | 14.4x → 14.2x (-2.0%) | 27.3x → 28.5x (+4.4%) | 34.7x → 36.7x (+5.7%) | **OPT-IN** | `tail-sum:int64` -18.3% · `thunk-sieve:default` +14.9%; Speeds up tight scalar loops (`tail-sum:int64` `-18.2%`, `rewrite` `-16.0%`), but caller bytecode duplication hits C2 inline budgets on `thunk-sieve` and `opaque-pap`. |
| `iso-03a-single-entry-thunk` | ISO-03a · Non-Updating `"single-entry"` One-Shot Thunks (`-Dghcjvm.codegen.singleEntryThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.3%) | 14.4x → 13.7x (-4.9%) | 27.3x → 26.8x (-2.0%) | 34.7x → 34.6x (-0.2%) | **PROMOTE** | `tail-sum:int64` -23.6% · `anna` +3.8%; Strong winner across Temurin & GraalVM: `tail-sum:int64` `-21.0%` (`-23.5%` Graal), `higher-order-pap:fusion` `-3.7%`, `nqueens` `-2.5%`, `rewrite` `-18.6%`; queued for Wave 22A promotion. |
| `iso-03b-selector-thunk` | ISO-03b · RTS `SelectorThunk` Graph Shortening (`-Dghcjvm.codegen.selectorThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.1%) | 14.4x → 13.8x (-4.3%) | 27.3x → 27.3x (+0.0%) | 34.7x → 34.7x (+0.1%) | **PROMOTE** | `tail-sum:int64` -22.2% · `bspt` +4.9%; Strong warm winner: `higher-order-pap:fusion` `-6.8%`, `tail-sum:int64` `-20.5%`, `rewrite` `-7.1%` (`-15.7%` Graal); queued for Wave 22A promotion. |
| `iso-04a-manifest-condy` | ISO-04a · CONSTANT_Dynamic Manifest Statics (-Dghcjvm.codegen.manifestCondy=true) | `8eb031009` | 12.2x → 12.2x (-0.4% ratio, -0.4% JVM) · shared native | 12.4x → 12.4x (+0.1% ratio, +0.1% JVM) · shared native | 6.63x → 6.46x (-2.5% ratio, +0.4% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `scs`, `symalg`, `veritas`) | 8.47x → 8.59x (+1.5% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`parser`, `rewrite`, `symalg`) | **PROMOTE** | `symalg` -32.5% · `parser` +21.7%; Compile-time CONSTANT_Dynamic settled manifest Con/Info descriptors (-Dghcjvm.codegen.manifestCondy=true, cafBootstrap=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, 100% -XX:AOTCache-clean): Temurin 25 warm 12.25x -> 12.20x (-0.4% ratio & JVM: unsafe-downcall -22.8%, safe-downcall -6.0%, bignum:show -4.9%, callback -4.1%, atomic-primops-cas -3.7%); GraalVM 25 warm 12.43x -> 12.44x (+0.1% GM, -0.16% total JVM: fusion -4.6%, rb-tree-map -3.8%, callback -3.2%); Temurin NoFib-13 6.63x -> 6.46x (-2.5% ratio, +0.4% JVM); GraalVM NoFib-13 -0.1% JVM (eliminating ISO-09 +57.7% load-time rewrite penalty). Promoted into Wave 22B LinkerCondyBootstrap. |
| `iso-04b-caf-bootstrap` | ISO-04b · Self-Sealing CAF MutableCallSite (-Dghcjvm.codegen.cafBootstrap=true) | `8eb031009` | 12.2x → 12.4x (+1.2% ratio, +1.1% JVM) · shared native | 12.4x → 12.4x (-0.1% ratio, -0.0% JVM) · shared native | 6.63x → 6.62x (-0.1% ratio, +0.1% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`) | 8.47x → 8.65x (+2.2% ratio, +0.3% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`, `scs`) | **OPT-IN** | `ffi-downcall-upcall:foreignptr-finalize` -15.9% · `ffi-downcall-upcall:foreignptr-finalize` +40.9%; Self-sealing CAF MutableCallSite with batched syncAll (-Dghcjvm.codegen.cafBootstrap=true, manifestCondy=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, L4/L5 async-revert & no-<clinit> checks green): GraalVM 25 warm 12.43x -> 12.42x (-0.10% ratio, -0.05% JVM); Temurin 25 NoFib-13 6.63x -> 6.62x (-0.14% ratio, +0.14% JVM); GraalVM 25 NoFib-13 +0.32% JVM; Temurin 25 warm 12.25x -> 12.39x (+1.18% ratio, +1.11% JVM due to per-CAF MutableCallSite bootstrap + MH indirection vs statics[k] + instanceof Con peek). Retained opt-in (-Dghcjvm.codegen.cafBootstrap=true, default=false). |
| `iso-05-sealed-flat-pap` | ISO-05 Sealed Flat Pap Split (64B -> 24-32B, flat-preserving adopt + shapeTag tableswitch) | `d26c30d40` | 12.5x → 12.3x (-1.5% ratio, -1.5% JVM) · shared native | 12.6x → 12.5x (-1.0% ratio, -1.0% JVM) · shared native | 6.47x → 6.66x (+2.9% ratio, +1.0% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `symalg`) | 8.69x → 8.63x (-0.7% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `bspt`) | **PROMOTE** | `tak:default` -28.4% · `binary-trees` +16.1%; W22C pre-benchmark fixes applied (flat-preserving Pap.adopt R1+R1->R2 / W1+W1->W2 / W1+R1->W1R1, Pap.shapeTag tableswitch avoiding TypeProfileWidth=2 megamorphism, branch-vs-W21-master comparator). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 12.50x -> 12.31x (-1.5% ratio & JVM: tak -22.6% [1.48x -> 1.15x], safe-downcall -20.1% [2.28x -> 1.82x], thread-enumerate -9.1%, unsafe-downcall -6.4%, atomic-primops-cas -4.1%, tail-sum:int64 -3.2%); GraalVM 25 warm 12.63x -> 12.50x (-1.0% ratio & JVM: foreignptr-finalize -18.0%, tak -13.0%, async -9.6%, tail-sum:int64 -4.3%); Graal NoFib-13 8.69x -> 8.63x (-0.7%); Temurin NoFib-13 +1.0% JVM. Promoted into Wave 26A (wide Con kept off). |
| `iso-06-tmc` | ISO-06 Tail Modulo Cons (dedicated Con.TmcR2 + storeStoreFence; final Con.R2.r1 restored) | `2592a5cad` | 13.2x → 13.3x (+0.8% ratio, +0.7% JVM) · shared native | 13.4x → 13.6x (+0.8% ratio, +0.6% JVM) · shared native | 6.99x → 7.06x (+1.0% ratio, -0.2% JVM) · shared native · ⚠ native drift >2% (`anna`, `rewrite`, `sorting`, `veritas`) | 9.15x → 9.09x (-0.7% ratio, -0.6% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `veritas`) | **OPT-IN** | `stm-contended-bank:default` -23.9% · `ffi-downcall-upcall:foreignptr-finalize` +30.8%; W22C pre-benchmark fixes applied (final Con.R2.r1 restored, dedicated Con.TmcR2, W17-HF3). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Graal NoFib-13 9.15x -> 9.09x (-0.7%: sorting -4.5%, veritas -4.4%, parser -3.1%, boyer -2.6%); Temurin NoFib-13 6.99x -> 7.06x (treejoin -2.1%, parser -1.4%); Temurin warm 13.19x -> 13.28x (+0.7%), Graal warm 13.47x -> 13.56x (+0.6%, stm-contended-bank -22.6%, opaque-pap -8.3%). Base list map/filter use lazy let-bound tails; kept opt-in (-Dghcjvm.codegen.tmc=true) for strict spine builders. |
| `iso-07a-top-stack-cache` | ISO-07a · Scalar Top-of-Stack Ref Cache (-Dghcjvm.codegen.topStackCache=true, topR0..3) | `d7b465603` | 13.6x → 14.5x (+6.7% ratio, +6.8% JVM) · shared native · **CRASHED / INVALID** | 13.8x → 15.0x (+8.5% ratio, +8.4% JVM) · shared native · **CRASHED / INVALID** | 6.88x → 6.92x (+0.6% ratio, +0.0% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`, `symalg`) | 8.93x → 8.86x (-0.8% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`) | **REJECT** | **CRASHED / INVALID (`exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`)**; `stm-contended-bank:default` -14.2% · `ffi-downcall-upcall:safe-downcall` +51.0%; W22C pre-benchmark fixes applied (static final TOP_CACHE_ON, refs-only topR0..3 helpers, gated rsHighWater). Falsified on both correctness and throughput: unilateral 0/3 crashes on exception-catch-unwind:{sync,cancel-O0} (range-unwind misses cached topR slots), plus +6.7% Temurin warm (13.61x -> 14.52x) and +8.8% GraalVM warm (14.77x -> 16.07x) regression from topRCount/spillTopCache safe-point overhead; superseded by Wave 14 ShadowFrameLowering and Wave 24 $jvmDirect register locals. |
| `iso-07b-coalesced-stack-nulling` | ISO-07b · Safe-Point-Coalesced Stack Nulling (-Dghcjvm.rts.coalescedStackNulling=true) | `d7b465603` | 14.0x → 14.5x (+3.8% ratio, +3.9% JVM) · shared native | 14.2x → 14.7x (+3.7% ratio, +3.7% JVM) · shared native | 6.88x → 7.04x (+2.3% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`anna`, `boyer`, `eff/S`, `parser`, `veritas`) | 8.93x → 8.98x (+0.6% ratio, -0.8% JVM) · shared native · ⚠ native drift >2% (`boyer`, `eff/S`, `rewrite`, `scs`, `sorting`, `veritas`) | **REJECT** | `ffi-downcall-upcall:unsafe-downcall` -22.4% · `tail-sum:integer-tail` +26.9%; Safe-point-coalesced rs[rsp..rsHighWater] nulling (-Dghcjvm.rts.coalescedStackNulling=true vs false, Wave 22C static-final gated, 0 crashes across 34/34 warm & 13/13 NoFib): per-push rsHighWater tracking + bulk Arrays.fill at safe points regresses Temurin warm +3.8% (14.00x -> 14.54x) and GraalVM warm +3.7% (14.21x -> 14.73x) because ShadowFrameLowering + $pure/$jvmDirect already avoid stack pushes on hot loops; rejected. |
| `iso-07c-generational-zgc` | ISO-07c — JDK 25 Generational ZGC (-XX:+UseZGC) vs default G1GC | `d53e080c0` | 10.5x → 10.4x (-0.2% ratio, -0.0% JVM) · shared native | 11.4x → 10.9x (-4.8% ratio, -5.1% JVM) · shared native | 6.50x → 6.29x (-3.3% ratio, -3.7% JVM) · shared native · ⚠ native drift >2% (`parser`) | 8.23x → 8.20x (-0.3% ratio, -4.1% JVM) · shared native · ⚠ native drift >2% (`anna`, `eff/S`, `parser`, `rewrite`, `sorting`, `symalg`) | **OPT-IN** | `eff/S` -39.9% · `ffi-downcall-upcall:safe-downcall` +58.1%; Factored --gc zgc A/B on Apple M1 (darwin-4, 0 crashes): GraalVM 25 warm -4.8% (11.42x -> 10.88x, jvm_ms -5.1%), Temurin 25 NoFib-13 -3.3% (6.50x -> 6.29x, eff/S 2.62x -> 1.57x [-39.9%]), GraalVM 25 NoFib-13 jvm_ms -4.1% (eff/S -26.1%, scs -6.0%, binary-trees -5.1%, boyer -5.0%), Temurin 25 warm -0.2% (10.46x -> 10.44x); supported via --gc zgc / -optjvm -XX:+UseZGC with separate Leyden AOT cache key. |
| `iso-08-eval-bootstrap-pic` | ISO-08 · Polymorphic `EvalBootstrap` Force-Site Inline Caches (`-Dghcjvm.codegen.evalBootstrap=true`) | `b5a502aed` | 15.3x → 17.9x (+17.3%) | 15.3x → 17.5x (+14.2%) | 26.3x → 28.0x (+6.5%) | n/a | **REJECT** | `tail-sum:int64` -11.1% · `higher-order-pap:opaque-pap` +38.1%; Speeds up monomorphic `tail-sum:int64` (`-11.1%`), but `MethodHandle` PIC guards bloat C2/Graal inlining at polymorphic force sites (`opaque-pap`, `rb-tree-map`, `thunk-sieve`). |
| `iso-09-loader-condy-specialize` | ISO-09 `-Dghcjvm.loader.condySpecialize=true` (class-load Constant_Dynamic import fold) | `4fbdc6a96` | 11.1x → 10.8x (-3.2% ratio, -2.6% JVM) · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `exception-catch-unwind:async`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `fib:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `rb-tree-map:default`, `stm-contended-bank:default`, `tak:default`) | 11.9x → 11.1x (-7.0% ratio, -4.7% JVM) · ⚠ native drift >2% (`bignum-arith-show:show`, `exception-catch-unwind:async`, `higher-order-pap:opaque-pap`, `stm-contended-bank:default`, `thunk-sieve:default`) | 6.41x → 10.1x (+57.7% ratio, +57.8% JVM) · ⚠ native drift >2% (`banner`, `bernouilli`, `binary-trees`, `boyer`, `cryptarithm1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `eliza`, `exp3_8`, `fibheaps`, `fish`, `gg`, `grep`, `hartel/genfft`, `hartel/ida`, `hartel/parstof`, `hartel/sched`, `hartel/wave4main`, `knights`, `lambda`, `lcss`, `multiplier`, `para`, `pic`, `reverse-complement`, `rewrite`, `scc`, `simple`, `sorting`, `sphere`) | 8.40x → 12.4x (+47.9% ratio, +49.7% JVM) · ⚠ native drift >2% (`banner`, `boyer`, `cichelli`, `compress`, `cryptarithm2`, `digits-of-e2`, `eff/CS`, `eliza`, `fibheaps`, `gamteb`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/genfft`, `hartel/ida`, `hartel/listcopy`, `hartel/parstof`, `hartel/sched`, `hartel/typecheck`, `hartel/wang`, `hidden`, `infer`, `knights`, `lambda`, `life`, `maillist`, `mandel2`, `mkhprog`, `multiplier`, `paraffins`, `pidigits`, `pretty`, `primes`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `spectral-norm`, `symalg`, `tak`, `veritas`) | **OPT-IN** | `ffi-downcall-upcall:safe-downcall` -43.5% · `pretty` +136.1%; GraalVM 25 warm -12.6% (12.71x -> 11.11x; -13.1% direct JVM wall); Temurin 25 warm flat (+1.9%); runtime ClassFile.transformClass on class load regresses cold-start (+81.8% Temurin cold 12.24x -> 22.25x, +89.4% Graal cold 12.64x -> 23.94x, +57.7% Temurin NoFib 6.41x -> 10.11x) and bypasses -XX:AOTCache. Kept opt-in (default false); link-time specialization moves to Wave 22B. |
| `iso-10-trace-jit` | ISO-10 · Runtime `TraceJIT` Hidden-Class Superblocks (`-Dghcjvm.rts.traceJit=true`) | `6fcf0567e` | 14.0x → 17.1x (+21.8% ratio, +21.9% JVM) · shared native | 14.2x → 17.5x (+22.8% ratio, +22.8% JVM) · shared native | 7.02x → 7.93x (+12.9% ratio, +11.6% JVM) · shared native · ⚠ native drift >2% (`eff/S`, `parser`, `scs`) | 9.01x → 9.94x (+10.3% ratio, +8.3% JVM) · shared native · ⚠ native drift >2% (`anna`, `binary-trees`, `eff/S`, `parser`, `symalg`) | **REJECT** | `eff/S` -3.2% · `higher-order-pap:fusion` +52.5%; W22C pre-benchmark fixes applied (lock-free hotness counters, 1-entry tryEnter cache, single-owner entry nursery buffering, per-step stepGate proof). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 14.04x -> 17.10x (+21.8% ratio, +21.9% JVM: addr-scan-copy +41.1%, atomic-primops-cas +39.6%, tail-sum:int64 +38.7%, fusion +36.8%); GraalVM 25 warm 14.22x -> 17.47x (+22.8% ratio, +22.8% JVM); Temurin 25 NoFib-13 7.02x -> 7.93x (+12.9% ratio, +10.9% JVM); GraalVM 25 NoFib-13 9.01x -> 9.94x (+10.3% ratio, +8.3% JVM). Runtime Dispatcher block-trace recording/guards/side-exits lose to C2/Graal method-JIT inlining and static $pureRec/$unboxed/$jvmDirect lowering. |
| `w18-frontend-cotune-shootout` | W18-Cotune · Selective GHC Frontend Passes (`--frontend-cotune`: `-fdicts-strict -fspec-constr -flate-dmd-anal`) | `2c62191ce` | n/a | n/a | 11.7x → 11.3x (-3.1%) | n/a | **PROMOTE** | `fasta` -6.6% · `reverse-complement` -1.1%; Paired 3-shootout A/B (`fasta` `5.51x`, `reverse-complement` `8.08x`, `k-nucleotide` `32.75x`); queued for boot-archive re-export & default enablement in Waves 22A/25. |
| `w22b-pre-loader-fix` | Wave 22B (pre-Loader-fix 6-suite on darwin-3: warm record 10.97× Temurin / 11.68× Graal; exposed +335ms Loader.check cold decode fixed in c070ac0b5) | `c0ee97d22` | 11.0x → 11.0x (-0.8% ratio, -0.8% JVM) · shared native | 11.8x → 11.7x (-1.2% ratio, -1.0% JVM) · shared native | 6.14x → 6.99x (+13.8% ratio, +17.4% JVM) · shared native · ⚠ native drift >2% (`anna`, `ansi`, `awards`, `banner`, `bernouilli`, `boyer`, `boyer2`, `calendar`, `circsim`, `compress`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `exact-reals`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `gcd`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `kahan`, `lcss`, `life`, `lift`, `linear`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pidigits`, `power`, `pretty`, `primetest`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `rfib`, `scc`, `simple`, `sorting`, `spectral-norm`, `sphere`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`) | 8.10x → 8.59x (+6.1% ratio, +16.8% JVM) · shared native · ⚠ native drift >2% (`anna`, `ansi`, `atom`, `awards`, `banner`, `bernouilli`, `binary-trees`, `boyer`, `boyer2`, `bspt`, `cacheprof`, `calendar`, `cichelli`, `circsim`, `clausify`, `compress`, `compress2`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/CS`, `eff/CSD`, `eff/S`, `eff/VSD`, `eff/VSM`, `eliza`, `exact-reals`, `exp3_8`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `fulsom`, `gcd`, `gen_regexps`, `gg`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/transform`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `k-nucleotide`, `kahan`, `knights`, `lambda`, `last-piece`, `lcss`, `life`, `lift`, `linear`, `mandel`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pic`, `pidigits`, `power`, `pretty`, `primes`, `primetest`, `prolog`, `puzzle`, `queens`, `reptile`, `reverse-complement`, `rewrite`, `rsa`, `scc`, `scs`, `simple`, `sorting`, `spectral-norm`, `sphere`, `symalg`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`, `wheel-sieve2`, `x2n1`) | **OPT-IN** | `stm-contended-bank:default` -24.2% · `eff/S` +65.3%; 35/35 Temurin warm 11.05× -> 10.97× (-0.8%) & GraalVM warm 11.82× -> 11.68× (-1.1%, new warm record); routed to A/B per Gate 2 (<3% geomean move) while fixing Loader.check double elementList() cold decode in c070ac0b5 and $StaticLink manifest pairing in 280826e78 (b<N>$sdirect). |
| `w22b-w23-sdirect-gate2` | Wave 22B + Wave 23 Merged Gate-2 Probe (in-class `b<N>$sdirect` 191/207 + `$unboxed` 27/207 on darwin-3) | `280826e78` | 14.2x → 14.1x (-0.6% ratio, -0.6% JVM) · shared native | n/a | 7.70x → 8.23x (+6.9% ratio, +8.5% JVM) · shared native · ⚠ native drift >2% (`cryptarithm1`, `cryptarithm2`, `fft2`, `hpg`, `n-body`, `sphere`, `veritas`) | n/a | **OPT-IN** | `higher-order-pap:opaque-pap` -3.0% · `parser` +11.0%; Gate 1 real boot-archive firing: 207/207 manifest-paired classes (0 $StaticLink), 191/207 b<N>$sdirect modules, 27/207 $unboxed modules. Gate 2 shared-native (darwin-3 vs W28): opaque-pap 22.23× -> 21.56× (-3.03%), bytestring-builder-binary 17.86× -> 17.61× (-1.40%), bignum:arith 91.42× -> 90.20× (-1.34%), fusion -0.51%, tak -0.36%; staged for combined longitudinal promotion with Wave 24 ($jvmDirect) after scoping bulk linkerCondy to opt-in. |
| `w23-unboxed-gate2` | Wave 23 Gate-2 Probe (`$unboxed` 15 pure-`<init>` `UnboxedRet` shapes + `ImportDirectLowering` `WeakDocKey` GC fix on darwin-4) | `31b4fdab9` | 14.8x → 14.8x (-0.2% ratio, -0.2% JVM) · shared native · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `tak:default`) | n/a | 29.9x → 31.6x (+5.8% ratio, +6.7% JVM) · shared native · ⚠ native drift >2% (`n-body`, `sphere`) | n/a | **OPT-IN** | `tak:default` -6.1% · `sphere` +9.9%; Gate 1 real boot-archive firing: 0/207 -> 26/207 $unboxed classes & 0/207 -> 52/207 ImportBootstrap classes. Gate 2 shared-native ABBA (darwin-4): tak -6.11% warm, tail-sum:integer-tail -1.95%, rb-tree-map -1.22%, carry-overflow +0.26% (GHC -O1 inlines $wprobe into local LetRec $wgo; awaits Wave 28B LambdaLiftPass). Also isolated +121-145ms cold NoFib tax to default-on bulk LinkerCondyBootstrap (502,943 CP entries; fixed by keeping linkerCondy opt-in). |


## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Longitudinal wave snapshots require `--tier all` (39 cells including Tier-4 `json-parse-render`); partial `--tier 1,2,3` ingests are rejected unless `--allow-partial-tier` is passed.
- `--reuse-native-from` preserves per-fork `native_fork_ns` / `native_geomean_ns` (never substituting the arithmetic-mean `native_mean_ns` into geometric-mean ratios) and keeps sub-tick `0 ns` cells (`bignum-arith-show:sentinel-t22671`) `unresolved`.
- `nofib_summary` is strictly Temurin (`jvm_variant == "temurin"`); GraalVM NoFib JSONs use `--ingest-graal-nofib-json` (`graal_nofib_summary`).
- Longitudinal `post-wave*` snapshots require `--claim-target <cell>[:<min_drop_pct>]` (default `>= 15%` drop on the wave's named sentinel cell) or `--min-geomean-drop-pct <pct>` (unless `--allow-plumbing-stage` is explicitly authorized); non-moving experiments belong in `--ingest-ab` (`opt-in` / `reject`).
- Collateral regression caps ride along on every longitudinal `post-wave*` ingest (`--allow-plumbing-stage` opts out): paired warm geomean `+2%`, paired cold geomean `+5%`, per-cell warm `+25%` (baseline `jvm_warm_ms >= 5.0` ms, ratio *and* direct `jvm_ms` must both exceed the cap; `--allow-cell-regression <cell>` exempts named cells, recorded in `snapshot["method"]["allowed_cell_regressions"]`).
- Sidecar `SPECULATION_ABORT_STORM` (`spec_attempts >= 10000` with `> 50%` aborts) and `ALLOCATION_SPIKE` (`>= 65536` bytes baseline rising `> 25%`) guards run on every ingest carrying `BenchLauncher` sidecar telemetry; `RtsSwitchPoints` state is recorded per fork (`switch_points`, `sp_single_fiber_unbounded`).
- Guest fast-path floors are scanned from `.class` bytecode by `scripts/audit_jar_fastpaths.py` (`$direct` / `$pure` / `$pureRec` / `$unboxed` / `$jvmDirect` / `$sdirect` methods plus `ImportBootstrap` / `ApplyBootstrap` / `LinkerCondyBootstrap` constant-pool references).
- Longitudinal wave and NoFib ingests enforce host consistency against the canonical wave host (`aarch64-darwin-3`) unless `--allow-cross-host` is explicitly passed.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
