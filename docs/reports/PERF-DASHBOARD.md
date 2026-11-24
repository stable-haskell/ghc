# Managed/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(Target/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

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
| `2026-11-17-post-wave29-darwin3` | 2026-11-17T10:24:00Z | `8b0ffcb7d` | Post-Wave 29A..D (PeepholeLicmPass loop-header CaseE hoist + depth-3 spine unswitch -> LambdaLift + RTS flatPap/catch#/FFI/IS-div fast paths, darwin-3; Temurin warm 6.09x [-21.1%], cold 10.56x [-8.2%], NoFib 114/118 6.70x; Graal warm 6.40x [-22.9%], cold 10.85x [-7.6%], NoFib 114/118 8.61x) | 35 | 6.09x | 0.785 | 10.6x |
| `2026-11-18-post-wave28c-darwin3` | 2026-11-18T08:31:41Z | `74f131e0d` | Post-Wave 28C (CountedArrayLoop SWAR + CharBuilderSink + BigNat crossover foundation) | 35 | 3.80x | 0.580 | 8.33x |
| `2026-11-18-post-wave30-darwin3` | 2026-11-18T13:49:33Z | `58fb1fc5e` | Post-Wave 30A..G + W29E + W32A (Hadrian -O2 unfoldings + LetE LICM + flat Pap/ + PIC Thunk->Pap + inline catch#/mask*#/STM + Thunk.forceDirect, darwin-3; Temurin warm 3.77x [-0.8%, sync -27.3%, fusion -14.1%], cold 8.42x, NoFib 114/118 6.54x; Graal warm 3.84x, cold 8.68x, NoFib 114/118 8.47x) | 35 | 3.77x | 0.576 | 8.42x |
| `2026-11-18-post-wave31-darwin3` | 2026-11-18T17:15:38Z | `a49e12969` | Post-Wave 28F + Wave 31 (>=32-limb BigInteger crossover + base-10^19 show-fold + spowImpl1 pow2 + MAX_JVM_DIRECT_DEPTH=256 + 1024-step SIMD strip-mining + HO Pap devirt + SimdVectorOps, darwin-3; Temurin warm 3.48x [-7.6%, tail-sum:int64 0.13x -77.7%, show -57.4%, arith -55.4%], cold 8.52x, NoFib 114/118 5.98x [-8.6%]; Graal warm 3.56x [-7.4%], cold 8.72x, NoFib 114/118 7.68x [-9.4%]) | 35 | 3.48x | 0.542 | 8.52x |
| `2026-11-19-post-wave32-darwin3` | 2026-11-19T03:05:42Z | `ea58148dc` | Post-Wave 28E/28G + Wave 29F + Wave 32B..D (CharBuilderSink + counted BS.pack deforestation +  Addr#/touch# + inline StmTxn/TVar/WaitEdge/MVar + OptimisticEval, darwin-3; Temurin warm 2.75x [-21.1%, bytestring-builder-binary 6.16x -62.0%, thread-enumerate 4.33x -46.0%, json-parse-render 5.25x -40.5%, 10 cells <1.0x], cold 7.97x [-6.5%], NoFib 114/118 6.23x; Graal warm 2.93x [-17.7%], cold 8.20x [-6.0%], NoFib 114/118) | 35 | 2.75x | 0.439 | 7.97x |
| `2026-11-19-post-wave33-darwin3` | 2026-11-19T07:39:25Z | `ba56bf965` | Post-Wave 28F/29G + Wave 33A/B (32-step foreign tiles + 2-chunk show tile + ThreadId# $jvmDirect + Thunk.enterForCaseReturn + wide-loop $direct + smallFrame/indy-void/flat-Pap PIC, darwin-3; Temurin warm 2.25x [-18.2%, word-bitops:wrapper 0.85x -83.4%, unsafe-downcall 2.68x -67.6%, foreignptr-finalize 3.19x -61.5%, opaque-pap 7.91x -49.2%, fusion 1.05x -48.7%, 11 cells <1.0x], cold 8.62x, NoFib 114/118; Graal warm 2.64x [-10.0%], cold 8.88x, NoFib 114/118) | 35 | 2.25x | 0.352 | 8.62x |
| `2026-11-19-post-wave33c-darwin3` | 2026-11-19T10:35:56Z | `4d55f4e28` | Post-Wave 28E/28F/28G Stage-2 + Wave 33C (writeWord8OffAddr# pack loop + bytestring-pack-eq-sink + strict-suffix $wspan + finite-acc reverse + DEC_PAIRS + array-free wide Thunk envs + direct oversaturated [VOID] calls, darwin-3; Temurin warm 2.18x [-2.9%, bytestring-builder-binary 2.40x -53.4%, fusion 0.82x -22.2%, show 9.04x -5.1%, 12 cells <1.0x], cold 8.55x, NoFib 114/118 6.69x; Graal warm 2.46x [-6.8%], cold 8.83x, NoFib 114/118) | 35 | 2.18x | 0.339 | 8.55x |
| `2026-11-19-post-wave33d-darwin3` | 2026-11-19T12:36:30Z | `4dd2e48c0` | Post-Wave 28E/28G Stage-3 + Wave 33D (ListOps.appendEvaluated/wspanEvaluated + either-pair-span-strict + BS.pack Builder chunk sink + sync-catch range unwind + ThunkEntry PIC + 256-deep jvmDirect, darwin-3; Temurin warm 2.18x [json-parse-render 2.78x / 0.897s -40.1% (<1.3s target met!), bytestring-builder-binary 2.17x -9.7%, exception:sync 17.08x -4.5%, 12 cells <1.0x], cold 8.45x [-1.2%], NoFib 114/118; Graal warm 2.54x [bytestring-builder-binary 1.99x, json-parse-render 2.82x, 15 cells <2.0x], cold 8.74x [-1.0%], NoFib 114/118) | 35 | 2.18x | 0.338 | 8.45x |
| `2026-11-20-post-wave34a-darwin3` | 2026-11-19T21:56:50Z | `dfaf3845d` | Post-Wave 28F Stage-3D..F + Wave 33E + Wave 34A (counted Integer loop runner + worker inlining + stream-thunk drain + guarded OptimisticEval + jvmDirect (#,#) multi + inline let-no-escape joins + w!! + sub-270B BigNatOps, darwin-3; Temurin warm 1.92x [-11.8%, <2.0x milestone!, opaque-pap 1.53x -80.3%, carry-overflow 1.75x -79.9%, bignum:arith 7.93x -77.8% (<8.0x target met!), integer-divmod 3.11x -69.6%, bignum:show 6.54x -27.6% (<8.0x target met!), bytestring-builder 1.96x -9.8%, exception:sync 15.45x -9.5%, json-parse-render 2.61x / 0.842s -6.1%, 17 cells <2.0x, 11 cells <1.0x], cold 8.43x, NoFib 114/118 6.64x; Graal warm 2.12x [-16.6%, 17 cells <2.0x], cold 8.62x [-1.4%], NoFib 114/118 8.19x [-4.0%]) | 35 | 1.92x | 0.284 | 8.43x |
| `2026-11-20-post-wave34b-darwin3` | 2026-11-20T00:47:36Z | `8bb000a1b` | Post-Wave 34B + Wave 34C + Wave 29H (structural-subterm speculative pure-thunk elision in jvmDirect + sink-base-case-thunk + strict-consumed-map + remInt# mod-zero fold + 256-deep Apply / 640-deep Thunk direct budgets + sub-325B sync unwind + pushContinuation + Capability.dispatchingFiber, darwin-3; Temurin warm 1.80x [-6.1%, rb-tree-map 2.24x -72.2%, exception:async 16.43x -8.5%, atomic-primops-cas 5.53x -8.2%, mvar-pingpong 8.88x -7.4%, integer-divmod 2.91x -6.6%, thunk-sieve 9.46x -5.9%, 17 cells <2.0x, 11 cells <1.0x], cold 8.27x [-1.9%], NoFib 114/118 6.63x; Graal warm 2.05x [-3.2%, rb-tree-map 1.99x -75.2%, 18 cells <2.0x, 12 cells <1.0x], cold 8.52x [-1.2%], NoFib 114/118 8.22x) | 35 | 1.80x | 0.256 | 8.27x |
| `2026-11-20-post-wave34d-darwin3` | 2026-11-20T02:37:51Z | `b42de71ce` | Post-Wave 34D + 29I + 33F/G (bounded sieve fusion, fused stepCapability, inline MVar/mask) | 35 | 1.64x | 0.214 | 8.14x |
| `2026-11-20-post-wave34k-darwin3` | 2026-11-20T08:20:00Z | `2911fc85b` | Post-Wave 34E..K + 29J..M + 33H..N (16-wave mega-batch: DONE-fiber census reclaim, pureRec fuel elision, upcall hot-loop, 64-bit BigNat divmod, ring mod 2^k, MVar/STM/Apply fast paths) | 35 | 1.39x | 0.143 | 7.99x |
| `2026-11-20-post-wave29s-darwin3` | 2026-11-20T11:58:10Z | `2430a9285` | Post-Wave 29N/O/P2/R/S2 (5-wave FFI + concurrency batch, darwin-3) | 35 | 1.32x | 0.121 | 7.88x |
| `2026-11-22-post-wave35d-darwin4` | 2026-11-22T07:25:52Z | `ed9cca32b` | Post-Wave 34N/P + 35A..D + 29Z (9-wave string/exception/concurrency/cold-link batch, darwin-4) | 35 | 1.31x | 0.116 | 7.43x |
| `2026-11-23-post-wave35h-darwin4` | 2026-11-22T21:05:25Z | `911832636` | Post-Wave 29X/Y/Z + 34Q-Fix/R/S + LLVM Phase B (10-wave RTS/FFI/BigNat/HOF batch, darwin-4) | 35 | 1.28x | 0.108 | 7.25x |
| `2026-11-23-post-wave35i-darwin4` | 2026-11-22T23:58:09Z | `d6b7906cf` | Post-Wave 35I (W33D Cold Lazy-Link + W34T TmcSlab + W34U-V2 BigNat) | 35 | 1.27x | 0.105 | 7.03x |
| `2026-11-23-post-wave36-w29ag-darwin3` | 2026-11-23T11:46:44Z | `376457441` | Post-Wave 36 + W29AG (Radix PointerCellTable + W34AD/AE + Unwind) | 35 | 1.25x | 0.098 | 6.25x |
| `2026-11-24-post-wave37-darwin4` | 2026-11-23T21:08:11Z | `23258282e` | Post-Wave 37 / Batch 8 (W34AF..AH + W29AI/AK: CSD Lazy-Import Cache + Stein/Lehmer GCD + Zero-Field Unwind + Single-Cap MVar, darwin-4) | 35 | 1.28x | 0.107 | 6.12x |
| `2026-11-24-post-wave38-darwin4` | 2026-11-24T03:32:09Z | `6f008b5b8` | Post-Wave 38 / Batch 9 (W33G Cold Link + W34AM..AP BigNat/Show + W29AR..AV STM/Unwind + W29AU Lazy Catch Pap Elision, darwin-4) | 35 | 1.27x | 0.105 | 6.22x |
<details>
<summary><strong>Host provenance</strong> (45 snapshots)</summary>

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
- `2026-11-17-post-wave29-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.52
- `2026-11-18-post-wave28c-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.60
- `2026-11-18-post-wave30-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.67
- `2026-11-18-post-wave31-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.37
- `2026-11-19-post-wave32-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.69
- `2026-11-19-post-wave33-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.97
- `2026-11-19-post-wave33c-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.79
- `2026-11-19-post-wave33d-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.91
- `2026-11-20-post-wave34a-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.47
- `2026-11-20-post-wave34b-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.81
- `2026-11-20-post-wave34d-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.13
- `2026-11-20-post-wave34k-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.54
- `2026-11-20-post-wave29s-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.89
- `2026-11-22-post-wave35d-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=6.88
- `2026-11-23-post-wave35h-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=3.89
- `2026-11-23-post-wave35i-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.20
- `2026-11-23-post-wave36-w29ag-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=6.27
- `2026-11-24-post-wave37-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.11
- `2026-11-24-post-wave38-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.09

</details>


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "Managed/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13", "wave-14", "wave-15", "wave-16", "wave-17", "wave-18", "wave-19", "wave-20", "wave-21", "wave-25", "wave-26b", "wave-27", "wave-22a", "wave-21b", "wave-28", "wave-26a", "wave-24", "wave-28d", "wave-29", "wave-28c", "wave-30", "wave-31", "wave-32", "wave-33", "wave-33c", "wave-33d", "wave-34a", "wave-34b", "wave-34d", "wave-34k", "wave-29s", "wave-35d", "wave-35h", "wave-35i", "wave-36", "wave-37", "wave-38"]
    y-axis "log10(Target/Native)" 0.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208, 1.194, 1.144, 1.093, 1.094, 1.105, 1.049, 1.051, 1.047, 1.047, 1.048, 1.045, 1.044, 1.042, 1.043, 1.043, 0.975, 0.888, 0.785, 0.580, 0.576, 0.542, 0.439, 0.352, 0.339, 0.338, 0.284, 0.256, 0.214, 0.143, 0.121, 0.116, 0.108, 0.105, 0.098, 0.107, 0.105]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257, 1.259, 1.209, 1.202, 1.219, 1.207, 1.178, 1.195, 1.088, 1.088, 1.086, 1.088, 1.092, 1.089, 1.087, 1.091, 1.096, 1.061, 1.023, 0.921, 0.925, 0.931, 0.901, 0.935, 0.932, 0.927, 0.926, 0.918, 0.911, 0.902, 0.897, 0.871, 0.861, 0.847, 0.796, 0.787, 0.794]
```
_Lines in order: 1=Temurin 25 warm, 2=Temurin 25 cold._
_Additional multi-backend longitudinal points (plotted on the interactive SVG trend chart): GraalVM 25 warm `1.34x` (`log10 +0.126`, 35/39 benchmarks @ `wave-38`); GraalVM 25 cold `7.37x` (`log10 +0.868`, 39/39 benchmarks @ `wave-38`); CoreCLR 10 warm `1.12x` (`log10 +0.050`, 39/39 benchmarks @ `wave-38`); CoreCLR 10 cold `1.74x` (`log10 +0.240`, 39/39 benchmarks @ `wave-38`); LLVM Phase B warm `0.06x` (`log10 -1.257`, 35/39 benchmarks @ `wave-38`); LLVM Phase B cold `0.19x` (`log10 -0.730`, 39/39 benchmarks @ `wave-38`); Wasmtime 47 warm `0.46x` (`log10 -0.334`, 39/39 benchmarks @ `wave-38`); Wasmtime 47 cold `0.38x` (`log10 -0.421`, 39/39 benchmarks @ `wave-38`)._

## 1b · NoFib speed geomeans (`fast` / `norm` / `slow`)

_NoFib geomean per input-size speed on the latest snapshot. `last: <val> (<wave>)` falls back to the latest non-null historical value when the newest snapshot has not ingested that speed yet (e.g. `slow` still awaiting its campaign). `fast` is the canonical longitudinal slot._

| Runtime | Speed | Geomean | Source |
| --- | --- | --- | --- |
| Temurin | `fast` | 5.71x | `2026-11-24-post-wave38-darwin4` (current) |
| Temurin | `norm` | 7.23x | `2026-11-24-post-wave38-darwin4` (current) |
| Temurin | `slow` | 7.22x | `2026-11-24-post-wave38-darwin4` (current) |
| GraalVM | `fast` | 7.78x | `2026-11-24-post-wave38-darwin4` (current) |
| GraalVM | `norm` | n/a | — (never run) |
| GraalVM | `slow` | n/a | — (never run) |


<details>
<summary><strong>Per-wave optimizations</strong> (50 waves)</summary>

## Per-wave optimizations

_High-level compiler & RTS optimizations per wave, with that wave's ingested warm/cold/NoFib geomeans._

| Wave | Commit | Warm geomean | Cold geomean | NoFib geomean | NoFib norm | NoFib slow | Optimizations |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `baseline` | `d860ad7db` | 67.9x | 40.1x | 12.7x | n/a | n/a | Initial full-backend JVM baseline before optimization waves (boxing closures, reflective/table dispatch, `BigInteger` conversions, G1GC 12B headers). |
| `wave-2` | `000ccf3c7` | 56.8x | 26.8x | n/a | n/a | n/a | Wave 1 + Wave 2 — direct tail-call loops, basic constructor/thunk fast paths, initial RTS dispatch cleanup. |
| `wave-3` | `a8f18c6ca` | 48.3x | 37.4x | 13.1x | n/a | n/a | `-XX:-DontCompileHugeMethods` C2 cliff fix, initial primop & RTS dispatch specialization, first NoFib baseline (`111/118`). |
| `wave-4` | `7d2f20860` | 50.3x | 33.2x | 14.3x | n/a | n/a | Direct intra-module calls, `BigNat` fast paths, `ByteArray` bulk copy/compare intrinsics, `MVar`/`Scheduler` contention reduction (`112/118` NoFib). |
| `wave-5` | `9ab3a14d0` | 51.0x | 35.4x | 13.7x | n/a | n/a | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-5b` | `9ab3a14d0` | 24.7x | 19.2x | 7.56x | n/a | n/a | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-6` | `a92d4580f` | 24.7x | 20.0x | 7.15x | n/a | n/a | Flat-capture `Thunk` factories, `BigNat`/`Show` fast paths, FFI & `STM` contention improvements on silent host `darwin-3`. |
| `wave-7` | `54a43b33a` | 18.6x | 17.7x | 5.84x | n/a | n/a | Boot-archive refresh, specialized `Con1`/`Con2` constructors, `STM`/`MVar` wakeup fast paths, `ByteArray`/`Addr` bulk primitives. |
| `wave-8` | `123316378` | 16.5x | 18.0x | 5.83x | n/a | n/a | O(1) `ThrowToWaitIndex`, unboxed `Integer` (`IS`/`NS`) fast paths, proven-WHNF skip analysis, FFI `DowncallPlan` caching. |
| `wave-9` | `b096ae270` | 17.5x | 19.8x | 8.71x | n/a | n/a | Pure-limb `BigNat` arithmetic, `List`/`ThreadId` intrinsics, inline join/case regions, `PAP`/stack drain fast paths, packaged `fastRuntime` default. |
| `wave-10` | `fd8a256c0` | 12.5x | 14.6x | 7.03x | n/a | n/a | Capability owner-inbox ingress, 511-rep canonical `PAP`/`Apply`, Knuth-D `BigNat` division & 10¹⁹ `Show`, hoisted `PAP`/`Addr` scalarization, single-downcall FFI, inline `MVar`. |
| `wave-11` | `33d78098a` | 11.7x | 15.2x | 6.81x | n/a | n/a | Scalar `b<N>$direct` entrypoints, `tableswitch`/`lookupswitch` `case`, single-cast `readFields`, `Base` `Int` intrinsics, zero-box `BigNatOps` + Stein binary GCD + D&C `show`, FFM `critical(false)` + arity 0..6 unboxed downcalls, flat-slice `ContinuationCapture`, flat 1-2 capture `Pap`/`Apply`, JDK 25 `-XX:+UseCompactObjectHeaders`. |
| `wave-12` | `549703040` | 15.0x | 11.9x | 6.81x | n/a | n/a | JDK 25 GC/JIT matrix (`ParallelGC NewRatio=1`, `ZGC`, GraalVM 25 PEA), FFM `critical(true)` zero-pin heap `ByteArray` downcalls, basic-block allocation-charge coalescing & nursery buffering, hoisted local `fuel` + cold `reserveFailed` outlining + multi-join state machines + cross-module `Info` direct entries, 16-24B slim `Con` + `CHARLIKE`/`INTLIKE` tables, Montgomery `BigNat` `powMod`, thin native C launcher bypassing `Reexec`. |
| `wave-13` | `609f39083` | 16.1x | 18.1x | 5.91x | n/a | n/a | `RtsSwitchPoints` whole-world speculation, `ADR 0022` D2a lock-free unpinned `ByteArray` (striped-epoch + exact-width `MemorySegment` lanes), `ADR 0012` §1a/§3a `Loader` `BootstrapMethods` sandboxing + `invokedynamic` `ApplyBootstrap` PIC with bound `$direct` handles + 16-24B slim `Addr` & 2-lane `(owner, offset)` `Addr#` ABI, zero-alloc `Apply` saturation. |
| `wave-14` | `7c77cb7b6` | 15.6x | 18.1x | 6.16x | n/a | n/a | `ADR 0013` 24-32B sealed flat-capture `Thunk` + single-word multiplexed `stateOrPayload` `VarHandle` CAS + `SP_SINGLE_CAPABILITY`, `GOAL-0023` `Capability`-local 256-slot scratch registers + unmounted `Fiber` parked handoff slots, `SP_NO_PROMPTS` shadow-slot lazy frame materialization + `$pure` unboxed leaf workers. |
| `wave-15` | `87abb8f82` | 13.9x | 16.2x | 5.62x | n/a | n/a | Runtime `defineHiddenClass` `Pap`/dictionary specialization (`PapSpecializer`), Ennals–Peyton Jones optimistic evaluation (`SpeculationProfiler`), CoW O(1) prompt-segmented one-shot stacks, lazy cold-shard loading + JDK 25 Project Leyden `-XX:AOTCache` + Valhalla `value class` carrier probe + GraalVM Truffle Bytecode-DSL guest engine prototype. |
| `wave-16` | `0d51961b0` | 12.4x | 15.9x | 6.94x | n/a | n/a | Compiler+RTS SHA-stamped `boot-archive.jar` refresh, `Con.boxInt` C2 escape-analysis restoration, `ADR 0005` Mach-O/ELF binary-verified `critical(false)` leaf FFI + `FfiDowncallBootstrap`, `PapSpecializer` `BSM_CLASS_DATA` `$direct` dispatch + `CombinatorSpecializer` step-cloning, `ADR 0022` D2b zero-fence `ByteArray` + 2-object lazy `Pin` + SWAR `elemIndex`, inline `IS` `BigNat`/`Ratio` intrinsics, depth-bounded `$pureRec` recursive workers + 64-bit ALU/bitops, 16-stripe O(1) intrusive `Weak` registry. |
| `wave-17` | `9688bc068` | 12.4x | 16.6x | 6.90x | n/a | n/a | `ADR 0001`/`0010`/`0012` §1c `jstg-2.3` scalar optimization facts + cross-JAR `invokedynamic` `ImportBootstrap` `$direct` `ConstantCallSite` dispatch & WHNF `Enter` elision, intra-function `RegionEscapeLowering` constructor virtualization, multi-function `SccSupermethodLowering` `tableswitch` loops, range-unwind `CatchFrame` skipping + lock-free uncontended `MVar` CAS + pooled inline-scan `StmTxn`. |
| `wave-18` | `2c62191ce` | 12.7x | 16.1x | 7.21x | n/a | n/a | Owner-preserving `MemchrIntrinsic` (`MallocOps.memchrOffset`, zero pinning/FFI) + selective frontend `--frontend-cotune` (`-fdicts-strict -fspec-constr -flate-dmd-anal`), `native-hs` fast-path parity (`ApplyBootstrap`/`ImportBootstrap`, `$direct`, `$pure`, Tier-1 `OptimisticEval`) + `ghcd` `.jstg`->`.jar` cache + Stage-2 `--worker`, opt-in GraalVM Truffle PE `eff/*` tier & Valhalla `ValueMultiReturn`. |
| `wave-19` | `5cac04ee3` | 11.2x | 15.1x | 5.35x | n/a | n/a | Native JVM `double`/`float` register lanes (`dload`/`fload`) + `$pure` FP admission + `NativeMath` `critical(false)` + Hacker's Delight magic-multiply constant `div`/`mod`, fused `unpackCString#`/`unpackCStringUtf8#` intrinsics + ASCII `Char` tables + zero-alloc `MutVar.modify2` + 64KB buffered-FD stdout, zero-byte inline `Con.tag` in 4B slack + single-acquire `Thunk` WHNF peek, `SP_SINGLE_FIBER_UNBOUNDED` fuel/alloc elision + `<325B` `$direct` outlining + `Dispatcher` `pollFlags`, default Leyden `-XX:AOTCache`. |
| `wave-20` | `be1ad9bd2` | 11.2x | 15.7x | 5.33x | n/a | n/a | Zero-volatile `ByteArray` `long[] words` scalar fast path + `BigNatOps` direct limbs & Toom-3, `invokedynamic` `FfiDowncallBootstrap` + inline `checkPostCall` + small `memcmp`/`memcpy` intrinsics, lock-free single-carrier `Thunk.publish` + guarded `quot`/`rem` `OptimisticEval`, `ISSpec` bitwise/mod & ASCII `show` consumer fusion, unpoisoned `$pure`/`$pureRec` 64-bit/narrow/carry/quot ops, hoisted `NativeSegment` loop validation, cached `ALLOW_USER_FFI` + `Info.isUnwindSpecial` + `Pap` chain coalescing. |
| `wave-21` | `dc6dde888` | 11.1x | 12.2x | 6.41x | n/a | n/a | Flat `Con.W1R3`/`W1R4`/`W3`/`W4` shapes + zero-reclone `ConN` + escape-aware `boxCharW1`/`boxIntW1` + depth-1 `allowInlineCase`, SHA-256 content-addressed macOS AMFI native-asset cache + prefix-filtered `Main.readJar`, single-waiter `MVar` handoff + epoch-cached `listThreads#` + prefix `StmTxn.reset` + direct `byte[]` `VarHandle` atomics, pooled upcall `Fiber` + un-vararged FFI adapters + frozen `HsArray` plain loads, loop-invariant `$pureRec` ref specialization + binary-call guard amortization + `ComprehensionSumLowering`. |
| `wave-25` | `7c507cce2` | 11.1x | 12.2x | 6.11x | n/a | n/a | Default `-O1`/`-O2` frontend co-tuning + `-funbox-small-strict-fields` (including `boot-archive` re-export) + wide flat sealed `Con` shapes (`W3R1`, `R5..R8`) + peephole-clean `double`/`float` constructor lanes. |
| `wave-26b` | `cdc3f83b8` | 11.2x | 12.2x | 6.06x | n/a | n/a | Allocation-free 1-2 limb `BigNat` `div`/`mod`/`quot`/`rem` + `Rational` (`:%`), `<200B` `ColdArmOutlining` curing the GraalVM huge-method compile cliff, and NoFib `--warmup-forks`. |
| `wave-27` | `d1c8060ee` | 11.1x | 12.2x | 6.47x | n/a | n/a | Pure `Con`/`Pap` `<init>` constructors unlocking C2 escape analysis & Graal PEA scalar replacement, basic-block coalesced `Fiber` alloc-limit charges, compact 8B object headers + Generational ZGC. |
| `wave-22a` | `970f60387` | 11.1x | 12.4x | 6.17x | n/a | n/a | Step-0 harvest: JSTG `2.3-draft` `OptFacts` emission in `Export.hs` + `boot-archive` re-export with `--frontend-cotune`, promoted `boundedDirectTail` (`ISO-02a`) + `singleEntryThunk` & `selectorThunk` (`ISO-03`) + Leyden `BigNat` warmup, after the `Wave 22C` pre-benchmark trap fixes (`ISO-04..10`). |
| `wave-21b` | `683b59065` | 11.0x | 12.3x | 6.07x | n/a | n/a | Flat `Con.W1R3`/`W1R4`/`W3`/`W4` shapes + zero-reclone `ConN` + escape-aware `boxCharW1`/`boxIntW1` + depth-1 `allowInlineCase`, SHA-256 content-addressed macOS AMFI native-asset cache + prefix-filtered `Main.readJar`, single-waiter `MVar` handoff + epoch-cached `listThreads#` + prefix `StmTxn.reset` + direct `byte[]` `VarHandle` atomics, pooled upcall `Fiber` + un-vararged FFI adapters + frozen `HsArray` plain loads, loop-invariant `$pureRec` ref specialization + binary-call guard amortization + `ComprehensionSumLowering`. |
| `wave-28` | `b0496b4fb` | 11.0x | 12.2x | 6.14x | n/a | n/a | Typed virtual `Closure`/`Pap` `applyW`/`applyR`/`applyWW`/`applyRR` fast-apply entrypoints invoking `$jvmDirect` in registers with C2 bimorphic receiver inline caching across higher-order boundaries. |
| `wave-26a` | `a16101534` | 11.1x | 12.3x | 6.59x | n/a | n/a | L2/L5-safe `Thunk` fast path + flat `Pap` (`ISO-05` with `tableswitch (pap.shapeTag)`) + `Con.TmcR2` Tail-Modulo-Cons (`ISO-06`) + generalized `Double`/nested stream deforestation. |
| `wave-24` | `88b156a7c` | 9.45x | 12.5x | 6.36x | n/a | n/a | Integrated Wave 22B (`$sdirect` + `CafBootstrap`) + Wave 23 (`$unboxed` pure-`<init>` `UnboxedRet` carriers) + Wave 24 (`$jvmDirect` `MAX_JVM_DIRECT_DEPTH=64` structured ADT/lambda-lifted recursion) + runtime `SP_SINGLE_FIBER_UNBOUNDED` activation (`Scheduler.attachTimers` + `quantumSlowPath`). |
| `wave-28d` | `8fdb6b8e7` | 7.72x | 11.5x | 6.34x | n/a | n/a | Wave 28A guardrails + Wave 28B `opt :: MSTG -> MSTG` (`JstgOpt` `Doc -> Doc`, `LambdaLiftPass` `+600` boot workers, `PeepholeLicmPass`) + Wave 28D `StreamFoldFusionPass` + W25 full-backend co-tuning. |
| `wave-29` | `8b0ffcb7d` | 6.09x | 10.6x | 6.70x | n/a | n/a | `PeepholeLicmPass` (`opt :: MSTG -> MSTG`) loop-header `CaseE` hoisting + depth-3 `CaseE` spine 1-iteration loop unswitching (cascading into `LambdaLiftPass`), plus zero-lookup `flatPap`, fused `catch#`/mask/`raiseUser` fast paths, narrow FFI leaf adaptation, and `IS` `div`/`quot` fast paths. |
| `wave-28c` | `74f131e0d` | 3.80x | 8.33x | 6.26x | n/a | n/a | `CountedArrayLoopPass` (`opt :: MSTG -> MSTG`) bulk/SWAR 64-bit word-lane lowering for `ByteArray#` & `Addr#` fill/checksum/copy/compare loops. |
| `wave-30` | `58fb1fc5e` | 3.77x | 8.42x | 6.54x | n/a | n/a | Hadrian `-O2` cross-module unfoldings (`-fexpose-all-unfoldings -fspecialise-aggressively`), `PeepholeLicmPass` `LetE`-spine unswitch + `LambdaLiftPass` local-fn lift, flat `Pap.of*` + `$direct` local lambdas, PIC `Thunk->Pap` unwrap + flat `SingleEntry`, inline `Abi.RETURN` `catch#`/`mask*#`/`keepAlive#`/`atomically#`/`catchRetry#` + `MVar.tryPutDirect`, `$unboxed` `st+1` fix (`real/anna` `114/118`), and W32A `Thunk.forceDirect` + Tier-2 `$w*` `OptimisticEval`. |
| `wave-31` | `a49e12969` | 3.48x | 8.52x | 5.98x | n/a | n/a | Wave 28F `>=32`-limb `BigNatOps` `BigInteger` crossover + base-`10^19` `show-fold` fusion + `$w$spowImpl1` `pow2` intrinsic + `MAX_JVM_DIRECT_DEPTH=256`, plus Wave 31 `1024`-step SIMD strip-mined `$pureRec` loops (`tail-sum:int64` `0.13x`), runtime higher-order `Pap` devirtualization, and `SimdVectorOps`. |
| `wave-32` | `ea58148dc` | 2.75x | 7.97x | 6.23x | n/a | n/a | Wave 28E `CharBuilderSinkPass` (`json-parse-render` `-40.3%`, `1.70s`) + Wave 28G counted `BS.pack` deforestation & `$jvmDirect` `Addr#`/`touch#` (`bytestring-builder-binary` `-62.0%`) + Wave 29F inline `StmTxn`/`TVar`, `WaitEdge` CAS & `MVar` fast paths + Wave 32B..D fault-reverting `OptimisticEval` speculative thunk elision (`thread-enumerate` `-46.0%`, `tail-sum:integer-tail` `0.10x`, 10 cells `<1.0x`). |
| `wave-33` | `ba56bf965` | 2.25x | 8.62x | 6.63x | n/a | n/a | Wave 28F/29G 32-step foreign join tiles (`unsafe-downcall` `-67.6%`, `foreignptr-finalize` `-61.5%`), 2-chunk show tile (`bignum:show` `-33.5%`), & `$jvmDirect` `ThreadId#` + Wave 33A/33B `Thunk.enterForCaseReturn`, wide-loop `$direct` admission (`word-bitops:wrapper` `-83.4%` to `0.85x`), local-thunk `smallFrame`, indy void apply & compact flat-`Pap` PIC (`opaque-pap` `-49.2%`, `fusion` `-48.7%` to `1.05x`, 11 cells `<1.0x`). |
| `wave-33c` | `4d55f4e28` | 2.18x | 8.55x | 6.69x | n/a | n/a | Wave 28G Stage-2C `writeWord8OffAddr#` pack loop & `bytestring-pack-eq-sink` (`bytestring-builder-binary` `-53.4%` to `2.40x`) + Wave 28E/28F Stage-2A/2B strict-suffix `$wspan`, finite-acc `reverse`, `$jvmDirect` `reallyUnsafePtrEquality#`, & `BigNatOps` `DEC_PAIRS` (`bignum:show` `-5.1%` to `9.04x`) + Wave 33C array-free wide updating `Thunk` envs & direct oversaturated `[VOID]` calls (`higher-order-pap:fusion` `-22.2%` to `0.82x`, 12 cells `<1.0x`, Graal warm `2.46x`). |
| `wave-33d` | `4dd2e48c0` | 2.18x | 8.45x | 6.75x | n/a | n/a | Wave 28E Stage-3A/3B `ListOps.appendEvaluated`/`wspanEvaluated` & call-site strict `either-pair-span-strict` (`json-parse-render` `-40.1%` to `2.78x` / `0.897s`, Wave 28E `<1.3s` target met!) + Wave 28G Stage-3C counted `BS.pack` Builder chunk sink (`bytestring-builder-binary` `-9.7%` to `2.17x` Temurin / `1.99x` Graal) + Wave 33D sync-catch range unwind, `ThunkEntry` PIC & 256-deep `$jvmDirect` (`exception:sync` `-4.5%`). |
| `wave-34a` | `dfaf3845d` | 1.92x | 8.43x | 6.64x | n/a | n/a | Wave 28F Stage-3D..3F counted `Integer` loop runner, worker inlining, & bulk show box (`bignum:arith` `-77.8%` to `7.93x`, `show` `-27.6%` to `6.54x`, Wave 28F `<8.0x` target met!) + Wave 33E stream-thunk drain & guarded `OptimisticEval` (`opaque-pap` `-80.3%` to `1.53x`, `bytestring-builder` `1.96x`, `json-parse-render` `2.61x` / `0.842s`) + Wave 34A `$jvmDirect` `(#,#)` multi, inline `let-no-escape` joins, `$w!!`, & sub-270B `BigNatOps` helpers (`carry-overflow` `-79.9%` to `1.75x`, `integer-divmod` `-69.6%` to `3.11x`; Temurin warm `1.92x < 2.0x`! Graal warm `2.12x`!). |
| `wave-34b` | `8bb000a1b` | 1.80x | 8.27x | 6.63x | n/a | n/a | Wave 34B structural-subterm speculative pure-thunk elision in `$jvmDirect` + `sink-base-case-thunk` & `strict-consumed-map` (`rb-tree-map` `-72.2%` to `2.24x` Temurin / `-75.2%` to `1.99x` Graal!) + Wave 34C `remInt#` non-zero `modInt# == 0` sign-adjust tower fold (`thunk-sieve` `-5.9%` to `9.46x`) + Wave 29H 256-deep `Apply` / 640-deep `Thunk` direct budgets, sub-325B sync unwind, `pushContinuation`, & `Capability.dispatchingFiber` (`exception:async` `-8.5%`, `atomic-primops-cas` `-8.2%`, `mvar-pingpong` `-7.4%`; Temurin warm `1.80x`! Graal warm `2.05x` [`18/35 < 2.0x`]!). |
| `wave-34d` | `b42de71ce` | 1.64x | 8.14x | 6.90x | n/a | n/a | Wave 34D bounded co-inductive `remInt#` sieve fusion (`thunk-sieve` `-92.8%` to `0.68x` Temurin / `0.67x` Graal — `1.46x` faster than `ghc -O2`!) + Wave 29I fused `Scheduler.stepCapability` fast path, lock-free `TimerService` deadline lane, & `OwnerActivity` pool + Wave 33F/33G inline uncontended `MVar` fast paths, 1-level `mask` wrapper inlining, & nested-`LetE` inner `Pap` elision (`atomic-primops-cas` `-32.6%` to `3.73x`, `mvar-pingpong` `-20.2%` to `7.08x`, `exception:cancel-O0` `-9.7%` to `13.89x`, `exception:sync` `-7.2%` to `14.36x`, `thread-ring` `3.95x < 4.0x`, `integer-divmod` `-8.3%` to `2.67x`; Temurin warm `1.64x` [`18/35 < 2.0x`, `12/35 < 1.0x`]! Graal warm `1.85x < 2.0x` [`19/35 < 2.0x`, `12/35 < 1.0x`]!). |
| `wave-34k` | `2911fc85b` | 1.39x | 7.99x | 7.03x | n/a | n/a | 16-wave mega-batch — Wave 34E..34K (interleaved spine amortization, `integerMod 2^k` ring homomorphism, evaluated-spine `eqString`/`reverse`/`$wunsafeTake`, `$pureRec` compact refill outlining + `SingleFiberUnbounded` fuel elision, demand-driven `DONE`-fiber semantic `ThreadCensus` reclamation + `elemThreadId` `Thunk` head unwrap) + Wave 29J..29M (zero-flush pure upcalls, unboxed FFM upcalls + IO-arity `tryDirectUpcall` + stack-retaining `PooledUpcall`, special-stack pool + guarded `clearResultBank`, zero-alloc upcall session + inline `Stop` pop) + Wave 33H..33N (MVar/STM single-cap fast paths & bailouts, zero-View `IntegerFastOps` + O(1) `2^64` div/mod, O(1) `ApplyBootstrap` nibble `shapeTag`, zero-explosion 64-bit same-length `BigNat` divmod): `thread-enumerate` `-84.9%` to `0.65x`, `fib` `-62.1%` to `0.48x`, `ffi:callback` `-43.4%` to `2.65x`, `tak` `-39.0%` to `1.42x`, `higher-order-pap:fusion` `-33.6%` to `1.05x`, `rb-tree-map` `-27.6%` to `1.72x`, `bignum:arith` `-23.7%` to `6.30x`, `integer-divmod` `-21.3%` to `2.10x`, `mvar-pingpong` `-13.1%` to `6.16x`, `bignum:show` `-12.8%` to `6.24x`; Temurin warm `1.39x` (`-15.2%`, `14/35 < 1.0x`, `21/35 < 2.0x`), cold `7.99x` (`< 8.0x`!); Graal warm `1.65x` (`-11.2%`, `14/35 < 1.0x`, `20/35 < 2.0x`), cold `8.25x`; NoFib `114/118` byte-identical on both JVMs! |
| `wave-29s` | `2430a9285` | 1.32x | 7.88x | 7.13x | n/a | n/a | 5-wave FFI + concurrency batch — Wave 29N/29O (`MallocOps` precomputed `libcHeapAllocator`, zero-alloc `rawAddrPrimMh` + live `NativeSegment`-backed `Addr` admission, 64-stripe `PooledUpcall`/`DeviceErrno` caches, unrolled `Fiber.clearChunk8`) + Wave 29R (`ByteArray` local `unpinnedAtBirth` fast gates) + Wave 29P v2 (guarded `Scheduler.trace.add`, lock-free single-cap prologue, zero-RMW `Fiber.markInboxPending`, compact `noteSpecialPushSlow`) + Wave 29S v2 (192 B outlined `runFastDispatch` + fused single-lock BLOCK/YIELD + `Fiber.isRootFiber` + O(1) `pendingMigrationCount` + direct same-cap `MVar` wake bypass): `ffi:callback` `-31.5%` to `1.81x` (`< 2.0x`!), `stm-contended-bank` `-25.7%` to `4.53x`, `exception:async` `-23.5%` to `11.88x`, `mvar-pingpong` `-22.2%` to `4.79x`, `thread-ring` `-15.5%` to `3.08x`, `atomic-primops-cas` `-9.0%` to `3.24x`; Temurin warm `1.32x` (`-4.9%`, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `7.88x` (all-time best); Graal warm `1.52x` (`-7.8%`, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `8.16x` (all-time best); NoFib `114/118` byte-identical on both JVMs! |
| `wave-35d` | `ed9cca32b` | 1.31x | 7.43x | 6.53x | n/a | n/a | 9-wave string + exception + concurrency + cold-link batch — Wave 34N/34P (`CharBuilderSinkPass` static `Con` tail/16-char tile, closed prefix-replace lift, zero-scratch `ListOps.charEscapeSinkEvaluated` & 2M-cell streaming `replacePrefixEvaluated` suffix sharing: `json-parse-render` `-76.9%` alloc) + Wave 35A/35A2 (fused `CatchFrame.tryUnwindSyncRaiseAboveZero`, bulk 3-slot `Compiled` pop, tail identity-mask `stackDepthRefs` elision, lock-free single-cap `throwTo`) + Wave 35B v2 (`BigNat` counted-loop cache/VH conv/small div, `-N4`-safe `MVar`/`STM` fast paths & direct `postWake`) + Wave 29Z (zero-`MethodHandle` upcall & `ForeignPtr` touch fast paths) + Wave 35C/35D (`WiredImage` v2 zero-JSON fast link plan, `boot-digests.bin` v4, split cold boot-preloaded vs warm RTS-only Leyden `-XX:AOTCache` profiles): `exception:async` `-27.4%` to `8.63x` (`< 10x`!), `json-parse-render` `-17.5%` to `2.19x` (`705.5ms` Temurin / `2.18x` Graal), `mvar-pingpong` `-13.8%` to `4.13x`, `stm-contended-bank` `-10.2%` to `4.07x`, `exception:cancel-O0` `-9.8%` to `12.15x`, `thread-ring` `-6.8%` to `2.87x`, `ffi:callback` `-5.5%` to `1.71x`, `ffi:safe-downcall` `0.26x`; Temurin warm `1.31x` (all-time best, `14/35 < 1.0x`, `21/35 < 2.0x`), cold `7.43x` (`-5.7%`, all-time best); Graal warm `1.40x` (`-7.8%`, all-time best, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `7.86x` (`-3.6%`, first `< 8.0x`!); NoFib `114/118` byte-identical on both JVMs (`6.53x` Temurin / `8.48x` Graal)! |
| `wave-35h` | `911832636` | 1.28x | 7.25x | 6.05x | n/a | n/a | Waves 29X/29Y/29Z + 34Q-Fix/34R/34S + `JarMain` single-scan + LLVM Phase B multi-backend ingest — zero-alloc single-segment `StackClone`, `syncCatch` pre-pass hint, uncontended `MVar` park & parentless `STM` commit, single-cap `Scheduler.tryDirectWakeLocked` & inline `TimerService.cancel`, `KnownHofSpecializePass` (with capture-avoiding `hof_inl_` alpha-renaming & self-rec tracking), `BigNat` `W34S`/`W35F` arith/show/divmod fast paths, `CountedArrayLoopPass` `AffineMod` sign-shift restoration, plus 8-kernel & 12-NoFib LLVM Phase B Post-TNTC GOT (`0.42x` / `0.50x` geomean): Temurin warm `1.28x` (all-time best, `53.0x` gain from `67.9x` baseline!), cold `7.25x` (all-time best!); Graal warm `1.44x`, cold `7.67x` (all-time best!); NoFib `114/118` byte-identical on both JVMs! |
| `wave-35i` | `d6b7906cf` | 1.27x | 7.03x | 5.98x | n/a | n/a | Waves 33D + 34T (v1–v3) + 34U-V2 (`BigNatOps`) — demand-driven cold fast-link & content-addressed `~/.cache` native-asset vnode reuse, fuse-first `ResultWrappedTmcPass` ordering after `StreamFoldFusionPass` with geometric `8/32/256` `Con.TmcSlab` & zero-alloc `0/1`-element `Con.R2` fast path, and `BigNatOps` `divmod`/`mod`/`pow2` fast paths (`higher-order-pap:fusion` `-14.8%` to `1.16x`, `bignum:show` `-11.5%` to `5.93x`, `bignum:arith` `-5.2%` to `6.49x`, `json-parse-render` `-5.2%` to `2.03x`, `integer-divmod` `-4.8%` to `2.09x`): Temurin warm `1.27x` (`1.2721x`, all-time best, `53.4x` gain from `67.9x` baseline!), cold `7.03x` (`-3.0%`, all-time best!); Graal warm `1.50x` (`23/35 < 2.0x`!), cold `7.64x` (all-time best!); NoFib `114/118` byte-identical on both JVMs! |
| `wave-36` | `376457441` | 1.25x | 6.25x | 5.86x | 7.40x | 7.20x | Post-Wave 36 + W29AG (Radix PointerCellTable + W34AD/AE + Unwind) |
| `wave-37` | `23258282e` | 1.28x | 6.12x | 5.47x | 7.14x | 7.20x (last: `wave-36`) | Post-Wave 37 / Batch 8 (W34AF..AH + W29AI/AK: CSD Lazy-Import Cache + Stein/Lehmer GCD + Zero-Field Unwind + Single-Cap MVar, darwin-4) |
| `wave-38` | `6f008b5b8` | 1.27x | 6.22x | 5.71x | 7.23x | 7.22x | Post-Wave 38 / Batch 9 (W33G Cold Link + W34AM..AP BigNat/Show + W29AR..AV STM/Unwind + W29AU Lazy Catch Pap Elision, darwin-4) |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13, wave-14, wave-15, wave-16, wave-17, wave-18, wave-19, wave-20, wave-21, wave-25, wave-26b, wave-27, wave-22a, wave-21b, wave-28, wave-26a, wave-24, wave-28d, wave-29, wave-28c, wave-30, wave-31, wave-32, wave-33, wave-33c, wave-33d, wave-34a, wave-34b, wave-34d, wave-34k, wave-29s, wave-35d, wave-35h, wave-35i, wave-36, wave-37, wave-38._

</details>


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 1.27x (53.29x ratio improvement, log10 Δ -1.727). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-24-post-wave38-darwin4` @ `6f008b5b8`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
exception-catch-unwind:sync        ||------------------●----------○-------------------------|    60.9x →    13.8x (ratio gain 4.41x, JVM time 8.10x)
exception-catch-unwind:cancel-O0   ||-----------------●---------------------------○---------|     604x →    11.5x (ratio gain 52.61x, JVM time 54.57x)
exception-catch-unwind:async       ||---------------●--------------------------○------------|     399x →    8.83x (ratio gain 45.13x, JVM time 41.20x)
bignum-arith-show:show             ||---------------●-------------------○-------------------|     145x →    8.78x (ratio gain 16.49x, JVM time 30.42x)
bignum-arith-show:arith            ||-------------●------------------------------○----------|     526x →    6.92x (ratio gain 75.96x, JVM time 55.41x)
mvar-pingpong:default              ||---------●---------------------------------------------|      n/a →    4.19x (ratio gain n/a, JVM time n/a)
stm-contended-bank:default         ||---------●-------------------○-------------------------|    63.6x →    3.99x (ratio gain 15.95x, JVM time 10.71x)
atomic-primops-cas:default         ||-------●---------------○-------------------------------|    29.4x →    3.23x (ratio gain 9.09x, JVM time 9.67x)
thread-ring:default                ||-------●-----------------------------------------------|      n/a →    2.91x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:foreignptr-finalize ||------●------------------------------------○-----------|     413x →    2.79x (ratio gain 148.17x, JVM time 88.11x)
ffi-downcall-upcall:unsafe-downcall ||-----●------------------------------------○------------|     373x →    2.25x (ratio gain 166.20x, JVM time 177.34x)
integer-divmod:default             ||-----●-------------------------○-----------------------|    79.9x →    2.23x (ratio gain 35.90x, JVM time 38.67x)
bytestring-builder-binary:default  ||----●------------------------○-------------------------|    61.4x →    2.00x (ratio gain 30.69x, JVM time 36.95x)
json-parse-render:default          ||----●---------------------○----------------------------|    41.2x →    1.98x (ratio gain 20.81x, JVM time 24.23x)
carry-overflow:default             ||---●-----------------------○---------------------------|    48.0x →    1.79x (ratio gain 26.76x, JVM time 52.83x)
rb-tree-map:default                ||---●-----------------○---------------------------------|    20.0x →    1.73x (ratio gain 11.57x, JVM time 18.97x)
tak:default                        ||---●-------------------------○-------------------------|    60.7x →    1.62x (ratio gain 37.36x, JVM time 19.93x)
ffi-downcall-upcall:callback       ||--●---------------○------------------------------------|    13.0x →    1.59x (ratio gain 8.18x, JVM time 9.34x)
higher-order-pap:opaque-pap        ||--●----------------------------○-----------------------|    79.3x →    1.46x (ratio gain 54.31x, JVM time 45.46x)
higher-order-pap:fusion            ||-●------------------------○----------------------------|    41.2x →    1.34x (ratio gain 30.85x, JVM time 17.06x)
nqueens:default                    ||●---------------------○--------------------------------|    22.8x →    1.18x (ratio gain 19.30x, JVM time 28.08x)
thunk-sieve:default                |●------------------------------○------------------------|    70.5x →    0.69x (ratio gain 101.95x, JVM time 65.13x)
thread-enumerate:default           |●------------------------------------------------○------|     862x →    0.61x (ratio gain 1420.65x, JVM time 512.35x)
bytearray-compare-copy:last-diff   |●--------------------------○----------------------------|    40.1x →    0.54x (ratio gain 74.66x, JVM time 133.62x)
bytearray-compare-copy:eq          |●----------------------------------○--------------------|     123x →    0.53x (ratio gain 233.91x, JVM time 213.53x)
bytearray-compare-copy:first-diff  |●-------------------------○-----------------------------|    34.6x →    0.52x (ratio gain 66.37x, JVM time 181.65x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.52x (ratio gain 17.66x, JVM time 9.76x)
fib:default                        |●----------------------○--------------------------------|    25.3x →    0.48x (ratio gain 52.59x, JVM time 29.28x)
bytearray-compare-copy:copy        |●--------------------------○----------------------------|    43.2x →    0.43x (ratio gain 101.22x, JVM time 142.77x)
word-bitops:wrapper                |●----------------------------○--------------------------|    53.9x →    0.41x (ratio gain 130.53x, JVM time 153.06x)
addr-scan-copy:default             |●--------------------------○----------------------------|    41.1x →    0.28x (ratio gain 148.62x, JVM time 144.32x)
ffi-downcall-upcall:safe-downcall  |●-------------------------------○-----------------------|    85.4x →    0.26x (ratio gain 328.42x, JVM time 115.49x)
tail-sum:int64                     |●------------------------○------------------------------|    29.9x →    0.15x (ratio gain 196.05x, JVM time 227.43x)
word-bitops:direct                 |●--------------------------○----------------------------|    39.3x →    0.13x (ratio gain 303.61x, JVM time 341.92x)
tail-sum:integer-tail              |●------------------------○------------------------------|    33.4x →    0.09x (ratio gain 363.76x, JVM time 595.59x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(Target/Native) warm: baseline vs wave-38"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -2 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [-0.559, 0.510, 0.840, 0.943, -0.369, -0.278, -0.283, -0.269, 0.301, 0.254, -0.288, 0.946, 1.060, 1.140, 0.202, 0.445, -0.585, 0.351, -0.317, 0.126, 0.165, 0.348, 0.297, 0.071, 0.239, 0.601, -0.817, -1.038, 0.211, -0.217, -0.160, -0.888, -0.385]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.39 | 10.56 | 0.61x | 1420.65x | 512.35x | -3.152 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 8.73 | 0.800 | 0.09x | 363.76x | 595.59x | -2.561 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.782 | 0.203 | 0.26x | 328.42x | 115.49x | -2.516 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.87 | 2.31 | 0.13x | 303.61x | 341.92x | -2.482 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 21.90 | 11.55 | 0.53x | 233.91x | 213.53x | -2.369 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.61 | 0.550 | 0.15x | 196.05x | 227.43x | -2.292 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.061 | 0.138 | 2.25x | 166.20x | 177.34x | -2.221 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 14.82 | 4.10 | 0.28x | 148.62x | 144.32x | -2.172 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.062 | 0.172 | 2.79x | 148.17x | 88.11x | -2.171 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 29.92 | 12.35 | 0.41x | 130.53x | 153.06x | -2.116 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.55 | 1.11 | 0.69x | 101.95x | 65.13x | -2.008 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 21.87 | 9.35 | 0.43x | 101.22x | 142.77x | -2.005 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.009 | 0.065 | 6.92x | 75.96x | 55.41x | -1.881 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 21.91 | 11.78 | 0.54x | 74.66x | 133.62x | -1.873 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 21.79 | 11.36 | 0.52x | 66.37x | 181.65x | -1.822 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.411 | 0.600 | 1.46x | 54.31x | 45.46x | -1.735 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.42 | 16.24 | 11.5x | 52.61x | 54.57x | -1.721 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.25 | 0.602 | 0.48x | 52.59x | 29.28x | -1.721 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.750 | 6.63 | 8.83x | 45.13x | 41.20x | -1.654 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.140 | 0.229 | 1.62x | 37.36x | 19.93x | -1.572 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.58 | 3.51 | 2.23x | 35.90x | 38.67x | -1.555 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.447 | 0.616 | 1.34x | 30.85x | 17.06x | -1.489 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.70 | 15.44 | 2.00x | 30.69x | 36.95x | -1.487 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.28 | 18.43 | 1.79x | 26.76x | 52.83x | -1.428 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 322.8 | 639.2 | 1.98x | 20.81x | 24.23x | -1.318 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 7.51 | 8.85 | 1.18x | 19.30x | 28.08x | -1.286 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.47 | 2.82 | 0.52x | 17.66x | 9.76x | -1.247 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.022 | 0.193 | 8.78x | 16.49x | 30.42x | -1.217 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.567 | 2.26 | 3.99x | 15.95x | 10.71x | -1.203 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.33 | 5.77 | 1.73x | 11.57x | 18.97x | -1.063 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.855 | 2.77 | 3.23x | 9.09x | 9.67x | -0.959 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.72 | 2.74 | 1.59x | 8.18x | 9.34x | -0.913 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.64 | 77.77 | 13.8x | 4.41x | 8.10x | -0.645 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.922 | 3.87 | 4.19x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.94 | 8.54 | 2.91x | n/a | n/a | n/a |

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
| `wave-29` | 114/118 | 6.70x | 4.36x | 6.95x | 9.32x | 5.54x | 6.97x | 7.55x | 6.64x |
| `wave-28c` | 114/118 | 6.26x | 4.09x | 6.44x | 8.94x | 5.13x | 6.50x | 6.87x | 6.26x |
| `wave-30` | 114/118 | 6.54x | 4.33x | 6.77x | 8.88x | 5.46x | 6.85x | 7.13x | 6.42x |
| `wave-31` | 114/118 | 5.98x | 3.84x | 6.27x | 8.35x | 4.86x | 6.26x | 6.69x | 5.92x |
| `wave-32` | 114/118 | 6.23x | 3.98x | 6.36x | 8.62x | 4.87x | 6.59x | 6.91x | 6.18x |
| `wave-33` | 114/118 | 6.63x | 4.40x | 7.02x | 8.95x | 5.23x | 7.10x | 7.47x | 6.37x |
| `wave-33c` | 114/118 | 6.69x | 4.48x | 7.08x | 9.06x | 5.21x | 7.16x | 7.42x | 6.49x |
| `wave-33d` | 114/118 | 6.75x | 4.41x | 7.08x | 9.19x | 5.27x | 7.13x | 7.41x | 6.69x |
| `wave-34a` | 114/118 | 6.64x | 4.23x | 6.97x | 9.63x | 5.03x | 7.03x | 7.17x | 6.70x |
| `wave-34b` | 114/118 | 6.63x | 4.24x | 6.88x | 9.58x | 5.06x | 6.99x | 7.26x | 6.70x |
| `wave-34d` | 114/118 | 6.90x | 4.36x | 7.21x | 10.2x | 5.21x | 7.23x | 8.24x | 6.93x |
| `wave-34k` | 114/118 | 7.03x | 4.49x | 7.34x | 10.3x | 5.63x | 7.22x | 7.52x | 7.29x |
| `wave-29s` | 114/118 | 7.13x | 4.76x | 7.50x | 9.84x | 5.51x | 7.53x | 7.84x | 7.12x |
| `wave-35d` | 114/118 | 6.53x | 4.15x | 6.67x | 9.31x | 5.14x | 6.97x | 7.09x | 6.35x |
| `wave-35h` | 114/118 | 6.05x | 3.89x | 6.27x | 8.35x | 4.66x | 6.50x | 6.81x | 5.86x |
| `wave-35i` | 114/118 | 5.98x | 3.94x | 6.20x | 8.33x | 4.61x | 6.39x | 6.86x | 5.81x |
| `wave-36` | 114/118 | 5.86x | 3.39x | 6.27x | 8.58x | 4.35x | 6.26x | 5.38x | 6.08x |
| `wave-37` | 114/118 | 5.47x | 3.40x | 5.73x | 7.93x | 4.15x | 5.89x | 4.78x | 5.59x |
| `wave-38` | 114/118 | 5.71x | 3.51x | 6.10x | 8.10x | 4.36x | 6.26x | 5.30x | 5.57x |


## 4b · NoFib speed stratification (`fast` / `norm` / `slow`)

_Temurin and GraalVM NoFib geomeans stratified by input-size speed. `fast` is the canonical longitudinal slot; `norm` / `slow` grow input sizes to cancel cold-start effects (marginal `ΔJVM/ΔNat`) and expose superlinear RTS/GC scaling. Speeds missing on the latest snapshot show the latest earlier value (`last:`) or an explicit never-run note._

### Speed-stratified summary (latest snapshot: `2026-11-24-post-wave38-darwin4`)

| Speed | Runtime | Passed / Total | Geomean | log10 | p10 / p50 / p90 | imaginary | real | shootout | spectral |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `fast` | Temurin | 114/118 | 5.71x | 0.757 | 3.51x / 6.10x / 8.10x | 4.36x | 5.57x | 5.30x | 6.26x |
| `fast` | GraalVM | 114/118 | 7.78x | 0.891 | 4.10x / 8.33x / 12.8x | 5.40x | 7.34x | 6.15x | 9.07x |
| `norm` | Temurin | 111/118 | 7.23x | 0.859 | 2.72x / 8.39x / 12.3x | 4.10x | 7.10x | 5.93x | 8.57x |
| `norm` | GraalVM | — | — (never run) | — | — | — | — | — | — |
| `slow` | Temurin | 106/118 | 7.22x | 0.858 | 2.36x / 8.45x / 14.4x | 3.27x | 7.35x | 6.77x | 8.79x |
| `slow` | GraalVM | — | — (never run) | — | — | — | — | — | — |

### Longitudinal speed-stratified history

| Snapshot | Commit | fast Geomean | norm Geomean | slow Geomean | Graal fast | Graal norm | Graal slow |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | `d860ad7db` | 12.7x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-10-post-wave2` | `000ccf3c7` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-11-10-post-wave3` | `a8f18c6ca` | 13.1x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-11-post-wave4` | `7d2f20860` | 14.3x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-11-post-wave5` | `9ab3a14d0` | 13.7x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-12-post-wave5-darwin3` | `9ab3a14d0` | 7.56x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-12-post-wave6-darwin3` | `a92d4580f` | 7.15x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-12-post-wave7-darwin3` | `54a43b33a` | 5.84x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-12-post-wave8-darwin3` | `123316378` | 5.83x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-12-post-wave9-darwin3` | `b096ae270` | 8.71x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave10-darwin3` | `fd8a256c0` | 7.03x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave11-darwin3` | `33d78098a` | 6.81x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave12-darwin3` | `549703040` | 6.81x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave13-darwin3` | `609f39083` | 5.91x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave14-darwin3` | `7c77cb7b6` | 6.16x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-13-post-wave15-darwin3` | `87abb8f82` | 5.62x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-14-post-wave16-darwin3` | `0d51961b0` | 6.94x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-14-post-wave17-darwin3` | `9688bc068` | 6.90x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-14-post-wave18-darwin3` | `2c62191ce` | 7.21x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-14-post-wave19-darwin3` | `5cac04ee3` | 5.35x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-14-post-wave20-darwin4` | `be1ad9bd2` | 5.33x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-15-post-wave21-darwin3` | `dc6dde888` | 6.41x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-15-post-wave25-darwin3` | `7c507cce2` | 6.11x | n/a | n/a | 7.97x | n/a | n/a |
| `2026-11-15-post-wave26b-darwin3` | `cdc3f83b8` | 6.06x | n/a | n/a | n/a | n/a | n/a |
| `2026-11-15-post-wave27-darwin3` | `d1c8060ee` | 6.47x | n/a | n/a | 8.34x | n/a | n/a |
| `2026-11-15-post-wave22a-darwin3` | `970f60387` | 6.17x | n/a | n/a | 8.11x | n/a | n/a |
| `2026-11-15-post-wave21-5-darwin3` | `683b59065` | 6.07x | n/a | n/a | 8.08x | n/a | n/a |
| `2026-11-15-post-wave28-darwin3` | `b0496b4fb` | 6.14x | n/a | n/a | 8.10x | n/a | n/a |
| `2026-11-15-post-wave26a-darwin4` | `a16101534` | 6.59x | n/a | n/a | 8.55x | n/a | n/a |
| `2026-11-16-post-wave24-darwin3` | `88b156a7c` | 6.36x | n/a | n/a | 8.36x | n/a | n/a |
| `2026-11-17-post-wave28d-darwin3` | `8fdb6b8e7` | 6.34x | n/a | n/a | 8.27x | n/a | n/a |
| `2026-11-17-post-wave29-darwin3` | `8b0ffcb7d` | 6.70x | n/a | n/a | 8.61x | n/a | n/a |
| `2026-11-18-post-wave28c-darwin3` | `74f131e0d` | 6.26x | n/a | n/a | 8.08x | n/a | n/a |
| `2026-11-18-post-wave30-darwin3` | `58fb1fc5e` | 6.54x | n/a | n/a | 8.47x | n/a | n/a |
| `2026-11-18-post-wave31-darwin3` | `a49e12969` | 5.98x | n/a | n/a | 7.68x | n/a | n/a |
| `2026-11-19-post-wave32-darwin3` | `ea58148dc` | 6.23x | n/a | n/a | 8.15x | n/a | n/a |
| `2026-11-19-post-wave33-darwin3` | `ba56bf965` | 6.63x | n/a | n/a | 8.37x | n/a | n/a |
| `2026-11-19-post-wave33c-darwin3` | `4d55f4e28` | 6.69x | n/a | n/a | 8.40x | n/a | n/a |
| `2026-11-19-post-wave33d-darwin3` | `4dd2e48c0` | 6.75x | n/a | n/a | 8.54x | n/a | n/a |
| `2026-11-20-post-wave34a-darwin3` | `dfaf3845d` | 6.64x | n/a | n/a | 8.19x | n/a | n/a |
| `2026-11-20-post-wave34b-darwin3` | `8bb000a1b` | 6.63x | n/a | n/a | 8.22x | n/a | n/a |
| `2026-11-20-post-wave34d-darwin3` | `b42de71ce` | 6.90x | n/a | n/a | 8.62x | n/a | n/a |
| `2026-11-20-post-wave34k-darwin3` | `2911fc85b` | 7.03x | n/a | n/a | 8.58x | n/a | n/a |
| `2026-11-20-post-wave29s-darwin3` | `2430a9285` | 7.13x | n/a | n/a | 9.00x | n/a | n/a |
| `2026-11-22-post-wave35d-darwin4` | `ed9cca32b` | 6.53x | n/a | n/a | 8.48x | n/a | n/a |
| `2026-11-23-post-wave35h-darwin4` | `911832636` | 6.05x | n/a | n/a | 8.03x | n/a | n/a |
| `2026-11-23-post-wave35i-darwin4` | `d6b7906cf` | 5.98x | n/a | n/a | 8.03x | n/a | n/a |
| `2026-11-23-post-wave36-w29ag-darwin3` | `376457441` | 5.86x | 7.40x | 7.20x | 7.87x | n/a | n/a |
| `2026-11-24-post-wave37-darwin4` | `23258282e` | 5.47x | 7.14x | n/a | 7.47x | n/a | n/a |
| `2026-11-24-post-wave38-darwin4` | `6f008b5b8` | 5.71x | 7.23x | 7.22x | 7.78x | n/a | n/a |

### Asymptotic input-size scaling & superlinearity stratification (`fast` → `norm` → `slow`)

_Marginal `ΔJVM/ΔNat` cancels the fixed cold-process startup offset on both sides (pairs with native growth `>= 25ms`); `Amp = (JVM_hi/JVM_lo)/(Nat_hi/Nat_lo)`._

#### Sub-native / sublinear scaling highlights (marginal `ΔJVM/ΔNat <= 2.5x` or `Amp < 0.85x`, top 15)

- `tak`: marginal `0.51x`, Amp `0.24x`
- `rfib`: marginal `0.87x`, Amp `0.37x`
- `gen_regexps`: marginal `1.01x`, Amp `0.33x`
- `wheel-sieve1`: marginal `1.49x`, Amp `0.48x`
- `binary-trees`: marginal `1.63x`, Amp `0.52x`
- `treejoin`: marginal `1.74x`, Amp `0.39x`
- `x2n1`: marginal `2.09x`, Amp `0.68x`
- `kahan`: marginal `2.23x`, Amp `0.75x`
- `mandel2`: marginal `2.25x`, Amp `0.84x`
- `digits-of-e1`: marginal `3.28x`, Amp `0.81x`
- `paraffins`: marginal `3.37x`, Amp `0.55x`
- `hartel/fft`: marginal `3.68x`, Amp `0.67x`
- `fft2`: marginal `3.88x`, Amp `0.72x`

#### Superlinear / high-slope outliers (`Amp >= 1.5x` or top 15 by marginal `ΔJVM/ΔNat`)

- `exact-reals`: Amp `5.97x`, marginal `42.96x`
- `puzzle`: Amp `2.30x`, marginal `36.09x`
- `simple`: Amp `2.01x`, marginal `33.88x`
- `n-body`: Amp `3.10x`, marginal `19.00x`
- `cryptarithm1`: Amp `1.71x`, marginal `18.64x`
- `sphere`: Amp `1.68x`, marginal `18.13x`
- `fluid`: Amp `1.68x`, marginal `18.10x`
- `integrate`: Amp `2.02x`, marginal `17.71x`
- `mkhprog`: Amp `2.23x`, marginal `17.21x`
- `hartel/listcopy`: Amp `2.63x`, marginal `17.13x`
- `bernouilli`: Amp `2.55x`, marginal `16.94x`
- `ansi`: Amp `1.94x`, marginal `16.65x`
- `knights`: Amp `2.32x`, marginal `16.56x`
- `pidigits`: Amp `2.65x`, marginal `16.25x`
- `para`: Amp `1.85x`, marginal `15.74x`
- `hartel/listcompr`: Amp `2.44x`, marginal `15.33x`
- `scs`: Amp `1.65x`, marginal `14.43x`
- `rewrite`: Amp `1.78x`, marginal `14.04x`
- `calendar`: Amp `2.17x`, marginal `13.90x`
- `veritas`: Amp `1.75x`, marginal `13.87x`
- `banner`: Amp `1.74x`, marginal `13.72x`
- `hartel/nucleic2`: Amp `1.59x`, marginal `13.55x`
- `reptile`: Amp `2.61x`, marginal `13.17x`
- `hartel/sched`: Amp `1.92x`, marginal `12.89x`
- `hartel/parstof`: Amp `1.69x`, marginal `12.77x`
- `fish`: Amp `1.99x`, marginal `12.65x`
- `boyer`: Amp `1.81x`, marginal `12.47x`
- `eliza`: Amp `1.73x`, marginal `12.22x`
- `gg`: Amp `1.65x`, marginal `11.84x`
- `mate`: Amp `1.73x`, marginal `11.65x`
- `gcd`: Amp `2.18x`, marginal `11.64x`
- `prolog`: Amp `1.60x`, marginal `11.53x`
- `awards`: Amp `1.68x`, marginal `11.42x`
- `primetest`: Amp `1.99x`, marginal `11.25x`
- `life`: Amp `1.85x`, marginal `10.80x`
- `grep`: Amp `1.83x`, marginal `10.78x`
- `boyer2`: Amp `1.67x`, marginal `10.66x`
- `cryptarithm2`: Amp `1.60x`, marginal `10.28x`
- `primes`: Amp `1.50x`, marginal `10.24x`
- `cse`: Amp `1.85x`, marginal `10.20x`
- `clausify`: Amp `1.76x`, marginal `10.09x`
- `lambda`: Amp `1.68x`, marginal `9.82x`
- `hartel/genfft`: Amp `1.64x`, marginal `9.58x`
- `rsa`: Amp `1.56x`, marginal `8.91x`
- `digits-of-e2`: Amp `1.52x`, marginal `8.37x`

<details>
<summary><strong>All paired multi-speed NoFib benchmarks (114)</strong></summary>

| Benchmark | fast (nat/jvm/ratio) | norm (nat/jvm/ratio) | slow (nat/jvm/ratio) | Nat Scale | JVM Scale | Amp | Marginal ΔJVM/ΔNat |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `exact-reals` | `325ms` / `2097ms` (`6.45x`) | `731ms` / `11328ms` (`15.5x`) | `2659ms` / `102385ms` (`38.5x`) | `8.18x` | `48.83x` | `5.97x` | **`42.96x`** |
| `puzzle` | `381ms` / `4416ms` (`11.6x`) | `993ms` / `26494ms` (`26.7x`) | — | `2.61x` | `6.00x` | `2.30x` | **`36.09x`** |
| `simple` | `335ms` / `4714ms` (`14.1x`) | `1180ms` / `33332ms` (`28.3x`) | — | `3.52x` | `7.07x` | `2.01x` | **`33.88x`** |
| `n-body` | `323ms` / `1799ms` (`5.57x`) | `726ms` / `6729ms` (`9.27x`) | `2468ms` / `42560ms` (`17.2x`) | `7.64x` | `23.65x` | `3.10x` | **`19.00x`** |
| `cryptarithm1` | `472ms` / `4768ms` (`10.1x`) | `829ms` / `10931ms` (`13.2x`) | `3042ms` / `52671ms` (`17.3x`) | `6.45x` | `11.05x` | `1.71x` | **`18.64x`** |
| `sphere` | `345ms` / `3598ms` (`10.4x`) | `952ms` / `15805ms` (`16.6x`) | `4407ms` / `77249ms` (`17.5x`) | `12.77x` | `21.47x` | `1.68x` | **`18.13x`** |
| `fluid` | `329ms` / `3325ms` (`10.1x`) | `720ms` / `11628ms` (`16.1x`) | `2409ms` / `40973ms` (`17.0x`) | `7.32x` | `12.32x` | `1.68x` | **`18.10x`** |
| `integrate` | `330ms` / `2047ms` (`6.20x`) | `729ms` / `9115ms` (`12.5x`) | — | `2.21x` | `4.45x` | `2.02x` | **`17.71x`** |
| `eff/CSD` | `571ms` / `3793ms` (`6.64x`) | `560ms` / `4610ms` (`8.23x`) | `613ms` / `4524ms` (`7.38x`) | `1.07x` | `1.19x` | `1.11x` | **`17.28x`** |
| `mkhprog` | `353ms` / `2588ms` (`7.33x`) | `1073ms` / `14983ms` (`14.0x`) | `4014ms` / `65607ms` (`16.3x`) | `11.36x` | `25.35x` | `2.23x` | **`17.21x`** |
| `hartel/listcopy` | `338ms` / `2045ms` (`6.04x`) | `832ms` / `9422ms` (`11.3x`) | `3035ms` / `48242ms` (`15.9x`) | `8.97x` | `23.59x` | `2.63x` | **`17.13x`** |
| `bernouilli` | `321ms` / `1971ms` (`6.14x`) | `724ms` / `8297ms` (`11.5x`) | `2643ms` / `41317ms` (`15.6x`) | `8.23x` | `20.96x` | `2.55x` | **`16.94x`** |
| `ansi` | `346ms` / `2142ms` (`6.20x`) | `782ms` / `9405ms` (`12.0x`) | — | `2.26x` | `4.39x` | `1.94x` | **`16.65x`** |
| `knights` | `398ms` / `2708ms` (`6.81x`) | `1518ms` / `19159ms` (`12.6x`) | `4950ms` / `78073ms` (`15.8x`) | `12.44x` | `28.83x` | `2.32x` | **`16.56x`** |
| `pidigits` | `328ms` / `1821ms` (`5.55x`) | `754ms` / `8813ms` (`11.7x`) | `2268ms` / `33335ms` (`14.7x`) | `6.91x` | `18.30x` | `2.65x` | **`16.25x`** |
| `para` | `366ms` / `2950ms` (`8.06x`) | `907ms` / `10957ms` (`12.1x`) | `3425ms` / `51088ms` (`14.9x`) | `9.35x` | `17.32x` | `1.85x` | **`15.74x`** |
| `hartel/listcompr` | `337ms` / `1954ms` (`5.79x`) | `774ms` / `8375ms` (`10.8x`) | `2738ms` / `38769ms` (`14.2x`) | `8.12x` | `19.84x` | `2.44x` | **`15.33x`** |
| `scs` | `341ms` / `2782ms` (`8.15x`) | `704ms` / `8372ms` (`11.9x`) | `2206ms` / `29687ms` (`13.5x`) | `6.46x` | `10.67x` | `1.65x` | **`14.43x`** |
| `rewrite` | `321ms` / `2400ms` (`7.47x`) | `794ms` / `8239ms` (`10.4x`) | `2760ms` / `36649ms` (`13.3x`) | `8.60x` | `15.27x` | `1.78x` | **`14.04x`** |
| `calendar` | `337ms` / `2025ms` (`6.00x`) | `827ms` / `8924ms` (`10.8x`) | `2993ms` / `38947ms` (`13.0x`) | `8.87x` | `19.24x` | `2.17x` | **`13.90x`** |
| `veritas` | `338ms` / `2508ms` (`7.43x`) | `733ms` / `9018ms` (`12.3x`) | `2484ms` / `32295ms` (`13.0x`) | `7.36x` | `12.87x` | `1.75x` | **`13.87x`** |
| `banner` | `343ms` / `2168ms` (`6.33x`) | `924ms` / `10148ms` (`11.0x`) | — | `2.70x` | `4.68x` | `1.74x` | **`13.72x`** |
| `anna` | `356ms` / `4438ms` (`12.5x`) | `1102ms` / `16547ms` (`15.0x`) | `4682ms` / `63148ms` (`13.5x`) | `13.16x` | `14.23x` | `1.08x` | **`13.57x`** |
| `hartel/nucleic2` | `342ms` / `2762ms` (`8.08x`) | `731ms` / `8272ms` (`11.3x`) | `2508ms` / `32116ms` (`12.8x`) | `7.33x` | `11.63x` | `1.59x` | **`13.55x`** |
| `reptile` | `338ms` / `1528ms` (`4.53x`) | `674ms` / `6071ms` (`9.01x`) | `2134ms` / `25189ms` (`11.8x`) | `6.32x` | `16.49x` | `2.61x` | **`13.17x`** |
| `hidden` | `343ms` / `3029ms` (`8.84x`) | `1013ms` / `12736ms` (`12.6x`) | `3137ms` / `39780ms` (`12.7x`) | `9.15x` | `13.13x` | `1.43x` | **`13.15x`** |
| `hartel/sched` | `339ms` / `2147ms` (`6.33x`) | `856ms` / `8208ms` (`9.58x`) | `3149ms` / `38345ms` (`12.2x`) | `9.28x` | `17.86x` | `1.92x` | **`12.89x`** |
| `hartel/parstof` | `351ms` / `2508ms` (`7.15x`) | `812ms` / `8334ms` (`10.3x`) | `2945ms` / `35636ms` (`12.1x`) | `8.39x` | `14.21x` | `1.69x` | **`12.77x`** |
| `fish` | `337ms` / `2017ms` (`5.99x`) | `824ms` / `8262ms` (`10.0x`) | `2969ms` / `35311ms` (`11.9x`) | `8.82x` | `17.51x` | `1.99x` | **`12.65x`** |
| `boyer` | `365ms` / `2388ms` (`6.55x`) | `916ms` / `9379ms` (`10.2x`) | `3483ms` / `41284ms` (`11.9x`) | `9.55x` | `17.29x` | `1.81x` | **`12.47x`** |
| `cacheprof` | `339ms` / `2910ms` (`8.58x`) | `804ms` / `9185ms` (`11.4x`) | `3440ms` / `41405ms` (`12.0x`) | `10.14x` | `14.23x` | `1.40x` | **`12.42x`** |
| `eliza` | `346ms` / `2338ms` (`6.76x`) | `904ms` / `9263ms` (`10.2x`) | `3441ms` / `40161ms` (`11.7x`) | `9.95x` | `17.18x` | `1.73x` | **`12.22x`** |
| `fem` | `394ms` / `3192ms` (`8.10x`) | `796ms` / `8606ms` (`10.8x`) | `2906ms` / `33487ms` (`11.5x`) | `7.38x` | `10.49x` | `1.42x` | **`12.06x`** |
| `gg` | `342ms` / `2269ms` (`6.63x`) | `687ms` / `6449ms` (`9.39x`) | `1928ms` / `21040ms` (`10.9x`) | `5.64x` | `9.27x` | `1.65x` | **`11.84x`** |
| `mate` | `314ms` / `1989ms` (`6.34x`) | `1381ms` / `16457ms` (`11.9x`) | `2396ms` / `26239ms` (`11.0x`) | `7.64x` | `13.19x` | `1.73x` | **`11.65x`** |
| `gcd` | `338ms` / `1691ms` (`5.00x`) | `813ms` / `7210ms` (`8.87x`) | `3109ms` / `33932ms` (`10.9x`) | `9.19x` | `20.07x` | `2.18x` | **`11.64x`** |
| `prolog` | `323ms` / `2204ms` (`6.82x`) | `789ms` / `7734ms` (`9.81x`) | `2538ms` / `27744ms` (`10.9x`) | `7.86x` | `12.59x` | `1.60x` | **`11.53x`** |
| `awards` | `357ms` / `2330ms` (`6.53x`) | `998ms` / `9781ms` (`9.80x`) | `3877ms` / `42543ms` (`11.0x`) | `10.87x` | `18.26x` | `1.68x` | **`11.42x`** |
| `dom-lt` | `439ms` / `3979ms` (`9.07x`) | `1174ms` / `12632ms` (`10.8x`) | `4544ms` / `50831ms` (`11.2x`) | `10.36x` | `12.77x` | `1.23x` | **`11.41x`** |
| `primetest` | `320ms` / `1705ms` (`5.33x`) | `798ms` / `6255ms` (`7.84x`) | `2885ms` / `30567ms` (`10.6x`) | `9.02x` | `17.93x` | `1.99x` | **`11.25x`** |
| `parser` | `315ms` / `2256ms` (`7.17x`) | `734ms` / `8411ms` (`11.5x`) | `3503ms` / `36868ms` (`10.5x`) | `11.13x` | `16.34x` | `1.47x` | **`10.85x`** |
| `life` | `313ms` / `1744ms` (`5.57x`) | `1027ms` / `9466ms` (`9.22x`) | `3447ms` / `35572ms` (`10.3x`) | `11.00x` | `20.40x` | `1.85x` | **`10.80x`** |
| `grep` | `340ms` / `1893ms` (`5.57x`) | `863ms` / `7568ms` (`8.77x`) | `3079ms` / `31419ms` (`10.2x`) | `9.06x` | `16.60x` | `1.83x` | **`10.78x`** |
| `boyer2` | `356ms` / `2177ms` (`6.12x`) | `1011ms` / `9096ms` (`9.00x`) | `3922ms` / `40185ms` (`10.2x`) | `11.02x` | `18.45x` | `1.67x` | **`10.66x`** |
| `hartel/ida` | `344ms` / `2523ms` (`7.34x`) | `1114ms` / `10253ms` (`9.20x`) | `4419ms` / `45762ms` (`10.4x`) | `12.86x` | `18.14x` | `1.41x` | **`10.61x`** |
| `expert` | `333ms` / `2541ms` (`7.64x`) | `830ms` / `7731ms` (`9.31x`) | `3037ms` / `31081ms` (`10.2x`) | `9.13x` | `12.23x` | `1.34x` | **`10.55x`** |
| `lcss` | `352ms` / `2412ms` (`6.85x`) | `961ms` / `9959ms` (`10.4x`) | `2089ms` / `20609ms` (`9.87x`) | `5.93x` | `8.54x` | `1.44x` | **`10.48x`** |
| `gamteb` | `353ms` / `2846ms` (`8.06x`) | `1055ms` / `10014ms` (`9.49x`) | `4162ms` / `42433ms` (`10.2x`) | `11.79x` | `14.91x` | `1.26x` | **`10.39x`** |
| `cryptarithm2` | `352ms` / `2176ms` (`6.19x`) | `1024ms` / `9021ms` (`8.81x`) | `4062ms` / `40315ms` (`9.92x`) | `11.55x` | `18.52x` | `1.60x` | **`10.28x`** |
| `primes` | `340ms` / `2201ms` (`6.47x`) | `739ms` / `6920ms` (`9.36x`) | `2452ms` / `23825ms` (`9.72x`) | `7.20x` | `10.82x` | `1.50x` | **`10.24x`** |
| `cse` | `357ms` / `1866ms` (`5.23x`) | `893ms` / `7231ms` (`8.10x`) | `3296ms` / `31839ms` (`9.66x`) | `9.24x` | `17.06x` | `1.85x` | **`10.20x`** |
| `clausify` | `365ms` / `1982ms` (`5.43x`) | `831ms` / `6551ms` (`7.88x`) | `3031ms` / `28885ms` (`9.53x`) | `8.30x` | `14.57x` | `1.76x` | **`10.09x`** |
| `hartel/transform` | `347ms` / `2348ms` (`6.77x`) | `890ms` / `8048ms` (`9.04x`) | `3280ms` / `31314ms` (`9.55x`) | `9.45x` | `13.34x` | `1.41x` | **`9.87x`** |
| `lambda` | `351ms` / `1969ms` (`5.61x`) | `917ms` / `8252ms` (`9.00x`) | `3561ms` / `33510ms` (`9.41x`) | `10.15x` | `17.02x` | `1.68x` | **`9.82x`** |
| `hartel/genfft` | `321ms` / `1823ms` (`5.68x`) | `1042ms` / `9810ms` (`9.41x`) | `5050ms` / `47108ms` (`9.33x`) | `15.73x` | `25.84x` | `1.64x` | **`9.58x`** |
| `constraints` | `482ms` / `3885ms` (`8.06x`) | `1112ms` / `9484ms` (`8.53x`) | `4053ms` / `37558ms` (`9.27x`) | `8.41x` | `9.67x` | `1.15x` | **`9.43x`** |
| `sorting` | `354ms` / `2292ms` (`6.47x`) | `1056ms` / `8847ms` (`8.38x`) | `4273ms` / `37991ms` (`8.89x`) | `12.06x` | `16.57x` | `1.37x` | **`9.11x`** |
| `rsa` | `390ms` / `2173ms` (`5.57x`) | `1452ms` / `12694ms` (`8.75x`) | `6345ms` / `55209ms` (`8.70x`) | `16.26x` | `25.41x` | `1.56x` | **`8.91x`** |
| `hartel/typecheck` | `350ms` / `2043ms` (`5.83x`) | `927ms` / `6736ms` (`7.26x`) | `3483ms` / `28561ms` (`8.20x`) | `9.94x` | `13.98x` | `1.41x` | **`8.46x`** |
| `lift` | `335ms` / `2324ms` (`6.94x`) | `832ms` / `6594ms` (`7.93x`) | `3004ms` / `24766ms` (`8.24x`) | `8.96x` | `10.66x` | `1.19x` | **`8.41x`** |
| `digits-of-e2` | `337ms` / `1751ms` (`5.19x`) | `709ms` / `5049ms` (`7.13x`) | `2271ms` / `17931ms` (`7.90x`) | `6.74x` | `10.24x` | `1.52x` | **`8.37x`** |
| `hartel/wave4main` | `349ms` / `2306ms` (`6.61x`) | `781ms` / `6370ms` (`8.15x`) | `2961ms` / `23629ms` (`7.98x`) | `8.49x` | `10.24x` | `1.21x` | **`8.16x`** |
| `compress` | `367ms` / `1926ms` (`5.25x`) | `773ms` / `5370ms` (`6.95x`) | `2184ms` / `16740ms` (`7.66x`) | `5.96x` | `8.69x` | `1.46x` | **`8.15x`** |
| `cichelli` | `363ms` / `1939ms` (`5.35x`) | `1103ms` / `7699ms` (`6.98x`) | `4381ms` / `33940ms` (`7.75x`) | `12.08x` | `17.50x` | `1.45x` | **`7.96x`** |
| `hartel/comp_lab_zift` | `350ms` / `2190ms` (`6.26x`) | `1145ms` / `8240ms` (`7.20x`) | `4924ms` / `38293ms` (`7.78x`) | `14.07x` | `17.49x` | `1.24x` | **`7.89x`** |
| `integer` | `343ms` / `1717ms` (`5.00x`) | `796ms` / `5224ms` (`6.56x`) | `2828ms` / `21088ms` (`7.46x`) | `8.24x` | `12.28x` | `1.49x` | **`7.80x`** |
| `circsim` | `355ms` / `2312ms` (`6.52x`) | `1085ms` / `8508ms` (`7.84x`) | `4791ms` / `36731ms` (`7.67x`) | `13.51x` | `15.89x` | `1.18x` | **`7.76x`** |
| `hpg` | `341ms` / `2719ms` (`7.98x`) | `808ms` / `7100ms` (`8.78x`) | `3070ms` / `23774ms` (`7.75x`) | `9.01x` | `8.74x` | `0.97x` | **`7.72x`** |
| `power` | `330ms` / `1940ms` (`5.87x`) | `782ms` / `5981ms` (`7.65x`) | `2261ms` / `16829ms` (`7.44x`) | `6.85x` | `8.68x` | `1.27x` | **`7.71x`** |
| `linear` | `371ms` / `2671ms` (`7.20x`) | `1222ms` / `10257ms` (`8.39x`) | `4026ms` / `30801ms` (`7.65x`) | `10.85x` | `11.53x` | `1.06x` | **`7.70x`** |
| `minimax` | `384ms` / `2179ms` (`5.68x`) | `1236ms` / `8349ms` (`6.75x`) | `5059ms` / `38018ms` (`7.51x`) | `13.18x` | `17.45x` | `1.32x` | **`7.67x`** |
| `fulsom` | `351ms` / `2341ms` (`6.67x`) | `543ms` / `4205ms` (`7.75x`) | `1712ms` / `12522ms` (`7.31x`) | `4.88x` | `5.35x` | `1.10x` | **`7.48x`** |
| `k-nucleotide` | `418ms` / `2412ms` (`5.77x`) | `1058ms` / `7175ms` (`6.78x`) | `3922ms` / `28088ms` (`7.16x`) | `9.38x` | `11.65x` | `1.24x` | **`7.33x`** |
| `infer` | `327ms` / `2143ms` (`6.55x`) | `934ms` / `6874ms` (`7.36x`) | `2867ms` / `20583ms` (`7.18x`) | `8.76x` | `9.61x` | `1.10x` | **`7.26x`** |
| `hartel/wang` | `342ms` / `2158ms` (`6.32x`) | `1044ms` / `7790ms` (`7.46x`) | `3336ms` / `23569ms` (`7.06x`) | `9.77x` | `10.92x` | `1.12x` | **`7.15x`** |
| `wheel-sieve2` | `339ms` / `1855ms` (`5.47x`) | `722ms` / `5100ms` (`7.07x`) | `2453ms` / `16640ms` (`6.78x`) | `7.24x` | `8.97x` | `1.24x` | **`6.99x`** |
| `fibheaps` | `376ms` / `2396ms` (`6.36x`) | `1217ms` / `8662ms` (`7.12x`) | `5595ms` / `38564ms` (`6.89x`) | `14.86x` | `16.09x` | `1.08x` | **`6.93x`** |
| `symalg` | `333ms` / `2030ms` (`6.09x`) | `926ms` / `5725ms` (`6.18x`) | `2991ms` / `20011ms` (`6.69x`) | `8.98x` | `9.86x` | `1.10x` | **`6.76x`** |
| `hartel/solid` | `413ms` / `2462ms` (`5.97x`) | `879ms` / `6377ms` (`7.25x`) | `3754ms` / `24786ms` (`6.60x`) | `9.10x` | `10.07x` | `1.11x` | **`6.68x`** |
| `pic` | `354ms` / `2532ms` (`7.16x`) | `621ms` / `5656ms` (`9.11x`) | `2400ms` / `15760ms` (`6.57x`) | `6.79x` | `6.22x` | `0.92x` | **`6.46x`** |
| `mandel` | `339ms` / `1678ms` (`4.96x`) | `736ms` / `3953ms` (`5.37x`) | `2491ms` / `13971ms` (`5.61x`) | `7.36x` | `8.33x` | `1.13x` | **`5.71x`** |
| `compress2` | `376ms` / `1980ms` (`5.27x`) | `828ms` / `5270ms` (`6.36x`) | `2737ms` / `15211ms` (`5.56x`) | `7.28x` | `7.68x` | `1.06x` | **`5.61x`** |
| `atom` | `351ms` / `1763ms` (`5.02x`) | `815ms` / `4669ms` (`5.73x`) | `1843ms` / `9860ms` (`5.35x`) | `5.25x` | `5.59x` | `1.07x` | **`5.43x`** |
| `hartel/event` | `339ms` / `1959ms` (`5.77x`) | `1047ms` / `7302ms` (`6.97x`) | `5724ms` / `31106ms` (`5.43x`) | `16.86x` | `15.88x` | `0.94x` | **`5.41x`** |
| `bspt` | `397ms` / `1838ms` (`4.63x`) | `1418ms` / `6766ms` (`4.77x`) | `6294ms` / `29763ms` (`4.73x`) | `15.84x` | `16.20x` | `1.02x` | **`4.74x`** |
| `queens` | `485ms` / `1971ms` (`4.06x`) | `1567ms` / `7131ms` (`4.55x`) | `8887ms` / `38619ms` (`4.35x`) | `18.32x` | `19.60x` | `1.07x` | **`4.36x`** |
| `multiplier` | `347ms` / `1775ms` (`5.11x`) | `916ms` / `4924ms` (`5.37x`) | `2139ms` / `9583ms` (`4.48x`) | `6.16x` | `5.40x` | `0.88x` | **`4.36x`** |
| `exp3_8` | `371ms` / `1454ms` (`3.92x`) | `1060ms` / `4478ms` (`4.22x`) | `1058ms` / `4442ms` (`4.20x`) | `2.85x` | `3.05x` | `1.07x` | **`4.35x`** |
| `spectral-norm` | `364ms` / `1575ms` (`4.33x`) | `1253ms` / `5242ms` (`4.19x`) | `5875ms` / `25073ms` (`4.27x`) | `16.15x` | `15.92x` | `0.99x` | **`4.26x`** |
| `fft2` | `363ms` / `2027ms` (`5.58x`) | `1250ms` / `5503ms` (`4.40x`) | `5160ms` / `20657ms` (`4.00x`) | `14.22x` | `10.19x` | `0.72x` | **`3.88x`** |
| `hartel/fft` | `331ms` / `1951ms` (`5.89x`) | `522ms` / `3361ms` (`6.43x`) | `2690ms` / `10633ms` (`3.95x`) | `8.12x` | `5.45x` | `0.67x` | **`3.68x`** |
| `paraffins` | `322ms` / `2231ms` (`6.93x`) | `838ms` / `5303ms` (`6.33x`) | `2736ms` / `10377ms` (`3.79x`) | `8.50x` | `4.65x` | `0.55x` | **`3.37x`** |
| `digits-of-e1` | `318ms` / `1360ms` (`4.27x`) | `650ms` / `2505ms` (`3.85x`) | `1938ms` / `6675ms` (`3.44x`) | `6.09x` | `4.91x` | `0.81x` | **`3.28x`** |
| `mandel2` | `275ms` / `974ms` (`3.54x`) | `318ms` / `1092ms` (`3.44x`) | `489ms` / `1454ms` (`2.98x`) | `1.78x` | `1.49x` | `0.84x` | **`2.25x`** |
| `kahan` | `374ms` / `1156ms` (`3.09x`) | `1104ms` / `2817ms` (`2.55x`) | `4356ms` / `10052ms` (`2.31x`) | `11.66x` | `8.69x` | `0.75x` | **`2.23x`** |
| `x2n1` | `352ms` / `1160ms` (`3.29x`) | `873ms` / `2124ms` (`2.43x`) | `2642ms` / `5943ms` (`2.25x`) | `7.50x` | `5.12x` | `0.68x` | **`2.09x`** |
| `treejoin` | `396ms` / `1951ms` (`4.93x`) | `1707ms` / `4638ms` (`2.72x`) | `7345ms` / `14031ms` (`1.91x`) | `18.54x` | `7.19x` | `0.39x` | **`1.74x`** |
| `binary-trees` | `337ms` / `1194ms` (`3.54x`) | `1179ms` / `2822ms` (`2.39x`) | `3083ms` / `5656ms` (`1.83x`) | `9.14x` | `4.74x` | `0.52x` | **`1.63x`** |
| `wheel-sieve1` | `362ms` / `1308ms` (`3.62x`) | `823ms` / `2065ms` (`2.51x`) | `2993ms` / `5232ms` (`1.75x`) | `8.28x` | `4.00x` | `0.48x` | **`1.49x`** |
| `gen_regexps` | `394ms` / `1377ms` (`3.49x`) | `1709ms` / `2468ms` (`1.44x`) | `7520ms` / `8543ms` (`1.14x`) | `19.09x` | `6.21x` | `0.33x` | **`1.01x`** |
| `rfib` | `336ms` / `1055ms` (`3.14x`) | `843ms` / `1510ms` (`1.79x`) | `2695ms` / `3109ms` (`1.15x`) | `8.02x` | `2.95x` | `0.37x` | **`0.87x`** |
| `tak` | `348ms` / `1012ms` (`2.91x`) | `1148ms` / `1424ms` (`1.24x`) | `4456ms` / `3127ms` (`0.70x`) | `12.80x` | `3.09x` | `0.24x` | **`0.51x`** |
| `eff/VSD` | `297ms` / `859ms` (`2.89x`) | `298ms` / `857ms` (`2.87x`) | `295ms` / `1007ms` (`3.41x`) | `0.99x` | `1.17x` | `1.18x` | — |
| `eff/VSM` | `945ms` / `916ms` (`0.97x`) | `945ms` / `917ms` (`0.97x`) | `934ms` / `1049ms` (`1.12x`) | `0.99x` | `1.15x` | `1.16x` | — |
| `eff/CS` | `586ms` / `915ms` (`1.56x`) | `582ms` / `945ms` (`1.62x`) | `586ms` / `1052ms` (`1.80x`) | `1.00x` | `1.15x` | `1.15x` | — |
| `eff/VS` | `934ms` / `1184ms` (`1.27x`) | `936ms` / `1181ms` (`1.26x`) | `930ms` / `1315ms` (`1.41x`) | `1.00x` | `1.11x` | `1.12x` | — |
| `pretty` | `270ms` / `893ms` (`3.31x`) | `269ms` / `858ms` (`3.19x`) | `274ms` / `1005ms` (`3.67x`) | `1.01x` | `1.13x` | `1.11x` | — |
| `eff/S` | `663ms` / `1456ms` (`2.20x`) | `662ms` / `1445ms` (`2.18x`) | `658ms` / `1583ms` (`2.41x`) | `0.99x` | `1.09x` | `1.10x` | — |
| `eff/FS` | `489ms` / `3957ms` (`8.10x`) | `492ms` / `4016ms` (`8.17x`) | `483ms` / `4180ms` (`8.66x`) | `0.99x` | `1.06x` | `1.07x` | — |
| `last-piece` | `519ms` / `3636ms` (`7.00x`) | `520ms` / `3677ms` (`7.08x`) | `524ms` / `3799ms` (`7.25x`) | `1.01x` | `1.04x` | `1.04x` | — |
| `scc` | `270ms` / `863ms` (`3.20x`) | `271ms` / `858ms` (`3.16x`) | `269ms` / `851ms` (`3.17x`) | `1.00x` | `0.99x` | `0.99x` | — |
| `fasta` | `362ms` / `1902ms` (`5.25x`) | — | — | — | — | — | — |
| `maillist` | `772ms` / `3882ms` (`5.03x`) | — | — | — | — | — | — |
| `reverse-complement` | `379ms` / `3120ms` (`8.23x`) | — | — | — | — | — | — |

</details>



## NoFib input-size / time scaling (fast · norm · slow)

Throughput is `input_size / ms` (higher is better). Times are warm means; ratios are `target / native`.

### NoFib · fast

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 18 | 0.132 | 0.384 | 0.622 | 0.195 | 0.243 | 1.44e-06 | LLVM · Phase B 1.25e+07 |
| fibheaps | 20 | 0.000601 | 0.00382 | 0.00283 | 0.000954 | 0.000414 | 0.0701 | WasmGC · Wasmtime 47 4.83e+04 |
| queens | 10 | 9.61 | 39.1 | 45.2 | 24.6 | 6.4 | 0.00104 | LLVM · Phase B 9.61e+03 |
| primes | 100 | 0.00972 | 0.0628 | 0.0457 | 0.014 | 0.000118 | 0.00971 | WasmGC · Wasmtime 47 8.46e+05 |
| wheel-sieve1 | 1000 | 0.0761 | 0.275 | 0.358 | 0.114 | 4.38e-05 | 4.28e-05 | LLVM · Phase B 2.34e+07 |
| bernoulli | 10 | 0.000125 | 0.000767 | 0.000588 | 0.00018 | 1.92e-06 | 6.19e-07 | LLVM · Phase B 1.62e+07 |
| digits-of-e1 | 10 | 0.123 | 0.527 | 0.581 | 0.206 | 0.0278 | 0.165 | WasmGC · Wasmtime 47 360 |
| integrate | 1000 | 0.013 | 0.0807 | 0.0612 | 0.0216 | 0.00778 | 0.0129 | WasmGC · Wasmtime 47 1.29e+05 |
| exp3_8 | 8 | 0.000224 | 0.000878 | 0.00105 | 0.000322 | 0.000224 | 2.24e-07 | LLVM · Phase B 3.58e+07 |
| gen_regexps | 16 | 0.336 | 1.17 | 1.58 | 0.514 | 0.0518 | 0.00173 | LLVM · Phase B 9.25e+03 |
| paraffins | 10 | 0.000622 | 0.00431 | 0.00293 | 0.00101 | 9.59e-05 | 3.2e-06 | LLVM · Phase B 3.12e+06 |
| spectral-norm | 50 | 5.79 | 25.1 | 27.3 | 8.86 | 0.894 | 0.0298 | LLVM · Phase B 1.68e+03 |

### NoFib · norm

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 24 | 5.23 | 15.2 | 24.6 | 7.73 | 9.63 | 5.69e-05 | LLVM · Phase B 4.21e+05 |
| fibheaps | 10000 | 3.3 | 21 | 15.5 | 5.24 | 2.27 | 385 | WasmGC · Wasmtime 47 4.4e+03 |
| queens | 11 | 50.5 | 205 | 238 | 129 | 33.6 | 0.00547 | LLVM · Phase B 2.01e+03 |
| primes | 1000 | 0.177 | 1.14 | 0.83 | 0.254 | 0.00215 | 0.176 | WasmGC · Wasmtime 47 4.65e+05 |
| wheel-sieve1 | 10000 | 1.65 | 5.98 | 7.77 | 2.47 | 0.000951 | 0.000929 | LLVM · Phase B 1.08e+07 |
| bernoulli | 20 | 0.00019 | 0.00117 | 0.000894 | 0.000274 | 2.92e-06 | 9.41e-07 | LLVM · Phase B 2.13e+07 |
| digits-of-e1 | 100 | 34 | 145 | 160 | 56.7 | 7.65 | 45.4 | WasmGC · Wasmtime 47 13.1 |
| integrate | 10000 | 0.129 | 0.803 | 0.609 | 0.215 | 0.0774 | 0.128 | WasmGC · Wasmtime 47 1.29e+05 |
| exp3_8 | 800 | 0.0201 | 0.0787 | 0.0944 | 0.0289 | 0.0201 | 2e-05 | LLVM · Phase B 3.99e+07 |
| gen_regexps | 20 | 5.51 | 19.2 | 25.9 | 8.42 | 0.849 | 0.0284 | LLVM · Phase B 705 |
| paraffins | 100 | 0.0127 | 0.0881 | 0.0598 | 0.0206 | 0.00196 | 6.55e-05 | LLVM · Phase B 1.53e+06 |
| spectral-norm | 150 | 163 | 705 | 766 | 249 | 25.1 | 0.839 | LLVM · Phase B 179 |

### NoFib · slow

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 27 | 33.8 | 98.1 | 159 | 49.9 | 62.1 | 0.000367 | LLVM · Phase B 7.35e+04 |
| fibheaps | 100000 | 306 | 1.94e+03 | 1.44e+03 | 485 | 210 | 3.56e+04 | WasmGC · Wasmtime 47 475 |
| queens | 12 | 299 | 1.21e+03 | 1.41e+03 | 764 | 199 | 0.0324 | LLVM · Phase B 371 |
| primes | 5000 | 1.48 | 9.55 | 6.95 | 2.12 | 0.018 | 1.48 | WasmGC · Wasmtime 47 2.78e+05 |
| wheel-sieve1 | 100000 | 33.7 | 122 | 159 | 50.4 | 0.0194 | 0.019 | LLVM · Phase B 5.28e+06 |
| bernoulli | 30 | 0.000304 | 0.00187 | 0.00143 | 0.000438 | 4.67e-06 | 1.5e-06 | LLVM · Phase B 1.99e+07 |
| digits-of-e1 | 300 | 968 | 4.13e+03 | 4.55e+03 | 1.61e+03 | 218 | 1.29e+03 | WasmGC · Wasmtime 47 1.38 |
| integrate | 100000 | 1.25 | 7.77 | 5.9 | 2.08 | 0.749 | 1.24 | WasmGC · Wasmtime 47 1.33e+05 |
| exp3_8 | 8000 | 0.899 | 3.52 | 4.23 | 1.29 | 0.898 | 0.000897 | LLVM · Phase B 8.92e+06 |
| gen_regexps | 24 | 88.5 | 309 | 416 | 135 | 13.6 | 0.455 | LLVM · Phase B 52.7 |
| paraffins | 1000 | 0.732 | 5.07 | 3.44 | 1.19 | 0.113 | 0.00377 | LLVM · Phase B 2.65e+05 |
| spectral-norm | 300 | 1.24e+03 | 5.36e+03 | 5.83e+03 | 1.89e+03 | 191 | 6.38 | LLVM · Phase B 47 |



## Multi-backend summary (shared 1.00x native baseline)

| Snapshot | Temurin warm | GraalVM warm | CoreCLR 10 warm | CoreCLR 10 cold | R2R cold | NativeAOT warm | LLVM Phase B warm | Wasmtime 47 warm |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-20-post-wave29s-darwin3` | 1.32x (35/39) | n/a | n/a | n/a | n/a | n/a | 0.42x (8/39) | n/a |
| `2026-11-23-post-wave35h-darwin4` | 1.28x (35/39) | 1.44x (35/39) | n/a | n/a | n/a | n/a | 0.42x (8/39) | n/a |
| `2026-11-23-post-wave35i-darwin4` | 1.27x (35/39) | 1.50x (35/39) | 0.61x (22/39) | 0.78x (22/39) | n/a | n/a | 0.15x (24/39) | 0.23x (19/39) |
| `2026-11-23-post-wave36-w29ag-darwin3` | 1.25x (35/39) | 1.41x (35/39) | 0.61x (22/39) | 0.78x (22/39) | n/a | n/a | 0.15x (24/39) | 0.23x (19/39) |
| `2026-11-24-post-wave37-darwin4` | 1.28x (35/39) | 1.36x (35/39) | 0.79x (39/39) | 1.32x (39/39) | n/a | n/a | 0.21x (35/39) | 0.53x (39/39) |
| `2026-11-24-post-wave38-darwin4` | 1.27x (35/39) | 1.34x (35/39) | 1.12x (39/39) | 1.74x (39/39) | n/a | n/a | 0.06x (35/39) | 0.46x (39/39) |

## Matched-cells head-to-head (`2026-11-24-post-wave38-darwin4`)

Each backend's geomean over the exact intersection of 34 cells resolved on every backend below (`log10(Target/Native) == 0.0` is parity).

| Backend | Overall geomean | Matched geomean | Matched cells | Resolved cells |
| --- | --- | --- | --- | --- |
| Temurin 25 | 1.27x | 1.19x | 34 | 35 |
| GraalVM 25 | 1.34x | 1.25x | 34 | 35 |
| CoreCLR 10 | 1.12x | 1.08x | 34 | 39 |
| LLVM Phase B | 0.06x | 0.05x | 34 | 35 |
| Wasmtime 47 | 0.46x | 0.41x | 34 | 39 |


## Isolated & Feature-Toggle A/B Experiments

_Standalone paired A/B runs (baseline flags off vs a single feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` flags cells the experiment arm unilaterally dropped; `⚠ native drift >2%` flags native-denominator drift._

| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Reconsider when | Key Cell Deltas / Notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `iso-01-scalar-return-abi` | ISO-01 · Scalar Product/Sum Return ABI (`-Dghcjvm.codegen.scalarReturnAbi=true`) | `d75ab3334` | 14.4x → 15.2x (+5.4%) | 14.4x → 15.1x (+4.4%) | 27.3x → 31.7x (+16.0%) | 34.7x → 39.0x (+12.3%) | **OPT-IN** | Single-scalar static returns promoted via Wave 23 `$unboxed`; reconsider multi-slot / unboxed-sum returns in Wave 30 (`-O2` cross-JAR unfoldings) and Wave 33 (Valhalla `value class` carriers). | `tail-sum:int64` -8.6% · `bspt` +35.9%; Speeds up `tail-sum:int64` (`-8.4%`), but polymorphic return guards bloat mixed callers (`rb-tree-map`, `json-parse-render`); superseded by Wave 23 static `$unboxed` sibling workers. |
| `iso-02a-bounded-direct-tail` | ISO-02a · Depth-Bounded Direct Cross-Function Tail Calls (`-Dghcjvm.codegen.boundedDirectTail=true`, `tailBudget=24`) | `5fa39064d` | 14.4x → 14.0x (-2.9%) | 14.4x → 13.9x (-3.9%) | 27.3x → 26.6x (-2.5%) | 34.7x → 34.3x (-1.1%) | **PROMOTE** | Promoted to default (Wave 22A); re-tune `tailBudget=24` only if `JstgOpt` `LambdaLiftPass` + `$jvmDirect` materially alters residual cross-function call depth. | `tail-sum:int64` -17.5% · `sorting` +3.4%; Across-the-board winner: `tail-sum:int64` `-17.5%`, `json-parse-render` `-5.2%`, `rewrite` `-8.5%` (faster on 9/10 NoFib); queued for Wave 22A promotion. |
| `iso-02b-immediate-return-cont` | ISO-02b · Immediate-Return Continuation Bypass (`-Dghcjvm.codegen.immediateReturnCont=true`) | `5fa39064d` | 14.4x → 14.4x (+0.1%) | 14.4x → 14.2x (-2.0%) | 27.3x → 28.5x (+4.4%) | 34.7x → 36.7x (+5.7%) | **OPT-IN** | Reconsider after Wave 28–29 `JstgOpt` passes shrink caller bytecode, scoped strictly to tiny leaf scrutinees that stay below HotSpot C2 inline budgets. | `tail-sum:int64` -18.3% · `thunk-sieve:default` +14.9%; Speeds up tight scalar loops (`tail-sum:int64` `-18.2%`, `rewrite` `-16.0%`), but caller bytecode duplication hits C2 inline budgets on `thunk-sieve` and `opaque-pap`. |
| `iso-03a-single-entry-thunk` | ISO-03a · Non-Updating `"single-entry"` One-Shot Thunks (`-Dghcjvm.codegen.singleEntryThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.3%) | 14.4x → 13.7x (-4.9%) | 27.3x → 26.8x (-2.0%) | 34.7x → 34.6x (-0.2%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if GHC demand / one-shot cardinality metadata changes. | `tail-sum:int64` -23.6% · `anna` +3.8%; Strong winner across Temurin & GraalVM: `tail-sum:int64` `-21.0%` (`-23.5%` Graal), `higher-order-pap:fusion` `-3.7%`, `nqueens` `-2.5%`, `rewrite` `-18.6%`; queued for Wave 22A promotion. |
| `iso-03b-selector-thunk` | ISO-03b · RTS `SelectorThunk` Graph Shortening (`-Dghcjvm.codegen.selectorThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.1%) | 14.4x → 13.8x (-4.3%) | 27.3x → 27.3x (+0.0%) | 34.7x → 34.7x (+0.1%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if runtime-private `Closure` / `Con` field layout changes (`INV-COMP-005`). | `tail-sum:int64` -22.2% · `bspt` +4.9%; Strong warm winner: `higher-order-pap:fusion` `-6.8%`, `tail-sum:int64` `-20.5%`, `rewrite` `-7.1%` (`-15.7%` Graal); queued for Wave 22A promotion. |
| `iso-04a-manifest-condy` | ISO-04a · CONSTANT_Dynamic Manifest Statics (-Dghcjvm.codegen.manifestCondy=true) | `8eb031009` | 12.2x → 12.2x (-0.4% ratio, -0.4% JVM) · shared native | 12.4x → 12.4x (+0.1% ratio, +0.1% JVM) · shared native | 6.63x → 6.46x (-2.5% ratio, +0.4% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `scs`, `symalg`, `veritas`) | 8.47x → 8.59x (+1.5% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`parser`, `rewrite`, `symalg`) | **PROMOTE** | Promoted into Wave 22B manifest-paired statics; reconsider bulk cross-module `CONSTANT_Dynamic` only with hot-edge filtering (avoiding Wave 23's 503k constant-pool cold tax). | `symalg` -32.5% · `parser` +21.7%; Compile-time CONSTANT_Dynamic settled manifest Con/Info descriptors (-Dghcjvm.codegen.manifestCondy=true, cafBootstrap=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, 100% -XX:AOTCache-clean): Temurin 25 warm 12.25x -> 12.20x (-0.4% ratio & JVM: unsafe-downcall -22.8%, safe-downcall -6.0%, bignum:show -4.9%, callback -4.1%, atomic-primops-cas -3.7%); GraalVM 25 warm 12.43x -> 12.44x (+0.1% GM, -0.16% total JVM: fusion -4.6%, rb-tree-map -3.8%, callback -3.2%); Temurin NoFib-13 6.63x -> 6.46x (-2.5% ratio, +0.4% JVM); GraalVM NoFib-13 -0.1% JVM (eliminating ISO-09 +57.7% load-time rewrite penalty). Promoted into Wave 22B LinkerCondyBootstrap. |
| `iso-04b-caf-bootstrap` | ISO-04b · Self-Sealing CAF MutableCallSite (-Dghcjvm.codegen.cafBootstrap=true) | `8eb031009` | 12.2x → 12.4x (+1.2% ratio, +1.1% JVM) · shared native | 12.4x → 12.4x (-0.1% ratio, -0.0% JVM) · shared native | 6.63x → 6.62x (-0.1% ratio, +0.1% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`) | 8.47x → 8.65x (+2.2% ratio, +0.3% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`, `scs`) | **OPT-IN** | Reconsider only if multi-module CLI/server workloads show `CafEntry` lookup hotness after Wave 30 cross-module specialization. | `ffi-downcall-upcall:foreignptr-finalize` -15.9% · `ffi-downcall-upcall:foreignptr-finalize` +40.9%; Self-sealing CAF MutableCallSite with batched syncAll (-Dghcjvm.codegen.cafBootstrap=true, manifestCondy=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, L4/L5 async-revert & no-<clinit> checks green): GraalVM 25 warm 12.43x -> 12.42x (-0.10% ratio, -0.05% JVM); Temurin 25 NoFib-13 6.63x -> 6.62x (-0.14% ratio, +0.14% JVM); GraalVM 25 NoFib-13 +0.32% JVM; Temurin 25 warm 12.25x -> 12.39x (+1.18% ratio, +1.11% JVM due to per-CAF MutableCallSite bootstrap + MH indirection vs statics[k] + instanceof Con peek). Retained opt-in (-Dghcjvm.codegen.cafBootstrap=true, default=false). |
| `iso-05-sealed-flat-pap` | ISO-05 Sealed Flat Pap Split (64B -> 24-32B, flat-preserving adopt + shapeTag tableswitch) | `d26c30d40` | 12.5x → 12.3x (-1.5% ratio, -1.5% JVM) · shared native | 12.6x → 12.5x (-1.0% ratio, -1.0% JVM) · shared native | 6.47x → 6.66x (+2.9% ratio, +1.0% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `symalg`) | 8.69x → 8.63x (-0.7% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `bspt`) | **PROMOTE** | Promoted to default (Wave 26A); revisit flat-arity shapes only if >4-arg curried hot loops remain after Wave 30 specialization. | `tak:default` -28.4% · `binary-trees` +16.1%; W22C pre-benchmark fixes applied (flat-preserving Pap.adopt R1+R1->R2 / W1+W1->W2 / W1+R1->W1R1, Pap.shapeTag tableswitch avoiding TypeProfileWidth=2 megamorphism, branch-vs-W21-master comparator). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 12.50x -> 12.31x (-1.5% ratio & JVM: tak -22.6% [1.48x -> 1.15x], safe-downcall -20.1% [2.28x -> 1.82x], thread-enumerate -9.1%, unsafe-downcall -6.4%, atomic-primops-cas -4.1%, tail-sum:int64 -3.2%); GraalVM 25 warm 12.63x -> 12.50x (-1.0% ratio & JVM: foreignptr-finalize -18.0%, tak -13.0%, async -9.6%, tail-sum:int64 -4.3%); Graal NoFib-13 8.69x -> 8.63x (-0.7%); Temurin NoFib-13 +1.0% JVM. Promoted into Wave 26A (wide Con kept off). |
| `iso-06-tmc` | ISO-06 Tail Modulo Cons (dedicated Con.TmcR2 + storeStoreFence; final Con.R2.r1 restored) | `2592a5cad` | 13.2x → 13.3x (+0.8% ratio, +0.7% JVM) · shared native | 13.4x → 13.6x (+0.8% ratio, +0.6% JVM) · shared native | 6.99x → 7.06x (+1.0% ratio, -0.2% JVM) · shared native · ⚠ native drift >2% (`anna`, `rewrite`, `sorting`, `veritas`) | 9.15x → 9.09x (-0.7% ratio, -0.6% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `veritas`) | **OPT-IN** | Reconsider as an `opt :: MSTG -> MSTG` `TmcLoop` pass after `LambdaLiftPass` + `$jvmDirect` for strict-spine / non-fusable list builders (`++`, `mapAccumL`). | `stm-contended-bank:default` -23.9% · `ffi-downcall-upcall:foreignptr-finalize` +30.8%; W22C pre-benchmark fixes applied (final Con.R2.r1 restored, dedicated Con.TmcR2, W17-HF3). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Graal NoFib-13 9.15x -> 9.09x (-0.7%: sorting -4.5%, veritas -4.4%, parser -3.1%, boyer -2.6%); Temurin NoFib-13 6.99x -> 7.06x (treejoin -2.1%, parser -1.4%); Temurin warm 13.19x -> 13.28x (+0.7%), Graal warm 13.47x -> 13.56x (+0.6%, stm-contended-bank -22.6%, opaque-pap -8.3%). Base list map/filter use lazy let-bound tails; kept opt-in (-Dghcjvm.codegen.tmc=true) for strict spine builders. |
| `iso-07a-top-stack-cache` | ISO-07a · Scalar Top-of-Stack Ref Cache (-Dghcjvm.codegen.topStackCache=true, topR0..3) | `d7b465603` | 13.6x → 14.5x (+6.7% ratio, +6.8% JVM) · shared native · **CRASHED / INVALID** | 13.8x → 15.0x (+8.5% ratio, +8.4% JVM) · shared native · **CRASHED / INVALID** | 6.88x → 6.92x (+0.6% ratio, +0.0% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`, `symalg`) | 8.93x → 8.86x (-0.8% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`) | **REJECT** | Do not reconsider: structurally superseded as `JstgOpt` + `ShadowFrameLowering` + `$jvmDirect` keep live loop state in real JVM locals instead of `Fiber.rs`. | **CRASHED / INVALID (`exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`)**; `stm-contended-bank:default` -14.2% · `ffi-downcall-upcall:safe-downcall` +51.0%; W22C pre-benchmark fixes applied (static final TOP_CACHE_ON, refs-only topR0..3 helpers, gated rsHighWater). Falsified on both correctness and throughput: unilateral 0/3 crashes on exception-catch-unwind:{sync,cancel-O0} (range-unwind misses cached topR slots), plus +6.7% Temurin warm (13.61x -> 14.52x) and +8.8% GraalVM warm (14.77x -> 16.07x) regression from topRCount/spillTopCache safe-point overhead; superseded by Wave 14 ShadowFrameLowering and Wave 24 $jvmDirect register locals. |
| `iso-07b-coalesced-stack-nulling` | ISO-07b · Safe-Point-Coalesced Stack Nulling (-Dghcjvm.rts.coalescedStackNulling=true) | `d7b465603` | 14.0x → 14.5x (+3.8% ratio, +3.9% JVM) · shared native | 14.2x → 14.7x (+3.7% ratio, +3.7% JVM) · shared native | 6.88x → 7.04x (+2.3% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`anna`, `boyer`, `eff/S`, `parser`, `veritas`) | 8.93x → 8.98x (+0.6% ratio, -0.8% JVM) · shared native · ⚠ native drift >2% (`boyer`, `eff/S`, `rewrite`, `scs`, `sorting`, `veritas`) | **REJECT** | Do not reconsider: hot loops bypass `Fiber.rs` pushes via `$pureRec`/`$jvmDirect`, leaving `rsHighWater` tracking pure overhead on remaining frames. | `ffi-downcall-upcall:unsafe-downcall` -22.4% · `tail-sum:integer-tail` +26.9%; Safe-point-coalesced rs[rsp..rsHighWater] nulling (-Dghcjvm.rts.coalescedStackNulling=true vs false, Wave 22C static-final gated, 0 crashes across 34/34 warm & 13/13 NoFib): per-push rsHighWater tracking + bulk Arrays.fill at safe points regresses Temurin warm +3.8% (14.00x -> 14.54x) and GraalVM warm +3.7% (14.21x -> 14.73x) because ShadowFrameLowering + $pure/$jvmDirect already avoid stack pushes on hot loops; rejected. |
| `iso-07c-generational-zgc` | ISO-07c — JDK 25 Generational ZGC (-XX:+UseZGC) vs default G1GC | `d53e080c0` | 10.5x → 10.4x (-0.2% ratio, -0.0% JVM) · shared native | 11.4x → 10.9x (-4.8% ratio, -5.1% JVM) · shared native | 6.50x → 6.29x (-3.3% ratio, -3.7% JVM) · shared native · ⚠ native drift >2% (`parser`) | 8.23x → 8.20x (-0.3% ratio, -4.1% JVM) · shared native · ⚠ native drift >2% (`anna`, `eff/S`, `parser`, `rewrite`, `sorting`, `symalg`) | **OPT-IN** | Reconsider as default for allocation-heavy Tier-4 / `nofib/real` / server profiles once Wave 28–29 fusion & scalar passes strip short-lived boxing churn. | `eff/S` -39.9% · `ffi-downcall-upcall:safe-downcall` +58.1%; Factored --gc zgc A/B on Apple M1 (darwin-4, 0 crashes): GraalVM 25 warm -4.8% (11.42x -> 10.88x, jvm_ms -5.1%), Temurin 25 NoFib-13 -3.3% (6.50x -> 6.29x, eff/S 2.62x -> 1.57x [-39.9%]), GraalVM 25 NoFib-13 jvm_ms -4.1% (eff/S -26.1%, scs -6.0%, binary-trees -5.1%, boyer -5.0%), Temurin 25 warm -0.2% (10.46x -> 10.44x); supported via --gc zgc / -optjvm -XX:+UseZGC with separate Leyden AOT cache key. |
| `iso-08-eval-bootstrap-pic` | ISO-08 · Polymorphic `EvalBootstrap` Force-Site Inline Caches (`-Dghcjvm.codegen.evalBootstrap=true`) | `b5a502aed` | 15.3x → 17.9x (+17.3%) | 15.3x → 17.5x (+14.2%) | 26.3x → 28.0x (+6.5%) | n/a | **REJECT** | Reconsider only with compile-time monomorphic force-site proof (Wave 30 cross-module demand/type analysis); polymorphic `MethodHandle` PICs blow C2/Graal inline budgets. | `tail-sum:int64` -11.1% · `higher-order-pap:opaque-pap` +38.1%; Speeds up monomorphic `tail-sum:int64` (`-11.1%`), but `MethodHandle` PIC guards bloat C2/Graal inlining at polymorphic force sites (`opaque-pap`, `rb-tree-map`, `thunk-sieve`). |
| `iso-09-loader-condy-specialize` | ISO-09 `-Dghcjvm.loader.condySpecialize=true` (class-load Constant_Dynamic import fold) | `4fbdc6a96` | 11.1x → 10.8x (-3.2% ratio, -2.6% JVM) · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `exception-catch-unwind:async`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `fib:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `rb-tree-map:default`, `stm-contended-bank:default`, `tak:default`) | 11.9x → 11.1x (-7.0% ratio, -4.7% JVM) · ⚠ native drift >2% (`bignum-arith-show:show`, `exception-catch-unwind:async`, `higher-order-pap:opaque-pap`, `stm-contended-bank:default`, `thunk-sieve:default`) | 6.41x → 10.1x (+57.7% ratio, +57.8% JVM) · ⚠ native drift >2% (`banner`, `bernouilli`, `binary-trees`, `boyer`, `cryptarithm1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `eliza`, `exp3_8`, `fibheaps`, `fish`, `gg`, `grep`, `hartel/genfft`, `hartel/ida`, `hartel/parstof`, `hartel/sched`, `hartel/wave4main`, `knights`, `lambda`, `lcss`, `multiplier`, `para`, `pic`, `reverse-complement`, `rewrite`, `scc`, `simple`, `sorting`, `sphere`) | 8.40x → 12.4x (+47.9% ratio, +49.7% JVM) · ⚠ native drift >2% (`banner`, `boyer`, `cichelli`, `compress`, `cryptarithm2`, `digits-of-e2`, `eff/CS`, `eliza`, `fibheaps`, `gamteb`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/genfft`, `hartel/ida`, `hartel/listcopy`, `hartel/parstof`, `hartel/sched`, `hartel/typecheck`, `hartel/wang`, `hidden`, `infer`, `knights`, `lambda`, `life`, `maillist`, `mandel2`, `mkhprog`, `multiplier`, `paraffins`, `pidigits`, `pretty`, `primes`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `spectral-norm`, `symalg`, `tak`, `veritas`) | **OPT-IN** | Class-load rewriting superseded by static manifest pairing (Wave 22B); reconsider build/link-time cross-JAR specialization in Wave 30 so cold start and `-XX:AOTCache` stay intact. | `ffi-downcall-upcall:safe-downcall` -43.5% · `pretty` +136.1%; GraalVM 25 warm -12.6% (12.71x -> 11.11x; -13.1% direct JVM wall); Temurin 25 warm flat (+1.9%); runtime ClassFile.transformClass on class load regresses cold-start (+81.8% Temurin cold 12.24x -> 22.25x, +89.4% Graal cold 12.64x -> 23.94x, +57.7% Temurin NoFib 6.41x -> 10.11x) and bypasses -XX:AOTCache. Kept opt-in (default false); link-time specialization moves to Wave 22B. |
| `iso-10-trace-jit` | ISO-10 · Runtime `TraceJIT` Hidden-Class Superblocks (`-Dghcjvm.rts.traceJit=true`) | `6fcf0567e` | 14.0x → 17.1x (+21.8% ratio, +21.9% JVM) · shared native | 14.2x → 17.5x (+22.8% ratio, +22.8% JVM) · shared native | 7.02x → 7.93x (+12.9% ratio, +11.6% JVM) · shared native · ⚠ native drift >2% (`eff/S`, `parser`, `scs`) | 9.01x → 9.94x (+10.3% ratio, +8.3% JVM) · shared native · ⚠ native drift >2% (`anna`, `binary-trees`, `eff/S`, `parser`, `symalg`) | **REJECT** | Do not reconsider on HotSpot/GraalVM: `JstgOpt` + `$pureRec`/`$jvmDirect` lower hot paths to C2/Graal method-JIT register loops, shrinking `Dispatcher` traffic every wave. | `eff/S` -3.2% · `higher-order-pap:fusion` +52.5%; W22C pre-benchmark fixes applied (lock-free hotness counters, 1-entry tryEnter cache, single-owner entry nursery buffering, per-step stepGate proof). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 14.04x -> 17.10x (+21.8% ratio, +21.9% JVM: addr-scan-copy +41.1%, atomic-primops-cas +39.6%, tail-sum:int64 +38.7%, fusion +36.8%); GraalVM 25 warm 14.22x -> 17.47x (+22.8% ratio, +22.8% JVM); Temurin 25 NoFib-13 7.02x -> 7.93x (+12.9% ratio, +10.9% JVM); GraalVM 25 NoFib-13 9.01x -> 9.94x (+10.3% ratio, +8.3% JVM). Runtime Dispatcher block-trace recording/guards/side-exits lose to C2/Graal method-JIT inlining and static $pureRec/$unboxed/$jvmDirect lowering. |
| `w18-frontend-cotune-shootout` | W18-Cotune · Selective GHC Frontend Passes (`--frontend-cotune`: `-fdicts-strict -fspec-constr -flate-dmd-anal`) | `2c62191ce` | n/a | n/a | 11.7x → 11.3x (-3.1%) | n/a | **PROMOTE** | Promoted to default across boot-archive, `SourceDriver`, and `FullBackendDriver` (Waves 25 & 28D); re-audit individual GHC flags during Wave 30 `-O2` sweep. | `fasta` -6.6% · `reverse-complement` -1.1%; Paired 3-shootout A/B (`fasta` `5.51x`, `reverse-complement` `8.08x`, `k-nucleotide` `32.75x`); queued for boot-archive re-export & default enablement in Waves 22A/25. |
| `w22b-pre-loader-fix` | Wave 22B (pre-Loader-fix 6-suite on darwin-3: warm record 10.97× Temurin / 11.68× Graal; exposed +335ms Loader.check cold decode fixed in c070ac0b5) | `c0ee97d22` | 11.0x → 11.0x (-0.8% ratio, -0.8% JVM) · shared native | 11.8x → 11.7x (-1.2% ratio, -1.0% JVM) · shared native | 6.14x → 6.99x (+13.8% ratio, +17.4% JVM) · shared native · ⚠ native drift >2% (`anna`, `ansi`, `awards`, `banner`, `bernouilli`, `boyer`, `boyer2`, `calendar`, `circsim`, `compress`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `exact-reals`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `gcd`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `kahan`, `lcss`, `life`, `lift`, `linear`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pidigits`, `power`, `pretty`, `primetest`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `rfib`, `scc`, `simple`, `sorting`, `spectral-norm`, `sphere`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`) | 8.10x → 8.59x (+6.1% ratio, +16.8% JVM) · shared native · ⚠ native drift >2% (`anna`, `ansi`, `atom`, `awards`, `banner`, `bernouilli`, `binary-trees`, `boyer`, `boyer2`, `bspt`, `cacheprof`, `calendar`, `cichelli`, `circsim`, `clausify`, `compress`, `compress2`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/CS`, `eff/CSD`, `eff/S`, `eff/VSD`, `eff/VSM`, `eliza`, `exact-reals`, `exp3_8`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `fulsom`, `gcd`, `gen_regexps`, `gg`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/transform`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `k-nucleotide`, `kahan`, `knights`, `lambda`, `last-piece`, `lcss`, `life`, `lift`, `linear`, `mandel`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pic`, `pidigits`, `power`, `pretty`, `primes`, `primetest`, `prolog`, `puzzle`, `queens`, `reptile`, `reverse-complement`, `rewrite`, `rsa`, `scc`, `scs`, `simple`, `sorting`, `spectral-norm`, `sphere`, `symalg`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`, `wheel-sieve2`, `x2n1`) | **OPT-IN** | Historical pre-fix checkpoint: `Loader.check` double decode fixed in `c070ac0b5` and merged into Wave 22B/24 baseline. | `stm-contended-bank:default` -24.2% · `eff/S` +65.3%; 35/35 Temurin warm 11.05× -> 10.97× (-0.8%) & GraalVM warm 11.82× -> 11.68× (-1.1%, new warm record); routed to A/B per Gate 2 (<3% geomean move) while fixing Loader.check double elementList() cold decode in c070ac0b5 and $StaticLink manifest pairing in 280826e78 (b<N>$sdirect). |
| `w22b-w23-sdirect-gate2` | Wave 22B + Wave 23 Merged Gate-2 Probe (in-class `b<N>$sdirect` 191/207 + `$unboxed` 27/207 on darwin-3) | `280826e78` | 14.2x → 14.1x (-0.6% ratio, -0.6% JVM) · shared native | n/a | 7.70x → 8.23x (+6.9% ratio, +8.5% JVM) · shared native · ⚠ native drift >2% (`cryptarithm1`, `cryptarithm2`, `fft2`, `hpg`, `n-body`, `sphere`, `veritas`) | n/a | **OPT-IN** | Promoted with Wave 24 (`$jvmDirect`) in `2d9f81366`; reconsider `LinkerCondyBootstrap` only for profiled hot cross-JAR edges in Wave 30. | `higher-order-pap:opaque-pap` -3.0% · `parser` +11.0%; Gate 1 real boot-archive firing: 207/207 manifest-paired classes (0 $StaticLink), 191/207 b<N>$sdirect modules, 27/207 $unboxed modules. Gate 2 shared-native (darwin-3 vs W28): opaque-pap 22.23× -> 21.56× (-3.03%), bytestring-builder-binary 17.86× -> 17.61× (-1.40%), bignum:arith 91.42× -> 90.20× (-1.34%), fusion -0.51%, tak -0.36%; staged for combined longitudinal promotion with Wave 24 ($jvmDirect) after scoping bulk linkerCondy to opt-in. |
| `w23-unboxed-gate2` | Wave 23 Gate-2 Probe (`$unboxed` 15 pure-`<init>` `UnboxedRet` shapes + `ImportDirectLowering` `WeakDocKey` GC fix on darwin-4) | `31b4fdab9` | 14.8x → 14.8x (-0.2% ratio, -0.2% JVM) · shared native · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `tak:default`) | n/a | 29.9x → 31.6x (+5.8% ratio, +6.7% JVM) · shared native · ⚠ native drift >2% (`n-body`, `sphere`) | n/a | **OPT-IN** | Promoted in `2d9f81366`, with local `LetRec` `$wgo` blocker lifted by Wave 28B `LambdaLiftPass`; reconsider multi-slot unboxed returns in Wave 30 / Wave 33. | `tak:default` -6.1% · `sphere` +9.9%; Gate 1 real boot-archive firing: 0/207 -> 26/207 $unboxed classes & 0/207 -> 52/207 ImportBootstrap classes. Gate 2 shared-native ABBA (darwin-4): tak -6.11% warm, tail-sum:integer-tail -1.95%, rb-tree-map -1.22%, carry-overflow +0.26% (GHC -O1 inlines $wprobe into local LetRec $wgo; awaits Wave 28B LambdaLiftPass). Also isolated +121-145ms cold NoFib tax to default-on bulk LinkerCondyBootstrap (502,943 CP entries; fixed by keeping linkerCondy opt-in). |


## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Longitudinal wave snapshots require `--tier all` (39 cells including Tier-4 `json-parse-render`); partial `--tier 1,2,3` ingests are rejected unless `--allow-partial-tier` is passed.
- `--reuse-native-from` preserves per-fork `native_fork_ns` / `native_geomean_ns` (never substituting the arithmetic-mean `native_mean_ns` into geometric-mean ratios) and keeps sub-tick `0 ns` cells (`bignum-arith-show:sentinel-t22671`) `unresolved`.
- `nofib_summary` is strictly Temurin (`jvm_variant == "temurin"`); GraalVM NoFib JSONs use `--ingest-graal-nofib-json` (`graal_nofib_summary`).
- Canonical NoFib slots are strictly `fast`: `norm`/`slow` runs are rejected from `nofib_summary` / `graal_nofib_summary` and ingest via `--ingest-nofib-norm-json` / `--ingest-nofib-slow-json` (`nofib_norm_summary` / `nofib_slow_summary`) and the GraalVM equivalents; per-benchmark `native_ms` / `jvm_ms` medians ride along for startup-cancelled marginal slopes.
- Longitudinal `post-wave*` snapshots require `--claim-target <cell>[:<min_drop_pct>]` (default `>= 15%` drop on the wave's named sentinel cell) or `--min-geomean-drop-pct <pct>` (unless `--allow-plumbing-stage` is explicitly authorized); non-moving experiments belong in `--ingest-ab` (`opt-in` / `reject`).
- Collateral regression caps ride along on every longitudinal `post-wave*` ingest (`--allow-plumbing-stage` opts out): paired warm geomean `+2%`, paired cold geomean `+5%`, per-cell warm `+25%` (baseline `jvm_warm_ms >= 5.0` ms, ratio *and* direct `jvm_ms` must both exceed the cap; `--allow-cell-regression <cell>` exempts named cells, recorded in `snapshot["method"]["allowed_cell_regressions"]`).
- Sidecar `SPECULATION_ABORT_STORM` (`spec_attempts >= 10000` with `> 50%` aborts) and `ALLOCATION_SPIKE` (`>= 65536` bytes baseline rising `> 25%`) guards run on every ingest carrying `BenchLauncher` sidecar telemetry; `RtsSwitchPoints` state is recorded per fork (`switch_points`, `sp_single_fiber_unbounded`).
- Guest fast-path floors are scanned from `.class` bytecode by `scripts/audit_jar_fastpaths.py` (`$direct` / `$pure` / `$pureRec` / `$unboxed` / `$jvmDirect` / `$sdirect` methods plus `ImportBootstrap` / `ApplyBootstrap` / `LinkerCondyBootstrap` constant-pool references).
- Longitudinal wave and NoFib ingests enforce host consistency against the canonical wave host (`aarch64-darwin-3`) unless `--allow-cross-host` is explicitly passed.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).

## Method (multi-backend)

- Non-JVM backends (`CoreCLR 10`, `R2R`, `NativeAOT`, `LLVM Phase B`) ingest via `--ingest-clr-bench-json`, `--ingest-clr-aot-bench-json`, `--ingest-llvm-bench-json` with per-backend `runtime` tokens; partial subsets require `--allow-partial-backend-cells` (the JVM `--tier all` guardrail is unchanged).
- Per-backend summaries (`clr_net10_warm`, `clr_net10_cold`, `clr_r2r_cold`, `clr_nativeaot_warm`, `clr_nativeaot_cold`, `llvm_phaseb_warm`) average only resolved cells; the head-to-head table re-averages every backend over the exact intersection of cells present on all of them.
