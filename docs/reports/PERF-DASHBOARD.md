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
| `2026-11-24-post-wave39-darwin4` | 2026-11-24T14:36:52Z | `1f13cecec` | Post-Wave 39 (W29AX..BD + W34AS..AZ + PureTH + Host-VM FFI + LLVM-PB 18fe23f2b) | 35 | 1.18x | 0.071 | 5.97x |
| `2026-11-25-post-wave40-darwin4` | 2026-11-25T15:14:18Z | `41f279802` | Post-Wave 40 (Full 6-Speed NoFib fast/norm/slow Temurin+GraalVM + Tier 1-3 Warm/Cold, darwin-4) | 34 | 1.54x | 0.187 | 11.4x |
<details>
<summary><strong>Host provenance</strong> (47 snapshots)</summary>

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
- `2026-11-24-post-wave39-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=3.86
- `2026-11-25-post-wave40-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=6.48

</details>


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "Managed/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13", "wave-14", "wave-15", "wave-16", "wave-17", "wave-18", "wave-19", "wave-20", "wave-21", "wave-25", "wave-26b", "wave-27", "wave-22a", "wave-21b", "wave-28", "wave-26a", "wave-24", "wave-28d", "wave-29", "wave-28c", "wave-30", "wave-31", "wave-32", "wave-33", "wave-33c", "wave-33d", "wave-34a", "wave-34b", "wave-34d", "wave-34k", "wave-29s", "wave-35d", "wave-35h", "wave-35i", "wave-36", "wave-37", "wave-38", "wave-39", "wave-40"]
    y-axis "log10(Target/Native)" 0.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208, 1.194, 1.144, 1.093, 1.094, 1.105, 1.049, 1.051, 1.047, 1.047, 1.048, 1.045, 1.044, 1.042, 1.043, 1.043, 0.975, 0.888, 0.785, 0.580, 0.576, 0.542, 0.439, 0.352, 0.339, 0.338, 0.284, 0.256, 0.214, 0.143, 0.121, 0.116, 0.108, 0.105, 0.098, 0.107, 0.105, 0.071, 0.187]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257, 1.259, 1.209, 1.202, 1.219, 1.207, 1.178, 1.195, 1.088, 1.088, 1.086, 1.088, 1.092, 1.089, 1.087, 1.091, 1.096, 1.061, 1.023, 0.921, 0.925, 0.931, 0.901, 0.935, 0.932, 0.927, 0.926, 0.918, 0.911, 0.902, 0.897, 0.871, 0.861, 0.847, 0.796, 0.787, 0.794, 0.776, 1.056]
```
_Lines in order: 1=Temurin 25 warm, 2=Temurin 25 cold._
_Additional multi-backend longitudinal points (plotted on the interactive SVG trend chart): GraalVM 25 warm `1.53x` (`log10 +0.186`, 34/39 benchmarks @ `wave-40`); GraalVM 25 cold `11.4x` (`log10 +1.055`, 35/39 benchmarks @ `wave-40`)._

## 1b · NoFib speed geomeans (`fast` / `norm` / `slow`)

_NoFib geomean per input-size speed on the latest snapshot. `last: <val> (<wave>)` falls back to the latest non-null historical value when the newest snapshot has not ingested that speed yet (e.g. `slow` still awaiting its campaign). `fast` is the canonical longitudinal slot._

| Runtime | Speed | Geomean | Source |
| --- | --- | --- | --- |
| Temurin | `fast` | 19.9x | `2026-11-25-post-wave40-darwin4` (current) |
| Temurin | `norm` | 11.0x | `2026-11-25-post-wave40-darwin4` (current) |
| Temurin | `slow` | 8.56x | `2026-11-25-post-wave40-darwin4` (current) |
| GraalVM | `fast` | 25.4x | `2026-11-25-post-wave40-darwin4` (current) |
| GraalVM | `norm` | 13.6x | `2026-11-25-post-wave40-darwin4` (current) |
| GraalVM | `slow` | 9.85x | `2026-11-25-post-wave40-darwin4` (current) |


<details>
<summary><strong>Per-wave optimizations</strong> (52 waves)</summary>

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
| `wave-39` | `1f13cecec` | 1.18x | 5.97x | 5.91x | 7.10x | 6.97x | Post-Wave 39 (W29AX..BD + W34AS..AZ + PureTH + Host-VM FFI + LLVM-PB 18fe23f2b) |
| `wave-40` | `41f279802` | 1.54x | 11.4x | 19.9x | 11.0x | 8.56x | Post-Wave 40 (Full 6-Speed NoFib fast/norm/slow Temurin+GraalVM + Tier 1-3 Warm/Cold, darwin-4) |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13, wave-14, wave-15, wave-16, wave-17, wave-18, wave-19, wave-20, wave-21, wave-25, wave-26b, wave-27, wave-22a, wave-21b, wave-28, wave-26a, wave-24, wave-28d, wave-29, wave-28c, wave-30, wave-31, wave-32, wave-33, wave-33c, wave-33d, wave-34a, wave-34b, wave-34d, wave-34k, wave-29s, wave-35d, wave-35h, wave-35i, wave-36, wave-37, wave-38, wave-39, wave-40._

</details>


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 1.54x (44.15x ratio improvement, log10 Δ -1.645). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-25-post-wave40-darwin4` @ `41f279802`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
json-parse-render:default          ||--------------------------○----------------------------|    41.2x →      n/a (ratio gain n/a, JVM time n/a)
exception-catch-unwind:sync        ||------------------●----------○-------------------------|    60.9x →    13.6x (ratio gain 4.48x, JVM time 7.65x)
integer-divmod:default             ||-----------------●-------------○-----------------------|    79.9x →    12.4x (ratio gain 6.46x, JVM time 8.01x)
exception-catch-unwind:async       ||-----------------●------------------------○------------|     399x →    11.6x (ratio gain 34.45x, JVM time 37.47x)
bignum-arith-show:arith            ||----------------●---------------------------○----------|     526x →    10.4x (ratio gain 50.30x, JVM time 46.67x)
stm-contended-bank:default         ||--------------●--------------○-------------------------|    63.6x →    7.57x (ratio gain 8.40x, JVM time 7.76x)
bignum-arith-show:show             ||-------------●---------------------○-------------------|     145x →    6.99x (ratio gain 20.70x, JVM time 54.95x)
rb-tree-map:default                ||-------------●-------○---------------------------------|    20.0x →    6.53x (ratio gain 3.07x, JVM time 4.67x)
mvar-pingpong:default              ||------------●------------------------------------------|      n/a →    6.09x (ratio gain n/a, JVM time n/a)
atomic-primops-cas:default         ||----------●------------○-------------------------------|    29.4x →    4.45x (ratio gain 6.61x, JVM time 9.19x)
exception-catch-unwind:cancel-O0   ||---------●-----------------------------------○---------|     604x →    4.07x (ratio gain 148.48x, JVM time 188.98x)
thread-ring:default                ||--------●----------------------------------------------|      n/a →    3.39x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:foreignptr-finalize ||--------●----------------------------------○-----------|     413x →    3.29x (ratio gain 125.67x, JVM time 95.48x)
higher-order-pap:opaque-pap        ||------●------------------------○-----------------------|    79.3x →    2.58x (ratio gain 30.78x, JVM time 32.95x)
ffi-downcall-upcall:unsafe-downcall ||------●-----------------------------------○------------|     373x →    2.49x (ratio gain 150.03x, JVM time 208.36x)
tak:default                        ||-----●-----------------------○-------------------------|    60.7x →    2.42x (ratio gain 25.06x, JVM time 17.35x)
bytestring-builder-binary:default  ||-----●-----------------------○-------------------------|    61.4x →    2.23x (ratio gain 27.46x, JVM time 30.44x)
higher-order-pap:fusion            ||----●---------------------○----------------------------|    41.2x →    2.13x (ratio gain 19.37x, JVM time 13.73x)
carry-overflow:default             ||----●----------------------○---------------------------|    48.0x →    1.88x (ratio gain 25.58x, JVM time 47.55x)
nqueens:default                    ||--●-------------------○--------------------------------|    22.8x →    1.61x (ratio gain 14.14x, JVM time 18.99x)
ffi-downcall-upcall:callback       ||--●---------------○------------------------------------|    13.0x →    1.56x (ratio gain 8.33x, JVM time 9.05x)
thunk-sieve:default                |●------------------------------○------------------------|    70.5x →    0.68x (ratio gain 103.95x, JVM time 81.19x)
fib:default                        |●----------------------○--------------------------------|    25.3x →    0.67x (ratio gain 37.85x, JVM time 26.31x)
thread-enumerate:default           |●------------------------------------------------○------|     862x →    0.61x (ratio gain 1409.05x, JVM time 453.26x)
bytearray-compare-copy:last-diff   |●--------------------------○----------------------------|    40.1x →    0.54x (ratio gain 73.80x, JVM time 128.12x)
bytearray-compare-copy:eq          |●----------------------------------○--------------------|     123x →    0.54x (ratio gain 228.74x, JVM time 194.79x)
bytearray-compare-copy:first-diff  |●-------------------------○-----------------------------|    34.6x →    0.53x (ratio gain 65.34x, JVM time 168.83x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.51x (ratio gain 17.68x, JVM time 9.33x)
bytearray-compare-copy:copy        |●--------------------------○----------------------------|    43.2x →    0.45x (ratio gain 96.22x, JVM time 123.00x)
word-bitops:wrapper                |●----------------------------○--------------------------|    53.9x →    0.42x (ratio gain 128.25x, JVM time 142.23x)
addr-scan-copy:default             |●--------------------------○----------------------------|    41.1x →    0.33x (ratio gain 126.21x, JVM time 91.78x)
ffi-downcall-upcall:safe-downcall  |●-------------------------------○-----------------------|    85.4x →    0.30x (ratio gain 281.71x, JVM time 123.80x)
tail-sum:int64                     |●------------------------○------------------------------|    29.9x →    0.16x (ratio gain 190.54x, JVM time 215.41x)
word-bitops:direct                 |●--------------------------○----------------------------|    39.3x →    0.13x (ratio gain 302.87x, JVM time 323.44x)
tail-sum:integer-tail              |●------------------------○------------------------------|    33.4x →    0.09x (ratio gain 373.68x, JVM time 575.99x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(Target/Native) warm: baseline vs wave-40"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -2 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [-0.488, 0.648, 1.019, 0.845, -0.347, -0.268, -0.276, -0.264, 0.349, 0.273, -0.288, 1.063, 0.609, 1.133, 0.194, 0.517, -0.518, 0.396, -0.174, 0.328, 0.411, 1.093, 0.207, 0.815, 0.879, -0.805, -1.049, 0.384, -0.214, -0.169, -0.887, -0.377]
```

_Unpaired/unresolved cells excluded from the chart (7): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `json-parse-render:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 19.53 | 11.94 | 0.61x | 1409.05x | 453.26x | -3.149 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 9.27 | 0.828 | 0.09x | 373.68x | 575.99x | -2.573 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 18.83 | 2.45 | 0.13x | 302.87x | 323.44x | -2.481 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.629 | 0.190 | 0.30x | 281.71x | 123.80x | -2.450 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 23.41 | 12.66 | 0.54x | 228.74x | 194.79x | -2.359 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.70 | 0.580 | 0.16x | 190.54x | 215.41x | -2.280 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.051 | 0.118 | 2.49x | 150.03x | 208.36x | -2.176 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.15 | 4.69 | 4.07x | 148.48x | 188.98x | -2.172 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 31.44 | 13.28 | 0.42x | 128.25x | 142.23x | -2.108 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 16.19 | 6.44 | 0.33x | 126.21x | 91.78x | -2.101 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.052 | 0.159 | 3.29x | 125.67x | 95.48x | -2.099 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.30 | 0.889 | 0.68x | 103.95x | 81.19x | -2.017 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 23.95 | 10.85 | 0.45x | 96.22x | 123.00x | -1.983 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 22.59 | 12.29 | 0.54x | 73.80x | 128.12x | -1.868 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 23.08 | 12.22 | 0.53x | 65.34x | 168.83x | -1.815 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.008 | 0.077 | 10.4x | 50.30x | 46.67x | -1.702 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 0.996 | 0.670 | 0.67x | 37.85x | 26.31x | -1.578 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.637 | 7.29 | 11.6x | 34.45x | 37.47x | -1.537 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.321 | 0.828 | 2.58x | 30.78x | 32.95x | -1.488 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.32 | 18.75 | 2.23x | 27.46x | 30.44x | -1.439 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.92 | 20.48 | 1.88x | 25.58x | 47.55x | -1.408 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.115 | 0.262 | 2.42x | 25.06x | 17.35x | -1.399 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.015 | 0.107 | 6.99x | 20.70x | 54.95x | -1.316 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.349 | 0.765 | 2.13x | 19.37x | 13.73x | -1.287 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.73 | 2.95 | 0.51x | 17.68x | 9.33x | -1.247 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 8.11 | 13.09 | 1.61x | 14.14x | 18.99x | -1.150 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.411 | 3.12 | 7.57x | 8.40x | 7.76x | -0.924 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.81 | 2.82 | 1.56x | 8.33x | 9.05x | -0.921 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.663 | 2.91 | 4.45x | 6.61x | 9.19x | -0.820 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.36 | 16.96 | 12.4x | 6.46x | 8.01x | -0.810 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 6.09 | 82.42 | 13.6x | 4.48x | 7.65x | -0.651 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.61 | 23.46 | 6.53x | 3.07x | 4.67x | -0.487 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.719 | 4.41 | 6.09x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.84 | 9.70 | 3.39x | n/a | n/a | n/a |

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
| `wave-39` | 114/118 | 5.91x | 3.74x | 6.25x | 8.48x | 4.53x | 6.49x | 5.20x | 5.80x |
| `wave-40` | 114/118 | 19.9x | 11.8x | 22.4x | 31.0x | 15.5x | 23.2x | 18.1x | 17.3x |


## 4b · NoFib speed stratification (`fast` / `norm` / `slow`)

_Temurin and GraalVM NoFib geomeans stratified by input-size speed. `fast` is the canonical longitudinal slot; `norm` / `slow` grow input sizes to cancel cold-start effects (marginal `ΔJVM/ΔNat`) and expose superlinear RTS/GC scaling. Speeds missing on the latest snapshot show the latest earlier value (`last:`) or an explicit never-run note._

### Speed-stratified summary (latest snapshot: `2026-11-25-post-wave40-darwin4`)

| Speed | Runtime | Passed / Total | Geomean | log10 | p10 / p50 / p90 | imaginary | real | shootout | spectral |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `fast` | Temurin | 114/118 | 19.9x | 1.299 | 11.8x / 22.4x / 31.0x | 15.5x | 17.3x | 18.1x | 23.2x |
| `fast` | GraalVM | 114/118 | 25.4x | 1.405 | 14.0x / 30.2x / 42.1x | 18.9x | 21.3x | 21.3x | 30.9x |
| `norm` | Temurin | 111/118 | 11.0x | 1.040 | 4.00x / 12.9x / 19.2x | 5.86x | 11.0x | 7.89x | 13.2x |
| `norm` | GraalVM | 111/118 | 13.6x | 1.134 | 4.63x / 16.1x / 24.9x | 6.56x | 13.3x | 10.7x | 16.9x |
| `slow` | Temurin | 106/118 | 8.56x | 0.933 | 3.05x / 10.3x / 17.0x | 3.69x | 9.01x | 6.70x | 10.5x |
| `slow` | GraalVM | 103/118 | 9.85x | 0.993 | 3.04x / 11.9x / 20.5x | 3.94x | 10.3x | 8.72x | 12.3x |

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
| `2026-11-24-post-wave39-darwin4` | `1f13cecec` | 5.91x | 7.10x | 6.97x | 8.02x | 8.87x | 7.87x |
| `2026-11-25-post-wave40-darwin4` | `41f279802` | 19.9x | 11.0x | 8.56x | 25.4x | 13.6x | 9.85x |

### Asymptotic input-size scaling & superlinearity stratification (`fast` → `norm` → `slow`)

_Marginal `ΔJVM/ΔNat` cancels the fixed cold-process startup offset on both sides (pairs with native growth `>= 25ms`); `Amp = (JVM_hi/JVM_lo)/(Nat_hi/Nat_lo)`._

#### Sub-native / sublinear scaling highlights (marginal `ΔJVM/ΔNat <= 2.5x` or `Amp < 0.85x`, top 15)

- `tak`: marginal `0.51x`, Amp `0.07x`
- `rfib`: marginal `0.89x`, Amp `0.11x`
- `gen_regexps`: marginal `1.05x`, Amp `0.13x`
- `binary-trees`: marginal `1.72x`, Amp `0.15x`
- `treejoin`: marginal `1.76x`, Amp `0.17x`
- `wheel-sieve1`: marginal `1.80x`, Amp `0.24x`
- `mandel2`: marginal `1.81x`, Amp `0.18x`
- `x2n1`: marginal `2.00x`, Amp `0.22x`
- `kahan`: marginal `2.27x`, Amp `0.25x`
- `paraffins`: marginal `3.22x`, Amp `0.11x`
- `digits-of-e1`: marginal `3.26x`, Amp `0.25x`
- `fft2`: marginal `3.57x`, Amp `0.18x`
- `hartel/fft`: marginal `3.65x`, Amp `0.15x`
- `multiplier`: marginal `3.84x`, Amp `0.22x`
- `spectral-norm`: marginal `4.30x`, Amp `0.38x`

#### Superlinear / high-slope outliers (`Amp >= 1.5x` or top 15 by marginal `ΔJVM/ΔNat`)

- `exact-reals`: Amp `1.38x`, marginal `41.56x`
- `simple`: Amp `0.63x`, marginal `33.93x`
- `puzzle`: Amp `0.86x`, marginal `32.60x`
- `sphere`: Amp `0.72x`, marginal `20.66x`
- `cryptarithm1`: Amp `0.85x`, marginal `18.32x`
- `fluid`: Amp `0.35x`, marginal `18.30x`
- `integrate`: Amp `0.68x`, marginal `17.91x`
- `scs`: Amp `0.84x`, marginal `17.82x`
- `mkhprog`: Amp `0.68x`, marginal `17.23x`
- `bernouilli`: Amp `0.61x`, marginal `17.12x`
- `para`: Amp `0.62x`, marginal `16.78x`
- `ansi`: Amp `0.79x`, marginal `16.75x`
- `knights`: Amp `0.86x`, marginal `16.55x`
- `hartel/listcopy`: Amp `0.67x`, marginal `15.30x`
- `fem`: Amp `0.53x`, marginal `14.66x`

<details>
<summary><strong>All paired multi-speed NoFib benchmarks (114)</strong></summary>

| Benchmark | fast (nat/jvm/ratio) | norm (nat/jvm/ratio) | slow (nat/jvm/ratio) | Nat Scale | JVM Scale | Amp | Marginal ΔJVM/ΔNat |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `exact-reals` | `73ms` / `2193ms` (`30.0x`) | `484ms` / `10980ms` (`22.7x`) | `2419ms` / `99686ms` (`41.2x`) | `33.05x` | `45.46x` | `1.38x` | **`41.56x`** |
| `simple` | `88ms` / `5026ms` (`57.0x`) | `920ms` / `33246ms` (`36.1x`) | — | `10.43x` | `6.61x` | `0.63x` | **`33.93x`** |
| `puzzle` | `119ms` / `4665ms` (`39.2x`) | `739ms` / `24882ms` (`33.7x`) | — | `6.22x` | `5.33x` | `0.86x` | **`32.60x`** |
| `sphere` | `144ms` / `4192ms` (`29.1x`) | `694ms` / `17034ms` (`24.5x`) | `4147ms` / `86876ms` (`20.9x`) | `28.82x` | `20.72x` | `0.72x` | **`20.66x`** |
| `cryptarithm1` | `233ms` / `5114ms` (`21.9x`) | `590ms` / `11350ms` (`19.2x`) | `2792ms` / `51994ms` (`18.6x`) | `11.97x` | `10.17x` | `0.85x` | **`18.32x`** |
| `fluid` | `72ms` / `3976ms` (`55.1x`) | `454ms` / `12444ms` (`27.4x`) | `2177ms` / `42495ms` (`19.5x`) | `30.17x` | `10.69x` | `0.35x` | **`18.30x`** |
| `integrate` | `76ms` / `2170ms` (`28.6x`) | `479ms` / `9388ms` (`19.6x`) | — | `6.32x` | `4.33x` | `0.68x` | **`17.91x`** |
| `scs` | `149ms` / `3188ms` (`21.5x`) | `454ms` / `8940ms` (`19.7x`) | `1922ms` / `34807ms` (`18.1x`) | `12.94x` | `10.92x` | `0.84x` | **`17.82x`** |
| `mkhprog` | `111ms` / `2844ms` (`25.6x`) | `825ms` / `15132ms` (`18.3x`) | `3800ms` / `66427ms` (`17.5x`) | `34.20x` | `23.36x` | `0.68x` | **`17.23x`** |
| `bernouilli` | `64ms` / `1829ms` (`28.8x`) | `468ms` / `8369ms` (`17.9x`) | `2398ms` / `41805ms` (`17.4x`) | `37.76x` | `22.85x` | `0.61x` | **`17.12x`** |
| `para` | `120ms` / `3315ms` (`27.6x`) | `660ms` / `11802ms` (`17.9x`) | `3170ms` / `54474ms` (`17.2x`) | `26.38x` | `16.43x` | `0.62x` | **`16.78x`** |
| `ansi` | `107ms` / `2456ms` (`22.9x`) | `528ms` / `9506ms` (`18.0x`) | — | `4.92x` | `3.87x` | `0.79x` | **`16.75x`** |
| `knights` | `143ms` / `2765ms` (`19.3x`) | `1265ms` / `18771ms` (`14.8x`) | `4699ms` / `78149ms` (`16.6x`) | `32.80x` | `28.26x` | `0.86x` | **`16.55x`** |
| `hartel/listcopy` | `86ms` / `2000ms` (`23.2x`) | `588ms` / `9632ms` (`16.4x`) | `2795ms` / `43445ms` (`15.5x`) | `32.38x` | `21.73x` | `0.67x` | **`15.30x`** |
| `fem` | `138ms` / `4049ms` (`29.3x`) | `559ms` / `10096ms` (`18.1x`) | `2675ms` / `41223ms` (`15.4x`) | `19.33x` | `10.18x` | `0.53x` | **`14.66x`** |
| `rewrite` | `75ms` / `2549ms` (`33.9x`) | `539ms` / `8302ms` (`15.4x`) | `2466ms` / `37246ms` (`15.1x`) | `32.77x` | `14.61x` | `0.45x` | **`14.52x`** |
| `veritas` | `142ms` / `3025ms` (`21.3x`) | `469ms` / `9348ms` (`19.9x`) | `2240ms` / `33407ms` (`14.9x`) | `15.76x` | `11.04x` | `0.70x` | **`14.48x`** |
| `hartel/listcompr` | `84ms` / `2031ms` (`24.2x`) | `523ms` / `7934ms` (`15.2x`) | `2509ms` / `36506ms` (`14.6x`) | `29.93x` | `17.97x` | `0.60x` | **`14.22x`** |
| `calendar` | `88ms` / `2185ms` (`24.8x`) | `571ms` / `9074ms` (`15.9x`) | `2749ms` / `39983ms` (`14.5x`) | `31.26x` | `18.30x` | `0.59x` | **`14.20x`** |
| `pidigits` | `81ms` / `1823ms` (`22.6x`) | `512ms` / `7961ms` (`15.5x`) | `2044ms` / `29237ms` (`14.3x`) | `25.36x` | `16.04x` | `0.63x` | **`13.96x`** |
| `hartel/nucleic2` | `95ms` / `3458ms` (`36.5x`) | `470ms` / `8219ms` (`17.5x`) | `2257ms` / `33310ms` (`14.8x`) | `23.83x` | `9.63x` | `0.40x` | **`13.81x`** |
| `hartel/sched` | `79ms` / `2457ms` (`30.9x`) | `606ms` / `8864ms` (`14.6x`) | `2911ms` / `41130ms` (`14.1x`) | `36.63x` | `16.74x` | `0.46x` | **`13.66x`** |
| `hidden` | `91ms` / `3550ms` (`39.0x`) | `754ms` / `13610ms` (`18.1x`) | `2885ms` / `41348ms` (`14.3x`) | `31.65x` | `11.65x` | `0.37x` | **`13.53x`** |
| `hartel/parstof` | `100ms` / `2946ms` (`29.6x`) | `559ms` / `9324ms` (`16.7x`) | `2701ms` / `37882ms` (`14.0x`) | `27.14x` | `12.86x` | `0.47x` | **`13.43x`** |
| `n-body` | `77ms` / `1599ms` (`20.8x`) | `464ms` / `6415ms` (`13.8x`) | `2227ms` / `30305ms` (`13.6x`) | `28.91x` | `18.96x` | `0.66x` | **`13.35x`** |
| `banner` | `90ms` / `2213ms` (`24.6x`) | `670ms` / `9874ms` (`14.7x`) | — | `7.45x` | `4.46x` | `0.60x` | **`13.20x`** |
| `reptile` | `86ms` / `1772ms` (`20.6x`) | `424ms` / `6348ms` (`15.0x`) | `1902ms` / `25336ms` (`13.3x`) | `22.10x` | `14.30x` | `0.65x` | **`12.98x`** |
| `anna` | `97ms` / `4962ms` (`50.9x`) | `844ms` / `18407ms` (`21.8x`) | `4325ms` / `59193ms` (`13.7x`) | `44.39x` | `11.93x` | `0.27x` | **`12.83x`** |
| `boyer` | `166ms` / `3025ms` (`18.2x`) | `675ms` / `9430ms` (`14.0x`) | `3245ms` / `41741ms` (`12.9x`) | `19.52x` | `13.80x` | `0.71x` | **`12.58x`** |
| `eliza` | `93ms` / `2406ms` (`26.0x`) | `649ms` / `9314ms` (`14.4x`) | `3121ms` / `40386ms` (`12.9x`) | `33.67x` | `16.78x` | `0.50x` | **`12.54x`** |
| `cacheprof` | `144ms` / `3342ms` (`23.3x`) | `544ms` / `9350ms` (`17.2x`) | `3021ms` / `39352ms` (`13.0x`) | `21.02x` | `11.78x` | `0.56x` | **`12.51x`** |
| `fish` | `85ms` / `2063ms` (`24.1x`) | `574ms` / `8137ms` (`14.2x`) | `2735ms` / `35158ms` (`12.9x`) | `32.01x` | `17.04x` | `0.53x` | **`12.49x`** |
| `gcd` | `90ms` / `1750ms` (`19.4x`) | `559ms` / `7323ms` (`13.1x`) | `2866ms` / `36288ms` (`12.7x`) | `31.75x` | `20.73x` | `0.65x` | **`12.44x`** |
| `prolog` | `129ms` / `2911ms` (`22.6x`) | `543ms` / `7838ms` (`14.4x`) | `2314ms` / `29725ms` (`12.8x`) | `18.00x` | `10.21x` | `0.57x` | **`12.27x`** |
| `mate` | `104ms` / `2212ms` (`21.3x`) | `1130ms` / `17155ms` (`15.2x`) | `2149ms` / `27160ms` (`12.6x`) | `20.67x` | `12.28x` | `0.59x` | **`12.20x`** |
| `awards` | `104ms` / `2666ms` (`25.7x`) | `755ms` / `10115ms` (`13.4x`) | `3644ms` / `44663ms` (`12.3x`) | `35.09x` | `16.76x` | `0.48x` | **`11.86x`** |
| `parser` | `87ms` / `2576ms` (`29.5x`) | `484ms` / `7981ms` (`16.5x`) | `3168ms` / `38603ms` (`12.2x`) | `36.26x` | `14.99x` | `0.41x` | **`11.70x`** |
| `expert` | `89ms` / `2580ms` (`28.9x`) | `574ms` / `8603ms` (`15.0x`) | `2746ms` / `32723ms` (`11.9x`) | `30.77x` | `12.69x` | `0.41x` | **`11.35x`** |
| `dom-lt` | `147ms` / `4525ms` (`30.8x`) | `886ms` / `12820ms` (`14.5x`) | `4275ms` / `51134ms` (`12.0x`) | `29.14x` | `11.30x` | `0.39x` | **`11.29x`** |
| `gg` | `71ms` / `2403ms` (`33.9x`) | `424ms` / `6611ms` (`15.6x`) | `1681ms` / `20334ms` (`12.1x`) | `23.71x` | `8.46x` | `0.36x` | **`11.13x`** |
| `grep` | `82ms` / `2174ms` (`26.5x`) | `617ms` / `7831ms` (`12.7x`) | `2853ms` / `32624ms` (`11.4x`) | `34.81x` | `15.01x` | `0.43x` | **`10.99x`** |
| `lcss` | `104ms` / `2904ms` (`27.8x`) | `709ms` / `10527ms` (`14.8x`) | `1849ms` / `22038ms` (`11.9x`) | `17.71x` | `7.59x` | `0.43x` | **`10.97x`** |
| `life` | `65ms` / `2011ms` (`31.1x`) | `783ms` / `9941ms` (`12.7x`) | `3199ms` / `36138ms` (`11.3x`) | `49.46x` | `17.97x` | `0.36x` | **`10.89x`** |
| `boyer2` | `101ms` / `2292ms` (`22.8x`) | `754ms` / `9453ms` (`12.5x`) | `3664ms` / `40592ms` (`11.1x`) | `36.43x` | `17.71x` | `0.49x` | **`10.75x`** |
| `hartel/ida` | `99ms` / `2723ms` (`27.6x`) | `858ms` / `10443ms` (`12.2x`) | `4181ms` / `46049ms` (`11.0x`) | `42.31x` | `16.91x` | `0.40x` | **`10.61x`** |
| `cryptarithm2` | `109ms` / `2327ms` (`21.4x`) | `770ms` / `9168ms` (`11.9x`) | `3712ms` / `40017ms` (`10.8x`) | `34.10x` | `17.20x` | `0.50x` | **`10.46x`** |
| `primes` | `92ms` / `2257ms` (`24.4x`) | `481ms` / `7068ms` (`14.7x`) | `2223ms` / `24516ms` (`11.0x`) | `24.06x` | `10.86x` | `0.45x` | **`10.45x`** |
| `gamteb` | `106ms` / `3042ms` (`28.7x`) | `814ms` / `10238ms` (`12.6x`) | `3933ms` / `42857ms` (`10.9x`) | `37.05x` | `14.09x` | `0.38x` | **`10.40x`** |
| `cse` | `88ms` / `1933ms` (`22.0x`) | `634ms` / `7354ms` (`11.6x`) | `3046ms` / `32223ms` (`10.6x`) | `34.72x` | `16.67x` | `0.48x` | **`10.24x`** |
| `hartel/genfft` | `75ms` / `1944ms` (`26.0x`) | `797ms` / `10090ms` (`12.7x`) | `4816ms` / `49731ms` (`10.3x`) | `64.32x` | `25.59x` | `0.40x` | **`10.08x`** |
| `hartel/transform` | `110ms` / `2732ms` (`24.9x`) | `634ms` / `8340ms` (`13.2x`) | `3034ms` / `32114ms` (`10.6x`) | `27.65x` | `11.75x` | `0.43x` | **`10.05x`** |
| `clausify` | `106ms` / `2064ms` (`19.4x`) | `585ms` / `6589ms` (`11.3x`) | `2780ms` / `28660ms` (`10.3x`) | `26.14x` | `13.88x` | `0.53x` | **`9.95x`** |
| `lambda` | `87ms` / `1954ms` (`22.5x`) | `659ms` / `8646ms` (`13.1x`) | `3201ms` / `32678ms` (`10.2x`) | `36.85x` | `16.72x` | `0.45x` | **`9.87x`** |
| `sorting` | `101ms` / `2532ms` (`25.0x`) | `814ms` / `9118ms` (`11.2x`) | `3931ms` / `38457ms` (`9.78x`) | `38.87x` | `15.19x` | `0.39x` | **`9.38x`** |
| `constraints` | `251ms` / `4567ms` (`18.2x`) | `870ms` / `9753ms` (`11.2x`) | `3814ms` / `37933ms` (`9.95x`) | `15.22x` | `8.31x` | `0.55x` | **`9.36x`** |
| `hartel/wave4main` | `93ms` / `2598ms` (`27.8x`) | `528ms` / `6835ms` (`12.9x`) | `2714ms` / `25806ms` (`9.51x`) | `29.03x` | `9.93x` | `0.34x` | **`8.86x`** |
| `cichelli` | `164ms` / `2055ms` (`12.5x`) | `844ms` / `8033ms` (`9.52x`) | `4143ms` / `36189ms` (`8.73x`) | `25.23x` | `17.61x` | `0.70x` | **`8.58x`** |
| `lift` | `85ms` / `2544ms` (`29.9x`) | `574ms` / `6815ms` (`11.9x`) | `2776ms` / `25172ms` (`9.07x`) | `32.62x` | `9.89x` | `0.30x` | **`8.41x`** |
| `compress` | `130ms` / `2154ms` (`16.6x`) | `514ms` / `5291ms` (`10.3x`) | `1800ms` / `16193ms` (`8.99x`) | `13.84x` | `7.52x` | `0.54x` | **`8.41x`** |
| `primetest` | `77ms` / `1647ms` (`21.5x`) | `545ms` / `5580ms` (`10.2x`) | `2615ms` / `22955ms` (`8.78x`) | `34.17x` | `13.94x` | `0.41x` | **`8.40x`** |
| `hartel/typecheck` | `112ms` / `2396ms` (`21.4x`) | `679ms` / `7358ms` (`10.8x`) | `3245ms` / `28643ms` (`8.83x`) | `28.94x` | `11.95x` | `0.41x` | **`8.38x`** |
| `hartel/comp_lab_zift` | `151ms` / `2467ms` (`16.4x`) | `903ms` / `8438ms` (`9.35x`) | `4699ms` / `40301ms` (`8.58x`) | `31.22x` | `16.34x` | `0.52x` | **`8.32x`** |
| `integer` | `107ms` / `1775ms` (`16.6x`) | `544ms` / `5374ms` (`9.88x`) | `2570ms` / `21871ms` (`8.51x`) | `24.07x` | `12.32x` | `0.51x` | **`8.16x`** |
| `digits-of-e2` | `111ms` / `2351ms` (`21.2x`) | `453ms` / `4997ms` (`11.0x`) | `2014ms` / `17674ms` (`8.78x`) | `18.13x` | `7.52x` | `0.41x` | **`8.05x`** |
| `linear` | `116ms` / `3107ms` (`26.7x`) | `963ms` / `10629ms` (`11.0x`) | `3794ms` / `32694ms` (`8.62x`) | `32.62x` | `10.52x` | `0.32x` | **`8.05x`** |
| `power` | `78ms` / `1982ms` (`25.4x`) | `513ms` / `6031ms` (`11.7x`) | `2011ms` / `17046ms` (`8.48x`) | `25.77x` | `8.60x` | `0.33x` | **`7.79x`** |
| `hpg` | `140ms` / `3291ms` (`23.4x`) | `559ms` / `7336ms` (`13.1x`) | `2835ms` / `24292ms` (`8.57x`) | `20.20x` | `7.38x` | `0.37x` | **`7.79x`** |
| `circsim` | `178ms` / `3032ms` (`17.0x`) | `840ms` / `8864ms` (`10.5x`) | `4560ms` / `36585ms` (`8.02x`) | `25.55x` | `12.07x` | `0.47x` | **`7.66x`** |
| `fulsom` | `96ms` / `2448ms` (`25.4x`) | `288ms` / `4377ms` (`15.2x`) | `1475ms` / `12588ms` (`8.54x`) | `15.30x` | `5.14x` | `0.34x` | **`7.36x`** |
| `fibheaps` | `173ms` / `2909ms` (`16.8x`) | `964ms` / `9131ms` (`9.47x`) | `5363ms` / `40206ms` (`7.50x`) | `30.93x` | `13.82x` | `0.45x` | **`7.19x`** |
| `rsa` | `140ms` / `1959ms` (`14.0x`) | `1195ms` / `9504ms` (`7.95x`) | `6108ms` / `44654ms` (`7.31x`) | `43.77x` | `22.80x` | `0.52x` | **`7.15x`** |
| `k-nucleotide` | `157ms` / `2438ms` (`15.5x`) | `785ms` / `7008ms` (`8.92x`) | `3627ms` / `26572ms` (`7.33x`) | `23.10x` | `10.90x` | `0.47x` | **`6.95x`** |
| `hartel/wang` | `92ms` / `2389ms` (`26.1x`) | `784ms` / `8096ms` (`10.3x`) | `3096ms` / `23148ms` (`7.48x`) | `33.76x` | `9.69x` | `0.29x` | **`6.91x`** |
| `infer` | `79ms` / `2441ms` (`30.7x`) | `679ms` / `6705ms` (`9.88x`) | `2631ms` / `20072ms` (`7.63x`) | `33.10x` | `8.22x` | `0.25x` | **`6.91x`** |
| `wheel-sieve2` | `85ms` / `1863ms` (`21.8x`) | `468ms` / `5064ms` (`10.8x`) | `2209ms` / `16476ms` (`7.46x`) | `25.90x` | `8.85x` | `0.34x` | **`6.88x`** |
| `minimax` | `136ms` / `2295ms` (`16.9x`) | `991ms` / `8155ms` (`8.23x`) | `4844ms` / `34625ms` (`7.15x`) | `35.62x` | `15.08x` | `0.42x` | **`6.87x`** |
| `hartel/solid` | `169ms` / `2729ms` (`16.2x`) | `630ms` / `6591ms` (`10.5x`) | `3522ms` / `25466ms` (`7.23x`) | `20.90x` | `9.33x` | `0.45x` | **`6.78x`** |
| `pic` | `95ms` / `3070ms` (`32.2x`) | `363ms` / `6073ms` (`16.7x`) | `2165ms` / `16310ms` (`7.53x`) | `22.71x` | `5.31x` | `0.23x` | **`6.40x`** |
| `atom` | `154ms` / `1895ms` (`12.3x`) | `558ms` / `4625ms` (`8.29x`) | `1560ms` / `9872ms` (`6.33x`) | `10.11x` | `5.21x` | `0.52x` | **`5.67x`** |
| `symalg` | `87ms` / `1953ms` (`22.5x`) | `675ms` / `4973ms` (`7.37x`) | `2735ms` / `16842ms` (`6.16x`) | `31.47x` | `8.62x` | `0.27x` | **`5.62x`** |
| `mandel` | `76ms` / `1710ms` (`22.4x`) | `469ms` / `3900ms` (`8.31x`) | `2225ms` / `13740ms` (`6.18x`) | `29.10x` | `8.04x` | `0.28x` | **`5.60x`** |
| `compress2` | `107ms` / `2119ms` (`19.7x`) | `574ms` / `5261ms` (`9.17x`) | `2401ms` / `14868ms` (`6.19x`) | `22.35x` | `7.01x` | `0.31x` | **`5.56x`** |
| `hartel/event` | `94ms` / `2079ms` (`22.0x`) | `799ms` / `7293ms` (`9.13x`) | `5499ms` / `31582ms` (`5.74x`) | `58.28x` | `15.19x` | `0.26x` | **`5.46x`** |
| `bspt` | `143ms` / `1952ms` (`13.6x`) | `1170ms` / `6879ms` (`5.88x`) | `5678ms` / `28296ms` (`4.98x`) | `39.69x` | `14.50x` | `0.37x` | **`4.76x`** |
| `exp3_8` | `120ms` / `1444ms` (`12.1x`) | `810ms` / `4590ms` (`5.66x`) | `803ms` / `4586ms` (`5.71x`) | `6.71x` | `3.18x` | `0.47x` | **`4.60x`** |
| `queens` | `251ms` / `2103ms` (`8.36x`) | `1324ms` / `6798ms` (`5.13x`) | `8528ms` / `39112ms` (`4.59x`) | `33.92x` | `18.60x` | `0.55x` | **`4.47x`** |
| `spectral-norm` | `124ms` / `1448ms` (`11.6x`) | `994ms` / `5229ms` (`5.26x`) | `5617ms` / `25063ms` (`4.46x`) | `45.14x` | `17.31x` | `0.38x` | **`4.30x`** |
| `multiplier` | `91ms` / `1902ms` (`20.8x`) | `676ms` / `4807ms` (`7.11x`) | `1880ms` / `8764ms` (`4.66x`) | `20.55x` | `4.61x` | `0.22x` | **`3.84x`** |
| `hartel/fft` | `71ms` / `2122ms` (`30.0x`) | `255ms` / `3506ms` (`13.8x`) | `2438ms` / `10771ms` (`4.42x`) | `34.46x` | `5.08x` | `0.15x` | **`3.65x`** |
| `fft2` | `101ms` / `2144ms` (`21.3x`) | `994ms` / `5584ms` (`5.62x`) | `4911ms` / `19312ms` (`3.93x`) | `48.82x` | `9.01x` | `0.18x` | **`3.57x`** |
| `digits-of-e1` | `94ms` / `1509ms` (`16.1x`) | `394ms` / `2522ms` (`6.40x`) | `1685ms` / `6704ms` (`3.98x`) | `17.97x` | `4.44x` | `0.25x` | **`3.26x`** |
| `paraffins` | `70ms` / `2565ms` (`36.8x`) | `589ms` / `5518ms` (`9.38x`) | `2495ms` / `10371ms` (`4.16x`) | `35.79x` | `4.04x` | `0.11x` | **`3.22x`** |
| `kahan` | `115ms` / `1141ms` (`9.90x`) | `843ms` / `2815ms` (`3.34x`) | `4086ms` / `10152ms` (`2.48x`) | `35.43x` | `8.89x` | `0.25x` | **`2.27x`** |
| `x2n1` | `102ms` / `1121ms` (`11.0x`) | `619ms` / `2104ms` (`3.40x`) | `2307ms` / `5541ms` (`2.40x`) | `22.71x` | `4.94x` | `0.22x` | **`2.00x`** |
| `mandel2` | `30ms` / `983ms` (`32.8x`) | `63ms` / `1108ms` (`17.5x`) | `228ms` / `1342ms` (`5.88x`) | `7.61x` | `1.36x` | `0.18x` | **`1.81x`** |
| `wheel-sieve1` | `165ms` / `1578ms` (`9.55x`) | `559ms` / `2235ms` (`4.00x`) | `2675ms` / `6090ms` (`2.28x`) | `16.18x` | `3.86x` | `0.24x` | **`1.80x`** |
| `treejoin` | `155ms` / `1866ms` (`12.0x`) | `1460ms` / `4631ms` (`3.17x`) | `7075ms` / `14078ms` (`1.99x`) | `45.69x` | `7.55x` | `0.17x` | **`1.76x`** |
| `binary-trees` | `86ms` / `1204ms` (`13.9x`) | `932ms` / `2823ms` (`3.03x`) | `2665ms` / `5648ms` (`2.12x`) | `30.81x` | `4.69x` | `0.15x` | **`1.72x`** |
| `gen_regexps` | `142ms` / `1358ms` (`9.57x`) | `1459ms` / `2519ms` (`1.73x`) | `7284ms` / `8827ms` (`1.21x`) | `51.30x` | `6.50x` | `0.13x` | **`1.05x`** |
| `rfib` | `88ms` / `1060ms` (`12.1x`) | `591ms` / `1482ms` (`2.51x`) | `2389ms` / `3110ms` (`1.30x`) | `27.19x` | `2.94x` | `0.11x` | **`0.89x`** |
| `tak` | `97ms` / `1015ms` (`10.5x`) | `890ms` / `1408ms` (`1.58x`) | `4125ms` / `3055ms` (`0.74x`) | `42.66x` | `3.01x` | `0.07x` | **`0.51x`** |
| `scc` | `49ms` / `969ms` (`19.9x`) | `34ms` / `865ms` (`25.6x`) | `33ms` / `856ms` (`25.9x`) | `0.68x` | `0.88x` | `1.30x` | — |
| `eff/VSD` | `57ms` / `771ms` (`13.5x`) | `48ms` / `789ms` (`16.5x`) | `47ms` / `790ms` (`16.7x`) | `0.83x` | `1.03x` | `1.24x` | — |
| `last-piece` | `301ms` / `4150ms` (`13.8x`) | `244ms` / `3748ms` (`15.4x`) | `245ms` / `3807ms` (`15.6x`) | `0.81x` | `0.92x` | `1.13x` | — |
| `eff/VSM` | `724ms` / `860ms` (`1.19x`) | `694ms` / `885ms` (`1.27x`) | `679ms` / `888ms` (`1.31x`) | `0.94x` | `1.03x` | `1.10x` | — |
| `eff/S` | `465ms` / `1484ms` (`3.19x`) | `410ms` / `1429ms` (`3.49x`) | `410ms` / `1431ms` (`3.49x`) | `0.88x` | `0.96x` | `1.09x` | — |
| `eff/VS` | `712ms` / `1121ms` (`1.58x`) | `679ms` / `1146ms` (`1.69x`) | `679ms` / `1132ms` (`1.67x`) | `0.95x` | `1.01x` | `1.06x` | — |
| `eff/CS` | `346ms` / `874ms` (`2.52x`) | `334ms` / `877ms` (`2.63x`) | `335ms` / `876ms` (`2.62x`) | `0.97x` | `1.00x` | `1.04x` | — |
| `eff/FS` | `256ms` / `4295ms` (`16.8x`) | `227ms` / `3913ms` (`17.3x`) | `229ms` / `3972ms` (`17.3x`) | `0.89x` | `0.92x` | `1.03x` | — |
| `eff/CSD` | `334ms` / `4544ms` (`13.6x`) | `320ms` / `4128ms` (`12.9x`) | `314ms` / `4124ms` (`13.1x`) | `0.94x` | `0.91x` | `0.96x` | — |
| `pretty` | `30ms` / `842ms` (`27.7x`) | `33ms` / `867ms` (`25.9x`) | `33ms` / `866ms` (`26.3x`) | `1.09x` | `1.03x` | `0.95x` | — |
| `fasta` | `89ms` / `1957ms` (`22.0x`) | — | — | — | — | — | — |
| `maillist` | `531ms` / `4206ms` (`7.93x`) | — | — | — | — | — | — |
| `reverse-complement` | `132ms` / `3178ms` (`24.1x`) | — | — | — | — | — | — |

</details>



## NoFib input-size / time scaling (fast · norm · slow)

Throughput is `input_size / ms` (higher is better). Times are warm means; ratios are `target / native`.

### NoFib · fast

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 18 | 0.132 | 0.384 | 0.622 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 136 |
| fibheaps | 20 | 0.000601 | 0.00382 | 0.00283 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.33e+04 |
| queens | 10 | 9.61 | 39.1 | 45.2 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.04 |
| primes | 100 | 0.00972 | 0.0628 | 0.0457 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.03e+04 |
| wheel-sieve1 | 1000 | 0.0761 | 0.275 | 0.358 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.31e+04 |
| bernoulli | 10 | 0.000125 | 0.000767 | 0.000588 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 8e+04 |
| digits-of-e1 | 10 | 0.123 | 0.527 | 0.581 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 81 |
| integrate | 1000 | 0.013 | 0.0807 | 0.0612 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 7.68e+04 |
| exp3_8 | 8 | 0.000224 | 0.000878 | 0.00105 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.57e+04 |
| gen_regexps | 16 | 0.336 | 1.17 | 1.58 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 47.6 |
| paraffins | 10 | 0.000622 | 0.00431 | 0.00293 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.61e+04 |
| spectral-norm | 50 | 5.79 | 25.1 | 27.3 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 8.63 |

### NoFib · norm

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 24 | 5.23 | 15.2 | 24.6 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 4.58 |
| fibheaps | 10000 | 3.3 | 21 | 15.5 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.03e+03 |
| queens | 11 | 50.5 | 205 | 238 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.218 |
| primes | 1000 | 0.177 | 1.14 | 0.83 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 5.66e+03 |
| wheel-sieve1 | 10000 | 1.65 | 5.98 | 7.77 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 6.05e+03 |
| bernoulli | 20 | 0.00019 | 0.00117 | 0.000894 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.05e+05 |
| digits-of-e1 | 100 | 34 | 145 | 160 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 2.94 |
| integrate | 10000 | 0.129 | 0.803 | 0.609 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 7.72e+04 |
| exp3_8 | 800 | 0.0201 | 0.0787 | 0.0944 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.98e+04 |
| gen_regexps | 20 | 5.51 | 19.2 | 25.9 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.63 |
| paraffins | 100 | 0.0127 | 0.0881 | 0.0598 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 7.86e+03 |
| spectral-norm | 150 | 163 | 705 | 766 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.921 |

### NoFib · slow

| program | input_size | Native ms | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best input/ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 27 | 33.8 | 98.1 | 159 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.8 |
| fibheaps | 100000 | 306 | 1.94e+03 | 1.44e+03 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 327 |
| queens | 12 | 299 | 1.21e+03 | 1.41e+03 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.0401 |
| primes | 5000 | 1.48 | 9.55 | 6.95 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 3.39e+03 |
| wheel-sieve1 | 100000 | 33.7 | 122 | 159 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 2.97e+03 |
| bernoulli | 30 | 0.000304 | 0.00187 | 0.00143 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 9.87e+04 |
| digits-of-e1 | 300 | 968 | 4.13e+03 | 4.55e+03 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.31 |
| integrate | 100000 | 1.25 | 7.77 | 5.9 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 7.98e+04 |
| exp3_8 | 8000 | 0.899 | 3.52 | 4.23 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 8.9e+03 |
| gen_regexps | 24 | 88.5 | 309 | 416 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.271 |
| paraffins | 1000 | 0.732 | 5.07 | 3.44 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 1.37e+03 |
| spectral-norm | 300 | 1.24e+03 | 5.36e+03 | 5.83e+03 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | Native (ghc -O2) 0.242 |



## Multi-backend summary (shared 1.00x native baseline)

| Snapshot | Temurin warm | GraalVM warm | CoreCLR 10 warm | CoreCLR 10 cold | R2R cold | NativeAOT warm | LLVM Phase B warm | Wasmtime 47 warm |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-20-post-wave29s-darwin3` | 1.32x (35/39) | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave35h-darwin4` | 1.28x (35/39) | 1.44x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave35i-darwin4` | 1.27x (35/39) | 1.50x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave36-w29ag-darwin3` | 1.25x (35/39) | 1.41x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave37-darwin4` | 1.28x (35/39) | 1.36x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave38-darwin4` | 1.27x (35/39) | 1.34x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave39-darwin4` | 1.18x (35/39) | 1.23x (35/39) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |

## Matched-cells head-to-head (`2026-11-24-post-wave39-darwin4`)

Each backend's geomean over the exact intersection of 35 cells resolved on every backend below (`log10(Target/Native) == 0.0` is parity).

| Backend | Overall geomean | Matched geomean | Matched cells | Resolved cells |
| --- | --- | --- | --- | --- |
| Temurin 25 | 1.18x | 1.18x | 35 | 35 |
| GraalVM 25 | 1.23x | 1.23x | 35 | 35 |
| CoreCLR 10 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |
| CoreCLR 10 R2R | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |
| NativeAOT | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |
| LLVM Phase B | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |
| Wasmtime 47 | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |

## Quarantined Synthetic-Kernel Archive (Non-Head-to-Head — INV-TEST-004)

Hand-emitted synthetic kernel corpora are NEVER head-to-head `.hs`-compiler ratios. They are quarantined here until `run_canonical_multibackend.py` pairs real canonical `.hs` cells with identical argv and byte-identical stdout (INV-TEST-004).

### `2026-11-20-post-wave29s-darwin3`

- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.42x over 8/39 cells (non-comparable synthetic kernels)
  - archived cold geomean n/a over 0/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.50x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-23-post-wave35h-darwin4`

- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.42x over 8/39 cells (non-comparable synthetic kernels)
  - archived cold geomean n/a over 0/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.50x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-23-post-wave35i-darwin4`

- `clr_net10`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.61x over 22/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.78x over 22/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `clr_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 1.44x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.15x over 24/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.16x over 24/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.20x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.13x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_wasmtime47`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.23x over 19/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.36x over 19/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-23-post-wave36-w29ag-darwin3`

- `clr_net10`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.61x over 22/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.78x over 22/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `clr_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 1.44x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.15x over 24/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.16x over 24/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.20x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.13x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_wasmtime47`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.23x over 19/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.36x over 19/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-24-post-wave37-darwin4`

- `clr_net10`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.79x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 1.32x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `clr_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 1.44x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.21x over 35/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.20x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.20x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.13x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_wasmtime47`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.53x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.42x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-24-post-wave38-darwin4`

- `clr_net10`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 1.12x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 1.74x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `clr_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 1.53x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.06x over 35/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.19x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.01x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.15x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_wasmtime47`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.46x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.38x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)

### `2026-11-24-post-wave39-darwin4`

- `clr_net10`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 1.12x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 1.74x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `clr_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 1.53x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.79x over 35/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.31x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `llvm_phaseb_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.38x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_nofib_summary`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived NoFib 12/12 passed, geomean 0.15x (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)
- `wasmgc_wasmtime47`: n/a (pending canonical .hs compile — INV-TEST-004)
  - archived warm geomean 0.46x over 39/39 cells (non-comparable synthetic kernels)
  - archived cold geomean 0.38x over 39/39 cells (non-comparable synthetic kernels)
  - quarantine reason: INV-TEST-004 retroactive quarantine: pre-canonical snapshot without provenance_mode == 'canonical-hs-pipeline' and a valid canonical_source_sha256; moved from live head-to-head fields into synthetic_kernel_archive (never rendered head-to-head)



## Isolated & Feature-Toggle A/B Experiments

_Standalone paired A/B runs (baseline flags off vs a single feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` flags cells the experiment arm unilaterally dropped; `⚠ native drift >2%` flags native-denominator drift._

| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Reconsider when | Key Cell Deltas / Notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `iso-01-scalar-return-abi` | ISO-01 · Scalar Product/Sum Return ABI (`-Dghcjvm.codegen.scalarReturnAbi=true`) | `d75ab3334` | 14.4x → 15.2x (+5.4%) | 14.4x → 15.1x (+4.4%) | 27.3x → 31.7x (+16.0%) | 34.7x → 39.0x (+12.3%) | **OPT-IN** | Single-scalar static returns promoted via Wave 23 `$unboxed`; reconsider multi-slot / unboxed-sum returns in Wave 30 (`-O2` cross-JAR unfoldings) and Wave 33 (Valhalla `value class` carriers). | `tail-sum:int64` -8.6% · `bspt` +35.9%; Speeds up `tail-sum:int64` (`-8.4%`), but polymorphic return guards bloat mixed callers (`rb-tree-map`, `json-parse-render`); superseded by Wave 23 static `$unboxed` sibling workers. |
| `iso-02a-bounded-direct-tail` | ISO-02a · Depth-Bounded Direct Cross-Function Tail Calls (`-Dghcjvm.codegen.boundedDirectTail=true`, `tailBudget=24`) | `5fa39064d` | 14.4x → 14.0x (-2.9%) | 14.4x → 13.9x (-3.9%) | 27.3x → 26.6x (-2.5%) | 34.7x → 34.3x (-1.1%) | **PROMOTE** | Promoted to default (Wave 22A); re-tune `tailBudget=24` only if `JstgOpt` `LambdaLiftPass` + `$jvmDirect` materially alters residual cross-function call depth. | `tail-sum:int64` -17.5% · `sorting` +3.4%; Across-the-board winner: `tail-sum:int64` `-17.5%`, `json-parse-render` `-5.2%`, `rewrite` `-8.5%` (faster on 9/10 NoFib); queued for Wave 22A promotion. |
| `iso-02b-immediate-return-cont` | ISO-02b · Immediate-Return Continuation Bypass (`-Dghcjvm.codegen.immediateReturnCont=true`) | `da9504d2b` | 1.39x → 1.38x (-0.2% ratio, -0.2% JVM) · shared native | 1.38x → 1.39x (+0.2% ratio, +0.1% JVM) · shared native | 27.3x → 28.5x (+4.4%) | 34.7x → 36.7x (+5.7%) | **OPT-IN** | Reconsider after Wave 28–29 `JstgOpt` passes shrink caller bytecode, scoped strictly to tiny leaf scrutinees that stay below HotSpot C2 inline budgets. | `rewrite` -16.0% · `symalg` +11.7%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, compiler_java_opts + 2-seed canary verified): Temurin warm -0.21% (1.387x -> 1.384x: cancel-O0 -6.5%, bytestring-builder -5.0%, bignum:arith -2.5%, tak -2.4%), GraalVM warm +0.20% (bytestring-builder -7.1%, fusion +9.1%). Kept opt-in. |
| `iso-03a-single-entry-thunk` | ISO-03a · Non-Updating `"single-entry"` One-Shot Thunks (`-Dghcjvm.codegen.singleEntryThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.3%) | 14.4x → 13.7x (-4.9%) | 27.3x → 26.8x (-2.0%) | 34.7x → 34.6x (-0.2%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if GHC demand / one-shot cardinality metadata changes. | `tail-sum:int64` -23.6% · `anna` +3.8%; Strong winner across Temurin & GraalVM: `tail-sum:int64` `-21.0%` (`-23.5%` Graal), `higher-order-pap:fusion` `-3.7%`, `nqueens` `-2.5%`, `rewrite` `-18.6%`; queued for Wave 22A promotion. |
| `iso-03b-selector-thunk` | ISO-03b · RTS `SelectorThunk` Graph Shortening (`-Dghcjvm.codegen.selectorThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.1%) | 14.4x → 13.8x (-4.3%) | 27.3x → 27.3x (+0.0%) | 34.7x → 34.7x (+0.1%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if runtime-private `Closure` / `Con` field layout changes (`INV-COMP-005`). | `tail-sum:int64` -22.2% · `bspt` +4.9%; Strong warm winner: `higher-order-pap:fusion` `-6.8%`, `tail-sum:int64` `-20.5%`, `rewrite` `-7.1%` (`-15.7%` Graal); queued for Wave 22A promotion. |
| `iso-04a-manifest-condy` | ISO-04a · CONSTANT_Dynamic Manifest Statics (-Dghcjvm.codegen.manifestCondy=true) | `8eb031009` | 12.2x → 12.2x (-0.4% ratio, -0.4% JVM) · shared native | 12.4x → 12.4x (+0.1% ratio, +0.1% JVM) · shared native | 6.63x → 6.46x (-2.5% ratio, +0.4% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `scs`, `symalg`, `veritas`) | 8.47x → 8.59x (+1.5% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`parser`, `rewrite`, `symalg`) | **PROMOTE** | Promoted into Wave 22B manifest-paired statics; reconsider bulk cross-module `CONSTANT_Dynamic` only with hot-edge filtering (avoiding Wave 23's 503k constant-pool cold tax). | `symalg` -32.5% · `parser` +21.7%; Compile-time CONSTANT_Dynamic settled manifest Con/Info descriptors (-Dghcjvm.codegen.manifestCondy=true, cafBootstrap=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, 100% -XX:AOTCache-clean): Temurin 25 warm 12.25x -> 12.20x (-0.4% ratio & JVM: unsafe-downcall -22.8%, safe-downcall -6.0%, bignum:show -4.9%, callback -4.1%, atomic-primops-cas -3.7%); GraalVM 25 warm 12.43x -> 12.44x (+0.1% GM, -0.16% total JVM: fusion -4.6%, rb-tree-map -3.8%, callback -3.2%); Temurin NoFib-13 6.63x -> 6.46x (-2.5% ratio, +0.4% JVM); GraalVM NoFib-13 -0.1% JVM (eliminating ISO-09 +57.7% load-time rewrite penalty). Promoted into Wave 22B LinkerCondyBootstrap. |
| `iso-04b-caf-bootstrap` | ISO-04b · Self-Sealing CAF MutableCallSite (-Dghcjvm.codegen.cafBootstrap=true) | `8eb031009` | 12.2x → 12.4x (+1.2% ratio, +1.1% JVM) · shared native | 12.4x → 12.4x (-0.1% ratio, -0.0% JVM) · shared native | 6.63x → 6.62x (-0.1% ratio, +0.1% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`) | 8.47x → 8.65x (+2.2% ratio, +0.3% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`, `scs`) | **OPT-IN** | Reconsider only if multi-module CLI/server workloads show `CafEntry` lookup hotness after Wave 30 cross-module specialization. | `ffi-downcall-upcall:foreignptr-finalize` -15.9% · `ffi-downcall-upcall:foreignptr-finalize` +40.9%; Self-sealing CAF MutableCallSite with batched syncAll (-Dghcjvm.codegen.cafBootstrap=true, manifestCondy=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, L4/L5 async-revert & no-<clinit> checks green): GraalVM 25 warm 12.43x -> 12.42x (-0.10% ratio, -0.05% JVM); Temurin 25 NoFib-13 6.63x -> 6.62x (-0.14% ratio, +0.14% JVM); GraalVM 25 NoFib-13 +0.32% JVM; Temurin 25 warm 12.25x -> 12.39x (+1.18% ratio, +1.11% JVM due to per-CAF MutableCallSite bootstrap + MH indirection vs statics[k] + instanceof Con peek). Retained opt-in (-Dghcjvm.codegen.cafBootstrap=true, default=false). |
| `iso-05-sealed-flat-pap` | ISO-05 Sealed Flat Pap Split (64B -> 24-32B, flat-preserving adopt + shapeTag tableswitch) | `d26c30d40` | 12.5x → 12.3x (-1.5% ratio, -1.5% JVM) · shared native | 12.6x → 12.5x (-1.0% ratio, -1.0% JVM) · shared native | 6.47x → 6.66x (+2.9% ratio, +1.0% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `symalg`) | 8.69x → 8.63x (-0.7% ratio, -0.1% JVM) · shared native · ⚠ native drift >2% (`binary-trees`, `bspt`) | **PROMOTE** | Promoted to default (Wave 26A); revisit flat-arity shapes only if >4-arg curried hot loops remain after Wave 30 specialization. | `tak:default` -28.4% · `binary-trees` +16.1%; W22C pre-benchmark fixes applied (flat-preserving Pap.adopt R1+R1->R2 / W1+W1->W2 / W1+R1->W1R1, Pap.shapeTag tableswitch avoiding TypeProfileWidth=2 megamorphism, branch-vs-W21-master comparator). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 12.50x -> 12.31x (-1.5% ratio & JVM: tak -22.6% [1.48x -> 1.15x], safe-downcall -20.1% [2.28x -> 1.82x], thread-enumerate -9.1%, unsafe-downcall -6.4%, atomic-primops-cas -4.1%, tail-sum:int64 -3.2%); GraalVM 25 warm 12.63x -> 12.50x (-1.0% ratio & JVM: foreignptr-finalize -18.0%, tak -13.0%, async -9.6%, tail-sum:int64 -4.3%); Graal NoFib-13 8.69x -> 8.63x (-0.7%); Temurin NoFib-13 +1.0% JVM. Promoted into Wave 26A (wide Con kept off). |
| `iso-06-tmc` | ISO-06 Tail Modulo Cons (dedicated Con.TmcR2 + storeStoreFence; final Con.R2.r1 restored) | `da9504d2b` | 1.39x → 1.39x (+0.4% ratio, +0.4% JVM) · shared native | 1.38x → 1.39x (+0.7% ratio, +0.7% JVM) · shared native | 6.99x → 7.06x (+1.0% ratio, -0.2% JVM) · shared native · ⚠ native drift >2% (`anna`, `rewrite`, `sorting`, `veritas`) | 9.15x → 9.09x (-0.7% ratio, -0.6% JVM) · shared native · ⚠ native drift >2% (`anna`, `parser`, `veritas`) | **OPT-IN** | Reconsider as an `opt :: MSTG -> MSTG` `TmcLoop` pass after `LambdaLiftPass` + `$jvmDirect` for strict-spine / non-fusable list builders (`++`, `mapAccumL`). | `tak:default` -8.4% · `thunk-sieve:default` +11.1%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, compiler_java_opts + 2-seed canary verified): tak -8.4% T / -6.2% G, cancel-O0 -7.0% T, bytestring-builder -6.3% T / -5.1% G; overall +0.43% T / +0.70% G. Kept opt-in for strict-spine builders. |
| `iso-07a-top-stack-cache` | ISO-07a · Scalar Top-of-Stack Ref Cache (-Dghcjvm.codegen.topStackCache=true, topR0..3) | `d7b465603` | 13.6x → 14.5x (+6.7% ratio, +6.8% JVM) · shared native · **CRASHED / INVALID** | 13.8x → 15.0x (+8.5% ratio, +8.4% JVM) · shared native · **CRASHED / INVALID** | 6.88x → 6.92x (+0.6% ratio, +0.0% JVM) · shared native · ⚠ native drift >2% (`boyer`, `parser`, `symalg`) | 8.93x → 8.86x (-0.8% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`bspt`, `parser`, `rewrite`) | **REJECT** | Do not reconsider: structurally superseded as `JstgOpt` + `ShadowFrameLowering` + `$jvmDirect` keep live loop state in real JVM locals instead of `Fiber.rs`. | **CRASHED / INVALID (`exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`)**; `stm-contended-bank:default` -14.2% · `ffi-downcall-upcall:safe-downcall` +51.0%; W22C pre-benchmark fixes applied (static final TOP_CACHE_ON, refs-only topR0..3 helpers, gated rsHighWater). Falsified on both correctness and throughput: unilateral 0/3 crashes on exception-catch-unwind:{sync,cancel-O0} (range-unwind misses cached topR slots), plus +6.7% Temurin warm (13.61x -> 14.52x) and +8.8% GraalVM warm (14.77x -> 16.07x) regression from topRCount/spillTopCache safe-point overhead; superseded by Wave 14 ShadowFrameLowering and Wave 24 $jvmDirect register locals. |
| `iso-07b-coalesced-stack-nulling` | ISO-07b · Safe-Point-Coalesced Stack Nulling (-Dghcjvm.rts.coalescedStackNulling=true) | `d7b465603` | 14.0x → 14.5x (+3.8% ratio, +3.9% JVM) · shared native | 14.2x → 14.7x (+3.7% ratio, +3.7% JVM) · shared native | 6.88x → 7.04x (+2.3% ratio, -0.5% JVM) · shared native · ⚠ native drift >2% (`anna`, `boyer`, `eff/S`, `parser`, `veritas`) | 8.93x → 8.98x (+0.6% ratio, -0.8% JVM) · shared native · ⚠ native drift >2% (`boyer`, `eff/S`, `rewrite`, `scs`, `sorting`, `veritas`) | **REJECT** | Do not reconsider: hot loops bypass `Fiber.rs` pushes via `$pureRec`/`$jvmDirect`, leaving `rsHighWater` tracking pure overhead on remaining frames. | `ffi-downcall-upcall:unsafe-downcall` -22.4% · `tail-sum:integer-tail` +26.9%; Safe-point-coalesced rs[rsp..rsHighWater] nulling (-Dghcjvm.rts.coalescedStackNulling=true vs false, Wave 22C static-final gated, 0 crashes across 34/34 warm & 13/13 NoFib): per-push rsHighWater tracking + bulk Arrays.fill at safe points regresses Temurin warm +3.8% (14.00x -> 14.54x) and GraalVM warm +3.7% (14.21x -> 14.73x) because ShadowFrameLowering + $pure/$jvmDirect already avoid stack pushes on hot loops; rejected. |
| `iso-07c-generational-zgc` | ISO-07c — JDK 25 Generational ZGC (-XX:+UseZGC) vs default G1GC | `da9504d2b` | 1.39x → 1.46x (+5.6% ratio, +8.2% JVM) · shared native | 1.38x → 1.48x (+7.3% ratio, +9.8% JVM) · shared native | 6.50x → 6.29x (-3.3% ratio, -3.7% JVM) · shared native · ⚠ native drift >2% (`parser`) | 8.23x → 8.20x (-0.3% ratio, -4.1% JVM) · shared native · ⚠ native drift >2% (`anna`, `eff/S`, `parser`, `rewrite`, `sorting`, `symalg`) | **OPT-IN** | Reconsider as default for allocation-heavy Tier-4 / `nofib/real` / server profiles once Wave 28–29 fusion & scalar passes strip short-lived boxing churn. | `tak:default` -49.1% · `ffi-downcall-upcall:unsafe-downcall` +171.2%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, 2-seed canary verified): tak -49.1% T / -42.0% G and integer-divmod -24.3% T / -23.2% G, but FFM critical(true) region-pinning regresses unsafe-downcall +129.5% T / +171.2% G and foreignptr +86.9% T (+5.56% T / +7.28% G overall). Confirmed opt-in only (--gc zgc for pure-allocation workloads). |
| `iso-08-eval-bootstrap-pic` | ISO-08 · Polymorphic `EvalBootstrap` Force-Site Inline Caches (`-Dghcjvm.codegen.evalBootstrap=true`) | `b5a502aed` | 15.3x → 17.9x (+17.3%) | 15.3x → 17.5x (+14.2%) | 26.3x → 28.0x (+6.5%) | n/a | **REJECT** | Reconsider only with compile-time monomorphic force-site proof (Wave 30 cross-module demand/type analysis); polymorphic `MethodHandle` PICs blow C2/Graal inline budgets. | `tail-sum:int64` -11.1% · `higher-order-pap:opaque-pap` +38.1%; Speeds up monomorphic `tail-sum:int64` (`-11.1%`), but `MethodHandle` PIC guards bloat C2/Graal inlining at polymorphic force sites (`opaque-pap`, `rb-tree-map`, `thunk-sieve`). |
| `iso-09-loader-condy-specialize` | ISO-09 `-Dghcjvm.loader.condySpecialize=true` (class-load Constant_Dynamic import fold) | `4fbdc6a96` | 11.1x → 10.8x (-3.2% ratio, -2.6% JVM) · ⚠ native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `exception-catch-unwind:async`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `fib:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `rb-tree-map:default`, `stm-contended-bank:default`, `tak:default`) | 11.9x → 11.1x (-7.0% ratio, -4.7% JVM) · ⚠ native drift >2% (`bignum-arith-show:show`, `exception-catch-unwind:async`, `higher-order-pap:opaque-pap`, `stm-contended-bank:default`, `thunk-sieve:default`) | 6.41x → 10.1x (+57.7% ratio, +57.8% JVM) · ⚠ native drift >2% (`banner`, `bernouilli`, `binary-trees`, `boyer`, `cryptarithm1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `eliza`, `exp3_8`, `fibheaps`, `fish`, `gg`, `grep`, `hartel/genfft`, `hartel/ida`, `hartel/parstof`, `hartel/sched`, `hartel/wave4main`, `knights`, `lambda`, `lcss`, `multiplier`, `para`, `pic`, `reverse-complement`, `rewrite`, `scc`, `simple`, `sorting`, `sphere`) | 8.40x → 12.4x (+47.9% ratio, +49.7% JVM) · ⚠ native drift >2% (`banner`, `boyer`, `cichelli`, `compress`, `cryptarithm2`, `digits-of-e2`, `eff/CS`, `eliza`, `fibheaps`, `gamteb`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/genfft`, `hartel/ida`, `hartel/listcopy`, `hartel/parstof`, `hartel/sched`, `hartel/typecheck`, `hartel/wang`, `hidden`, `infer`, `knights`, `lambda`, `life`, `maillist`, `mandel2`, `mkhprog`, `multiplier`, `paraffins`, `pidigits`, `pretty`, `primes`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `spectral-norm`, `symalg`, `tak`, `veritas`) | **OPT-IN** | Class-load rewriting superseded by static manifest pairing (Wave 22B); reconsider build/link-time cross-JAR specialization in Wave 30 so cold start and `-XX:AOTCache` stay intact. | `ffi-downcall-upcall:safe-downcall` -43.5% · `pretty` +136.1%; GraalVM 25 warm -12.6% (12.71x -> 11.11x; -13.1% direct JVM wall); Temurin 25 warm flat (+1.9%); runtime ClassFile.transformClass on class load regresses cold-start (+81.8% Temurin cold 12.24x -> 22.25x, +89.4% Graal cold 12.64x -> 23.94x, +57.7% Temurin NoFib 6.41x -> 10.11x) and bypasses -XX:AOTCache. Kept opt-in (default false); link-time specialization moves to Wave 22B. |
| `iso-10-trace-jit` | ISO-10 · Runtime `TraceJIT` Hidden-Class Superblocks (`-Dghcjvm.rts.traceJit=true`) | `6fcf0567e` | 14.0x → 17.1x (+21.8% ratio, +21.9% JVM) · shared native | 14.2x → 17.5x (+22.8% ratio, +22.8% JVM) · shared native | 7.02x → 7.93x (+12.9% ratio, +11.6% JVM) · shared native · ⚠ native drift >2% (`eff/S`, `parser`, `scs`) | 9.01x → 9.94x (+10.3% ratio, +8.3% JVM) · shared native · ⚠ native drift >2% (`anna`, `binary-trees`, `eff/S`, `parser`, `symalg`) | **REJECT** | Do not reconsider on HotSpot/GraalVM: `JstgOpt` + `$pureRec`/`$jvmDirect` lower hot paths to C2/Graal method-JIT register loops, shrinking `Dispatcher` traffic every wave. | `eff/S` -3.2% · `higher-order-pap:fusion` +52.5%; W22C pre-benchmark fixes applied (lock-free hotness counters, 1-entry tryEnter cache, single-owner entry nursery buffering, per-step stepGate proof). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 14.04x -> 17.10x (+21.8% ratio, +21.9% JVM: addr-scan-copy +41.1%, atomic-primops-cas +39.6%, tail-sum:int64 +38.7%, fusion +36.8%); GraalVM 25 warm 14.22x -> 17.47x (+22.8% ratio, +22.8% JVM); Temurin 25 NoFib-13 7.02x -> 7.93x (+12.9% ratio, +10.9% JVM); GraalVM 25 NoFib-13 9.01x -> 9.94x (+10.3% ratio, +8.3% JVM). Runtime Dispatcher block-trace recording/guards/side-exits lose to C2/Graal method-JIT inlining and static $pureRec/$unboxed/$jvmDirect lowering. |
| `iso-w41-01` | ISO-W41-01 · Stingy Allocation-Site Selector Peek (`-fstingy-selector-peek`) | `da9504d2b` | 1.39x → 1.39x (+0.3% ratio, +0.3% JVM) · shared native | 1.38x → 1.40x (+1.0% ratio, +1.0% JVM) · shared native | 27.1x → 25.2x (-7.3% ratio, -5.8% JVM) · ⚠ native drift >2% (`bernouilli`, `circsim`, `rewrite`, `sorting`) | 31.2x → 31.0x (-0.7% ratio, -0.5% JVM) · ⚠ native drift >2% (`boyer`, `circsim`, `constraints`, `knights`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fstingy-selector-peek`): re-evaluate when `JstgOpt` selector-thunk shapes or `Con` carrier layout changes; promote only on `Thunk$Selector` alloc + `enterForCaseReturn` wins with zero eager `RecSelError`. | `rewrite` -19.9% · `higher-order-pap:fusion` +29.9%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib byte-identical, compiler_java_opts + 2-seed canary verified): Temurin NoFib-fast -7.26%, GraalVM NoFib-fast -0.68%, bytestring-builder -9.1% T / -8.8% G, cancel-O0 -8.9% T; warm geomean +0.28% T / +1.03% G due to inline instanceof-Con caller bytecode crossing C2 FreqInlineSize on fusion (+7.0% T). Kept opt-in pending outlined SelectorThunk.createOrPeek helper. |
| `iso-w41-02` | ISO-W41-02 · Unboxed Scalar-Result Thunks (PrimResult) (`-funboxed-scalar-thunks`) | `da9504d2b` | 1.39x → 1.39x (+0.5% ratio, +0.5% JVM) · shared native | 1.38x → 1.40x (+1.1% ratio, +1.1% JVM) · shared native | 27.1x → 25.6x (-5.7% ratio, -5.4% JVM) · ⚠ native drift >2% (`bernouilli`, `bspt`, `circsim`, `sorting`) | 31.2x → 29.9x (-3.9% ratio, +1.3% JVM) · ⚠ native drift >2% (`boyer`, `bspt`, `circsim`, `constraints`, `para`, `rewrite`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-funboxed-scalar-thunks`): re-evaluate when scalar-thunk demand slips or `Thunk` carrier layout changes; promote only on box-alloc + G1GC card-mark wins with bit-identical `Con` box-on-demand. | `sorting` -26.0% · `higher-order-pap:fusion` +16.3%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib byte-identical, compiler_java_opts + 2-seed canary verified): Temurin NoFib-fast -5.71%, GraalVM NoFib-fast -3.92%, NoFib-norm parser -1.48% & cacheprof -1.30%, bytestring-builder -8.8% T / -6.9% G; warm geomean +0.49% T / +1.12% G due to 3rd Thunk subclass crossing HotSpot TypeProfileWidth=2 bimorphic cliff on thunk-sieve (+11.0%). Kept opt-in. |
| `iso-w41-03` | ISO-W41-03 · Hot-Edge CONSTANT_Dynamic Info + Con0 Folding (`-fcondy-cross-module`) | `da9504d2b` | 1.39x → 1.43x (+2.9% ratio, +2.9% JVM) · shared native | 1.38x → 1.42x (+2.9% ratio, +2.9% JVM) · shared native | 28.7x → 27.9x (-3.0% ratio, -1.9% JVM) · ⚠ native drift >2% (`bernouilli`, `boyer`, `circsim`, `sorting`) | 33.6x → 33.0x (-1.7% ratio, -2.8% JVM) · ⚠ native drift >2% (`circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fcondy-cross-module`): re-evaluate when cross-module hot-edge mix or constant-pool budgets change; promote only with `<= 256` condy entries/class and `-XX:AOTCache` clean cold start. | `circsim` -12.5% · `bignum-arith-show:show` +87.1%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.41% byte-identical, compiler_java_opts + 2-seed canary verified): bytestring-builder -12.1% T / -5.7% G and cancel-O0 -5.5% T, but bignum:show regresses +83.8% T / +87.1% G (+2.88% T / +2.86% G overall). Kept strictly opt-in. NoFib-fast (13/13 lazy): -2.96% T (28.71x->27.86x) / -1.75% G (33.64x->33.05x). |
| `iso-w41-04` | ISO-W41-04 · Bounded Lazy Spill Window (evalWhnf, depth<=16) (`-flazy-spill-window`) | `da9504d2b` | 1.39x → 1.39x (+0.3% ratio, +0.3% JVM) · shared native | 1.38x → 1.39x (+0.7% ratio, +0.7% JVM) · shared native | 28.7x → 28.0x (-2.6% ratio, -3.2% JVM) · ⚠ native drift >2% (`anna`, `bernouilli`, `circsim`, `sorting`) | 33.6x → 34.2x (+1.6% ratio, +1.3% JVM) · ⚠ native drift >2% (`cacheprof`, `circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-flazy-spill-window`): re-evaluate when `Fiber` reserve/push traffic or `Capability` staging depth changes; promote only on `Fiber`-self drops with top-down `0..depth-1` materialization intact. | `bytestring-builder-binary:default` -9.9% · `higher-order-pap:fusion` +20.8%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.39% byte-identical, 2-seed canary verified): Batch 1 warm -0.49% T / -0.18% G (fusion -19.6% T / -26.1% G); Batch 2 warm +0.33% T / +0.72% G (bytestring-builder -9.9% T / -6.6% G, cancel-O0 -6.8% T, NoFib veritas -1.05%). Kept opt-in pending park-path spillBounce fast-check. NoFib-fast (13/13 lazy): -2.64% T (28.71x->27.95x) / +1.60% G (33.64x->34.18x). |
| `iso-w41-05` | ISO-W41-05 · GRIN Points-To eval Devirtualization (`-fgrin-eval-devirt`) | `da9504d2b` | 1.39x → 1.39x (+0.1% ratio, +0.1% JVM) · shared native | 1.38x → 1.39x (+0.8% ratio, +0.8% JVM) · shared native | 28.7x → 26.3x (-8.3% ratio, -7.3% JVM) · ⚠ native drift >2% (`bernouilli`, `rewrite`, `sorting`) | 33.6x → 33.3x (-0.9% ratio, -2.0% JVM) · ⚠ native drift >2% (`circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fgrin-eval-devirt`): re-evaluate when closed-world points-to sets or force-site polymorphism changes; promote only on static-dispatch wins with full claim/publish memoization and the `DEFAULT_SLOW` fallback retained. | `rewrite` -21.6% · `higher-order-pap:fusion` +15.6%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm byte-identical, compiler_java_opts + 2-seed canary verified): NoFib-norm real/parser -5.49% (8033ms -> 7592ms), warm +0.11% T / +0.78% G (bytestring-builder -10.8% T, cancel-O0 -6.7% T, tak -2.8% T). Kept opt-in pending $jvmDirect scalar-loop exclusion guard. NoFib-fast (13/13 lazy): -8.26% T (28.71x->26.34x) / -0.85% G (33.64x->33.35x). |
| `iso-w41-06` | ISO-W41-06 · Split f$cpr + f$strictFields Producer Cloning (`-fdemand-producer-clone`) | `da9504d2b` | 1.39x → 1.40x (+0.8% ratio, +0.8% JVM) · shared native | 1.38x → 1.40x (+0.9% ratio, +0.9% JVM) · shared native | 28.7x → 28.1x (-2.2% ratio, -2.0% JVM) · ⚠ native drift >2% (`bernouilli`, `bspt`, `sorting`) | 33.6x → 35.0x (+4.1% ratio, +3.6% JVM) · ⚠ native drift >2% (`bernouilli`, `circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fdemand-producer-clone`): re-evaluate when caller demand summaries or `MstgOptGeneral` cloning budgets change; promote only on field-thunk-allocation wins under proven all-continuation strict demand. | `bytestring-builder-binary:default` -9.0% · `circsim` +14.2%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.01% [12.15x -> 12.13x] byte-identical, compiler_java_opts + 2-seed canary verified): NoFib-norm cacheprof -1.31%, knights -1.06%, parser -0.87%, bytestring-builder -9.0% T / -8.7% G; warm +0.76% T / +0.89% G. Kept opt-in. NoFib-fast (13/13 lazy): -2.21% T (28.71x->28.08x) / +4.06% G (33.64x->35.00x). |
| `iso-w41-07` | ISO-W41-07 · indy Optimistic Eval v2 (SpeculativeEvalBootstrap) (`-foptimistic-eval-v2`) | `da9504d2b` | 1.39x → 1.40x (+0.8% ratio, +0.8% JVM) · shared native | 1.38x → 1.40x (+1.1% ratio, +1.1% JVM) · shared native | 28.7x → 26.2x (-8.7% ratio, -6.7% JVM) · ⚠ native drift >2% (`bernouilli`, `circsim`, `parser`, `rewrite`, `sorting`) | 33.6x → 34.4x (+2.2% ratio, +2.1% JVM) · ⚠ native drift >2% (`boyer`, `circsim`, `constraints`, `knights`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-foptimistic-eval-v2`): re-evaluate when dynamic-totality mix or `SpeculativeEvalBootstrap` fault rates change; promote only on hot-eager wins with allocate-only fallbacks and batched `syncAll` flips. | `rewrite` -22.6% · `higher-order-pap:fusion` +27.8%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.25% byte-identical, compiler_java_opts + 2-seed canary verified): NoFib-norm spectral/rewrite -2.35%, real/parser -1.26%, real/bspt -1.20%, warm cancel-O0 -6.7% T & tak -2.7% T (+0.77% T / +1.09% G overall). Kept opt-in. NoFib-fast (13/13 lazy): -8.74% T (28.71x->26.20x) / +2.16% G (33.64x->34.36x). |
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
- `INV-TEST-004`: every non-JVM bench/NoFib ingest is gated on cryptographic same-source `.hs` provenance (`provenance_mode: canonical-hs-pipeline` with per-cell `canonical_source_sha256`, identical argv, byte-identical stdout, and a passing 2-seed canary). Hand-emitted synthetic kernel corpora (`*LiveWasiEmitter*`, `*LiveKernels*`, `*ExpandedCorpus*`, `*LiveBenchCorpus*`) are quarantined to `synthetic_kernel_archive` and render `n/a (pending canonical .hs compile — INV-TEST-004)` in the head-to-head table, never as comparable compiler ratios.
