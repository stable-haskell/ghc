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
| `2026-11-29-post-wave43-darwin3` | 2026-11-28T19:15:53Z | `260181df0` | Post-Wave 43 (Tier 1-3 Warm/Cold + NoFib fast/norm Temurin+GraalVM, darwin-3) | 34 | 1.46x | 0.165 | 11.1x |
| `2026-11-30-post-wave44-darwin4` | 2026-11-30T00:02:07Z | `8450ed3fe` | Post-Wave 44 (Full Tier 1-4 Warm/Cold + NoFib fast 112/118 + Temurin/Graal norm 110/118) | 38 | 1.33x | 0.125 | 11.1x |
| `2026-11-30-post-w34z-darwin4` | 2026-11-30T06:35:54Z | `e314230a5` | Post-W34Z full cold+warm (darwin-4) | 38 | 1.40x | 0.147 | 11.1x |
| `2026-11-30-post-d7fc4af90-w94` | 2026-11-30T17:20:00Z | `d7fc4af90` | Post-W94 Temurin+Graal Cold+Warm T1-3 & Temurin T4 (darwin-4/darwin-3) | 38 | 1.55x | 0.191 | 8.89x |
| `2026-12-01-post-865aa0f49-w94z` | 2026-12-01T12:00:00Z | `865aa0f49` | Post-SLICE-AE Temurin+Graal Clean-Host Cold+Warm T1-4 (darwin-4) | 37 | 1.48x | 0.171 | 9.65x |
| `2026-12-02-post-527db397b-w94z` | 2026-12-02T14:37:28Z | `527db397b` | post-Slices-A-to-F (d4-w94z) | 39 | 1.58x | 0.199 | 13.6x |
| `2026-12-03-post-e2943daad-w94z` | 2026-12-03T06:28:23Z | `e2943daad` | post-BigNat-DropIterate-Batch55 (d4-w94z) | 40 | 1.60x | 0.205 | 22.1x |
| `2026-12-04-post-7127e0f8e-w94z` | 2026-12-04T02:32:07Z | `7127e0f8e` | post-Batch82-5Targets (d3-w94z) | 36 | 1.33x | 0.125 | 11.1x |
| `2026-12-04-post-07dac20b8-w94z` | 2026-12-04T09:23:01Z | `07dac20b8` | post-Batch87-5Targets (d3-w94z) | 36 | 1.36x | 0.133 | 11.2x |
| `2026-12-04-post-02136cf07-b100` | 2026-12-04T14:38:03Z | `02136cf07` | post-Batch93-5Targets (d3-b100) | 36 | 1.45x | 0.161 | 11.2x |
| `2026-12-06-post-75cd26010-b126` | 2026-12-05T18:37:50Z | `75cd26010` | post-Batch126-5Targets (d3-d4) | 36 | 1.48x | 0.170 | 11.0x |
| `2026-12-06-post-9ed229a39-s65` | 2026-12-05T23:50:48Z | `9ed229a39` | Snapshot #65 (B136+last-piece, 5 Targets d3+d4) | 36 | 1.36x | 0.135 | 10.9x |
| `2026-12-06-post-8468f4175-s66` | 2026-12-06T07:45:12Z | `8468f4175` | Snapshot #66 (B144+B3, Temurin d3 + Graal d4) | 36 | 1.42x | 0.153 | 11.1x |
| `2026-12-11-post-3aeaa4664-s67` | 2026-12-11T13:08:39Z | `3aeaa4664` | Snapshot #67 (W285 pureRec+UTF8+Xmx4g, Temurin d3 + Graal d4) | 38 | 1.76x | 0.247 | 12.2x |
| `2026-12-15-post-839e2c15a-s68` | 2026-12-15T06:49:26Z | `839e2c15a` | Snapshot #68 (unified exe:ghc 9.14.1, Temurin d3, Graal d4, NoFib fast d5, paired results only) | 31 | 23.3x | 1.367 | 38.9x |
| `2026-12-16-post-8223ce7f6-s69` | 2026-12-15T22:21:45Z | `8223ce7f6` | Snapshot #69 (unified JVM, Temurin darwin-5, Graal darwin-4, NoFib fast darwin-3) | 32 | 21.8x | 1.338 | 43.3x |
| `2026-12-18-post-f69a7022a-s70` | 2026-12-18T08:05:46Z | `f69a7022a` | Snapshot #70 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 21.5x | 1.333 | 43.7x |
| `2026-12-19-post-201142d52-s71` | 2026-12-19T03:19:10Z | `201142d52` | Snapshot #71 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 16.4x | 1.215 | 38.4x |
| `2026-12-19-post-b47ab1183-s72` | 2026-12-19T15:30:04Z | `b47ab1183` | Snapshot #72 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 13.5x | 1.129 | 37.8x |
| `2026-12-20-post-ff6e5a046-s73` | 2026-12-20T07:22:51Z | `ff6e5a046` | Snapshot #73 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 13.2x | 1.119 | 35.6x |
| `2026-12-20-post-698157bd9-s74` | 2026-12-20T16:14:07Z | `698157bd9` | Snapshot #74 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 12.9x | 1.110 | 35.5x |
| `2026-12-21-post-3c615d505-s75` | 2026-12-20T22:52:05Z | `3c615d505` | Snapshot #75 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 11.3x | 1.052 | 32.3x |
| `2026-12-21-post-588fc3237-s76` | 2026-12-21T02:48:42Z | `588fc3237` | Snapshot #76 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 9.82x | 0.992 | 29.7x |
| `2026-12-21-post-96d120dd1-s77` | 2026-12-21T08:20:02Z | `96d120dd1` | Snapshot #77 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 9.03x | 0.956 | 29.6x |
| `2026-12-21-post-11414966e-s78` | 2026-12-21T13:58:09Z | `11414966e` | Snapshot #78 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 8.69x | 0.939 | 29.3x |
| `2026-12-21-post-91817210d-s79` | 2026-12-21T19:48:26Z | `91817210d` | Snapshot #79 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 8.33x | 0.921 | 28.5x |
| `2026-12-22-post-7c4f0b2b8-s80` | 2026-12-22T02:20:27Z | `7c4f0b2b8` | Snapshot #80 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 8.34x | 0.921 | 28.4x |
| `2026-12-22-post-997b7a16a-s81` | 2026-12-22T08:02:28Z | `997b7a16a` | Snapshot #81 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 8.36x | 0.922 | 28.3x |
| `2026-12-22-post-7009312d4-s82` | 2026-12-22T13:32:14Z | `7009312d4` | Snapshot #82 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 8.07x | 0.907 | 27.6x |
| `2026-12-23-post-b42448dab-s83` | 2026-12-22T18:53:50Z | `b42448dab` | Snapshot #83 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 7.98x | 0.902 | 29.2x |
| `2026-12-23-post-2f2569c62-s84` | 2026-12-22T22:54:30Z | `2f2569c62` | Snapshot #84 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) | 32 | 7.91x | 0.898 | 27.4x |
<details>
<summary><strong>Host provenance</strong> (78 snapshots)</summary>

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
- `2026-11-29-post-wave43-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=10.14, **[NOISY-HOST]**
- `2026-11-30-post-wave44-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=5.11
- `2026-11-30-post-w34z-darwin4`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=3.69
- `2026-11-30-post-d7fc4af90-w94`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.96
- `2026-12-01-post-865aa0f49-w94z`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=7.16
- `2026-12-02-post-527db397b-w94z`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.63, **[NOISY-HOST]**
- `2026-12-03-post-e2943daad-w94z`: host `aarch64-darwin-4`, ncpu=8, max_loadavg_1m=4.15
- `2026-12-04-post-7127e0f8e-w94z`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.75
- `2026-12-04-post-07dac20b8-w94z`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=17.76, **[NOISY-HOST]**
- `2026-12-04-post-02136cf07-b100`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.92
- `2026-12-06-post-75cd26010-b126`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.20
- `2026-12-06-post-9ed229a39-s65`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.96
- `2026-12-06-post-8468f4175-s66`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=27.27, **[NOISY-HOST]**
- `2026-12-11-post-3aeaa4664-s67`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=3.86
- `2026-12-15-post-839e2c15a-s68`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=4.52
- `2026-12-16-post-8223ce7f6-s69`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=5.21
- `2026-12-18-post-f69a7022a-s70`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.51
- `2026-12-19-post-201142d52-s71`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.78
- `2026-12-19-post-b47ab1183-s72`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.73
- `2026-12-20-post-ff6e5a046-s73`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.81
- `2026-12-20-post-698157bd9-s74`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.74
- `2026-12-21-post-3c615d505-s75`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.79
- `2026-12-21-post-588fc3237-s76`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.06
- `2026-12-21-post-96d120dd1-s77`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.30
- `2026-12-21-post-11414966e-s78`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.95
- `2026-12-21-post-91817210d-s79`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.16
- `2026-12-22-post-7c4f0b2b8-s80`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.96
- `2026-12-22-post-997b7a16a-s81`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.26
- `2026-12-22-post-7009312d4-s82`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.82
- `2026-12-23-post-b42448dab-s83`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=3.95
- `2026-12-23-post-2f2569c62-s84`: host `aarch64-darwin-5`, ncpu=8, max_loadavg_1m=4.17

</details>


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "Managed/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13", "wave-14", "wave-15", "wave-16", "wave-17", "wave-18", "wave-19", "wave-20", "wave-21", "wave-25", "wave-26b", "wave-27", "wave-22a", "wave-21b", "wave-28", "wave-26a", "wave-24", "wave-28d", "wave-29", "wave-28c", "wave-30", "wave-31", "wave-32", "wave-33", "wave-33c", "wave-33d", "wave-34a", "wave-34b", "wave-34d", "wave-34k", "wave-29s", "wave-35d", "wave-35h", "wave-35i", "wave-36", "wave-37", "wave-38", "wave-39", "wave-40", "wave-43", "wave-44", "2026-11-30-post-w34z-darwin4", "2026-11-30-post-d7fc4af90-w94", "2026-12-01-post-865aa0f49-w94z", "2026-12-02-post-527db397b-w94z", "2026-12-03-post-e2943daad-w94z", "2026-12-04-post-7127e0f8e-w94z", "2026-12-04-post-07dac20b8-w94z", "2026-12-04-post-02136cf07-b100", "2026-12-06-post-75cd26010-b126", "2026-12-06-post-9ed229a39-s65", "2026-12-06-post-8468f4175-s66", "2026-12-11-post-3aeaa4664-s67", "2026-12-15-post-839e2c15a-s68", "2026-12-16-post-8223ce7f6-s69", "2026-12-18-post-f69a7022a-s70", "2026-12-19-post-201142d52-s71", "2026-12-19-post-b47ab1183-s72", "2026-12-20-post-ff6e5a046-s73", "2026-12-20-post-698157bd9-s74", "2026-12-21-post-3c615d505-s75", "2026-12-21-post-588fc3237-s76", "2026-12-21-post-96d120dd1-s77", "2026-12-21-post-11414966e-s78", "2026-12-21-post-91817210d-s79", "2026-12-22-post-7c4f0b2b8-s80", "2026-12-22-post-997b7a16a-s81", "2026-12-22-post-7009312d4-s82", "2026-12-23-post-b42448dab-s83", "2026-12-23-post-2f2569c62-s84"]
    y-axis "log10(Target/Native)" 0.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208, 1.194, 1.144, 1.093, 1.094, 1.105, 1.049, 1.051, 1.047, 1.047, 1.048, 1.045, 1.044, 1.042, 1.043, 1.043, 0.975, 0.888, 0.785, 0.580, 0.576, 0.542, 0.439, 0.352, 0.339, 0.338, 0.284, 0.256, 0.214, 0.143, 0.121, 0.116, 0.108, 0.105, 0.098, 0.107, 0.105, 0.071, 0.187, 0.165, 0.125, 0.147, 0.191, 0.171, 0.199, 0.205, 0.125, 0.133, 0.161, 0.170, 0.135, 0.153, 0.247, 1.367, 1.338, 1.333, 1.215, 1.129, 1.119, 1.110, 1.052, 0.992, 0.956, 0.939, 0.921, 0.921, 0.922, 0.907, 0.902, 0.898]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257, 1.259, 1.209, 1.202, 1.219, 1.207, 1.178, 1.195, 1.088, 1.088, 1.086, 1.088, 1.092, 1.089, 1.087, 1.091, 1.096, 1.061, 1.023, 0.921, 0.925, 0.931, 0.901, 0.935, 0.932, 0.927, 0.926, 0.918, 0.911, 0.902, 0.897, 0.871, 0.861, 0.847, 0.796, 0.787, 0.794, 0.776, 1.056, 1.045, 1.044, 1.045, 0.949, 0.984, 1.133, 1.345, 1.046, 1.048, 1.048, 1.043, 1.038, 1.047, 1.086, 1.590, 1.636, 1.641, 1.584, 1.577, 1.552, 1.551, 1.510, 1.473, 1.471, 1.467, 1.454, 1.453, 1.451, 1.441, 1.466, 1.438]
```
_Lines in order: 1=Temurin 25 warm, 2=Temurin 25 cold._
_Additional multi-backend longitudinal points (plotted on the interactive SVG trend chart): GraalVM 25 warm `9.61x` (`log10 +0.983`, 32/39 warm-eligible (+4 cold-only) @ `2026-12-23-post-2f2569c62-s84`); GraalVM 25 cold `30.9x` (`log10 +1.490`, 35/43 benchmarks @ `2026-12-23-post-2f2569c62-s84`); CoreCLR 10 warm `3.37x` (`log10 +0.528`, 11/53 warm-eligible (+4 cold-only) @ `2026-12-06-post-9ed229a39-s65`); LLVM Phase B warm `1.49x` (`log10 +0.172`, 28/53 warm-eligible (+4 cold-only) @ `2026-12-06-post-9ed229a39-s65`); Wasmtime 47 warm `0.88x` (`log10 -0.054`, 5/53 warm-eligible (+4 cold-only) @ `2026-12-06-post-9ed229a39-s65`)._

## 1b · NoFib speed geomeans (`fast` / `norm` / `slow`)

_NoFib geomean per input-size speed on the latest snapshot. `last: <val> (<wave>)` falls back to the latest non-null historical value when the newest snapshot has not ingested that speed yet (e.g. `slow` still awaiting its campaign). `fast` is the canonical longitudinal slot. Denominator: 118 upstream GHC NoFib programs (15 imaginary + 35 real + 8 shootout + 60 spectral)._

| Runtime | Speed | Geomean | Source |
| --- | --- | --- | --- |
| Temurin | `fast` | 34.7x (116/118 · partial) | `2026-12-23-post-2f2569c62-s84` (current) |
| Temurin | `norm` | 10.9x (113/118 · partial) | last: 10.9x @ `2026-12-06-post-9ed229a39-s65` |
| Temurin | `slow` | 6.83x (108/118 · partial) | last: 6.83x @ `2026-12-01-post-865aa0f49-w94z` |
| GraalVM | `fast` | 42.5x (116/118 · partial) | `2026-12-23-post-2f2569c62-s84` (current) |
| GraalVM | `norm` | 13.7x (115/118 · partial) | last: 13.7x @ `2026-12-06-post-9ed229a39-s65` |
| GraalVM | `slow` | 9.85x (103/118 · partial) | last: 9.85x @ `wave-40` |


## 1c · NoFib compute vs AOT training & startup

_Compute (inner, excl. JVM/AOT startup) and AOT training / startup overhead are two SEPARATE values: AOT training is never in perf timings. `— (pre-split wall only)` marks snapshots ingested before the split (their wall geomean stays authoritative; nothing is fabricated)._

| Wave | Compute geomean (inner, excl. startup) | Median JVM startup | AOT training |
| --- | --- | --- | --- |
| `2026-12-23-post-2f2569c62-s84` | 43.1x | 64.20 | train 5.44 (disabled) / startup 64.20 |


<details>
<summary><strong>Per-wave optimizations</strong> (83 waves)</summary>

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
| `wave-43` | `260181df0` | 1.46x | 11.1x | 21.1x | 11.0x | 8.56x (last: `wave-40`) | Post-Wave 43 (Tier 1-3 Warm/Cold + NoFib fast/norm Temurin+GraalVM, darwin-3) |
| `wave-44` | `8450ed3fe` | 1.33x | 11.1x | 18.9x | 9.85x | 8.56x (last: `wave-40`) | Post-Wave 44 (Full Tier 1-4 Warm/Cold + NoFib fast 112/118 + Temurin/Graal norm 110/118) |
| `2026-11-30-post-w34z-darwin4` | `e314230a5` | 1.40x | 11.1x | n/a | 9.85x (last: `wave-44`) | 8.56x (last: `wave-40`) | Post-W34Z full cold+warm (darwin-4) |
| `2026-11-30-post-d7fc4af90-w94` | `d7fc4af90` | 1.55x | 8.89x | n/a | 9.85x (last: `wave-44`) | 8.56x (last: `wave-40`) | Post-W94 Temurin+Graal Cold+Warm T1-3 & Temurin T4 (darwin-4/darwin-3) |
| `2026-12-01-post-865aa0f49-w94z` | `865aa0f49` | 1.48x | 9.65x | 24.0x | 11.0x | 6.83x | Post-SLICE-AE Temurin+Graal Clean-Host Cold+Warm T1-4 (darwin-4) |
| `2026-12-02-post-527db397b-w94z` | `527db397b` | 1.58x | 13.6x | 21.1x | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-Slices-A-to-F (d4-w94z) |
| `2026-12-03-post-e2943daad-w94z` | `e2943daad` | 1.60x | 22.1x | n/a | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-BigNat-DropIterate-Batch55 (d4-w94z) |
| `2026-12-04-post-7127e0f8e-w94z` | `7127e0f8e` | 1.33x | 11.1x | n/a | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-Batch82-5Targets (d3-w94z) |
| `2026-12-04-post-07dac20b8-w94z` | `07dac20b8` | 1.36x | 11.2x | n/a | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-Batch87-5Targets (d3-w94z) |
| `2026-12-04-post-02136cf07-b100` | `02136cf07` | 1.45x | 11.2x | n/a | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-Batch93-5Targets (d3-b100) |
| `2026-12-06-post-75cd26010-b126` | `75cd26010` | 1.48x | 11.0x | n/a | 11.0x (last: `2026-12-01-post-865aa0f49-w94z`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | post-Batch126-5Targets (d3-d4) |
| `2026-12-06-post-9ed229a39-s65` | `9ed229a39` | 1.36x | 10.9x | 21.2x | 10.9x | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #65 (B136+last-piece, 5 Targets d3+d4) |
| `2026-12-06-post-8468f4175-s66` | `8468f4175` | 1.42x | 11.1x | n/a | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #66 (B144+B3, Temurin d3 + Graal d4) |
| `2026-12-11-post-3aeaa4664-s67` | `3aeaa4664` | 1.76x | 12.2x | n/a | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #67 (W285 pureRec+UTF8+Xmx4g, Temurin d3 + Graal d4) |
| `2026-12-15-post-839e2c15a-s68` | `839e2c15a` | 23.3x | 38.9x | 31.5x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #68 (unified exe:ghc 9.14.1, Temurin d3, Graal d4, NoFib fast d5, paired results only) |
| `2026-12-16-post-8223ce7f6-s69` | `8223ce7f6` | 21.8x | 43.3x | 38.0x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #69 (unified JVM, Temurin darwin-5, Graal darwin-4, NoFib fast darwin-3) |
| `2026-12-18-post-f69a7022a-s70` | `f69a7022a` | 21.5x | 43.7x | 37.8x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #70 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-19-post-201142d52-s71` | `201142d52` | 16.4x | 38.4x | 37.1x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #71 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-19-post-b47ab1183-s72` | `b47ab1183` | 13.5x | 37.8x | 35.8x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #72 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-20-post-ff6e5a046-s73` | `ff6e5a046` | 13.2x | 35.6x | 36.2x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #73 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-20-post-698157bd9-s74` | `698157bd9` | 12.9x | 35.5x | 35.8x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #74 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-21-post-3c615d505-s75` | `3c615d505` | 11.3x | 32.3x | 35.3x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #75 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-21-post-588fc3237-s76` | `588fc3237` | 9.82x | 29.7x | 34.4x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #76 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-21-post-96d120dd1-s77` | `96d120dd1` | 9.03x | 29.6x | 34.2x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #77 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-21-post-11414966e-s78` | `11414966e` | 8.69x | 29.3x | 35.2x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #78 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-21-post-91817210d-s79` | `91817210d` | 8.33x | 28.5x | 34.4x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #79 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-22-post-7c4f0b2b8-s80` | `7c4f0b2b8` | 8.34x | 28.4x | 33.9x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #80 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-22-post-997b7a16a-s81` | `997b7a16a` | 8.36x | 28.3x | 34.3x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #81 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-22-post-7009312d4-s82` | `7009312d4` | 8.07x | 27.6x | 34.7x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #82 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-23-post-b42448dab-s83` | `b42448dab` | 7.98x | 29.2x | 31.3x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #83 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |
| `2026-12-23-post-2f2569c62-s84` | `2f2569c62` | 7.91x | 27.4x | 34.7x | 10.9x (last: `2026-12-06-post-9ed229a39-s65`) | 6.83x (last: `2026-12-01-post-865aa0f49-w94z`) | Snapshot #84 (unified JVM, Suite and NoFib fast, Temurin darwin-5, Graal darwin-4) |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13, wave-14, wave-15, wave-16, wave-17, wave-18, wave-19, wave-20, wave-21, wave-25, wave-26b, wave-27, wave-22a, wave-21b, wave-28, wave-26a, wave-24, wave-28d, wave-29, wave-28c, wave-30, wave-31, wave-32, wave-33, wave-33c, wave-33d, wave-34a, wave-34b, wave-34d, wave-34k, wave-29s, wave-35d, wave-35h, wave-35i, wave-36, wave-37, wave-38, wave-39, wave-40, wave-43, wave-44, 2026-11-30-post-w34z-darwin4, 2026-11-30-post-d7fc4af90-w94, 2026-12-01-post-865aa0f49-w94z, 2026-12-02-post-527db397b-w94z, 2026-12-03-post-e2943daad-w94z, 2026-12-04-post-7127e0f8e-w94z, 2026-12-04-post-07dac20b8-w94z, 2026-12-04-post-02136cf07-b100, 2026-12-06-post-75cd26010-b126, 2026-12-06-post-9ed229a39-s65, 2026-12-06-post-8468f4175-s66, 2026-12-11-post-3aeaa4664-s67, 2026-12-15-post-839e2c15a-s68, 2026-12-16-post-8223ce7f6-s69, 2026-12-18-post-f69a7022a-s70, 2026-12-19-post-201142d52-s71, 2026-12-19-post-b47ab1183-s72, 2026-12-20-post-ff6e5a046-s73, 2026-12-20-post-698157bd9-s74, 2026-12-21-post-3c615d505-s75, 2026-12-21-post-588fc3237-s76, 2026-12-21-post-96d120dd1-s77, 2026-12-21-post-11414966e-s78, 2026-12-21-post-91817210d-s79, 2026-12-22-post-7c4f0b2b8-s80, 2026-12-22-post-997b7a16a-s81, 2026-12-22-post-7009312d4-s82, 2026-12-23-post-b42448dab-s83, 2026-12-23-post-2f2569c62-s84._

</details>


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 7.91x (8.58x ratio improvement, log10 Δ -0.934). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-12-23-post-2f2569c62-s84` @ `2f2569c62`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

Common-subset (25/25, apples-to-apples wave-over-wave): 53.8x → 7.24x.

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
exception-catch-unwind:cancel-O0   ||---------------------------------------------○---------|     604x →      n/a (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:foreignptr-finalize ||-------------------------------------------○-----------|     413x →      n/a (ratio gain n/a, JVM time n/a)
exception-catch-unwind:async       ||------------------------------------------○------------|     399x →      n/a (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:unsafe-downcall ||------------------------------------------○------------|     373x →      n/a (ratio gain n/a, JVM time n/a)
bignum-arith-show:arith            ||--------------------------------●-----------○----------|     526x →    96.6x (ratio gain 5.44x, JVM time 5.32x)
ffi-downcall-upcall:safe-downcall  ||-------------------------------○-----------------------|    85.4x →      n/a (ratio gain n/a, JVM time n/a)
bytestring-builder-binary:default  ||-----------------------------○-------------------------|    61.4x →      n/a (ratio gain n/a, JVM time n/a)
exception-catch-unwind:sync        ||-----------------------------○-------------------------|    60.9x →      n/a (ratio gain n/a, JVM time n/a)
integer-divmod:default             ||----------------------●--------○-----------------------|    79.9x →    23.4x (ratio gain 3.42x, JVM time 4.73x)
bignum-arith-show:sentinel-t22671  ||----------------------●--------------------------------|      n/a →    22.4x (ratio gain n/a, JVM time n/a)
bignum-arith-show:show             ||-------------------●---------------○-------------------|     145x →    15.2x (ratio gain 9.52x, JVM time 23.51x)
rb-tree-map:default                ||------------------●--○---------------------------------|    20.0x →    13.7x (ratio gain 1.46x, JVM time 2.49x)
bernoulli:default                  ||------------------●------------------------------------|      n/a →    13.4x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:callback       ||------------------○------------------------------------|    13.0x →      n/a (ratio gain n/a, JVM time n/a)
thunk-sieve:default                ||-----------------●------------○------------------------|    70.5x →    12.8x (ratio gain 5.52x, JVM time 4.11x)
stm-contended-bank:default         ||-----------------●-----------○-------------------------|    63.6x →    12.7x (ratio gain 5.01x, JVM time 5.24x)
wheel-sieve1:default               ||-----------------●-------------------------------------|      n/a →    11.9x (ratio gain n/a, JVM time n/a)
nqueens:default                    ||-----------------●----○--------------------------------|    22.8x →    11.7x (ratio gain 1.95x, JVM time 2.78x)
json-parse-render:default          ||-----------------●--------○----------------------------|    41.2x →    11.5x (ratio gain 3.59x, JVM time 3.60x)
rfib:default                       ||----------------●--------------------------------------|      n/a →    11.2x (ratio gain n/a, JVM time n/a)
carry-overflow:default             ||----------------●----------○---------------------------|    48.0x →    10.5x (ratio gain 4.58x, JVM time 9.15x)
word-bitops:wrapper                ||----------------●-----------○--------------------------|    53.9x →    10.2x (ratio gain 5.27x, JVM time 6.19x)
thread-ring:default                ||---------------●---------------------------------------|      n/a →    9.49x (ratio gain n/a, JVM time n/a)
thread-enumerate:default           ||---------------●--------------------------------○------|     862x →    8.85x (ratio gain 97.34x, JVM time 34.02x)
mvar-pingpong:default              ||--------------●----------------------------------------|      n/a →    8.22x (ratio gain n/a, JVM time n/a)
tak:default                        ||------------●----------------○-------------------------|    60.7x →    6.10x (ratio gain 9.94x, JVM time 7.11x)
addr-scan-copy:default             ||------------●-------------○----------------------------|    41.1x →    6.04x (ratio gain 6.79x, JVM time 7.32x)
tail-sum:integer-tail              ||------------●-----------○------------------------------|    33.4x →    6.03x (ratio gain 5.53x, JVM time 9.06x)
atomic-primops-cas:default         ||------------●----------○-------------------------------|    29.4x →    5.67x (ratio gain 5.18x, JVM time 4.66x)
primes:default                     ||-----------●-------------------------------------------|      n/a →    5.60x (ratio gain n/a, JVM time n/a)
word-bitops:direct                 ||-----------●--------------○----------------------------|    39.3x →    5.41x (ratio gain 7.26x, JVM time 8.67x)
bytearray-compare-copy:copy        ||----------●---------------○----------------------------|    43.2x →    4.33x (ratio gain 9.99x, JVM time 14.16x)
collatz:default                    ||----------●----○---------------------------------------|    9.10x →    4.29x (ratio gain 2.12x, JVM time 1.89x)
bytearray-compare-copy:first-diff  ||---------●---------------○-----------------------------|    34.6x →    4.27x (ratio gain 8.11x, JVM time 22.30x)
bytearray-compare-copy:eq          ||---------●------------------------○--------------------|     123x →    4.25x (ratio gain 29.01x, JVM time 26.62x)
bytearray-compare-copy:last-diff   ||---------●----------------○----------------------------|    40.1x →    4.25x (ratio gain 9.44x, JVM time 16.97x)
tail-sum:int64                     ||------●-----------------○------------------------------|    29.9x →    2.67x (ratio gain 11.20x, JVM time 13.39x)
higher-order-pap:fusion            ||------●-------------------○----------------------------|    41.2x →    2.62x (ratio gain 15.70x, JVM time 11.56x)
higher-order-pap:opaque-pap        ||-----●-------------------------○-----------------------|    79.3x →    2.41x (ratio gain 32.96x, JVM time 33.99x)
fib:default                        ||----●-----------------○--------------------------------|    25.3x →    1.97x (ratio gain 12.88x, JVM time 9.04x)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(Target/Native) warm: baseline vs 2026-12-23-post-2f2569c62-s84"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "carry-overflow", "collatz", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" 0 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.681, 0.959, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [0.781, 0.754, 1.985, 1.182, 0.636, 0.629, 0.630, 0.629, 1.020, 0.633, 0.294, 0.419, 0.382, 1.368, 1.059, 1.067, 1.138, 1.104, 0.426, 0.780, 0.786, 0.947, 1.106, 0.733, 1.010]
```

_Unpaired/unresolved cells excluded from the chart (18): `bernoulli:default`, `bignum-arith-show:sentinel-t22671`, `bytestring-builder-binary:default`, `compile-module-graph:default`, `exception-catch-unwind:async`, `exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:foreignptr-finalize`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `mvar-pingpong:default`, `primes:default`, `rfib:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`, `wheel-sieve1:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.97 | 159.0 | 8.85x | 97.34x | 34.02x | -1.988 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.324 | 0.803 | 2.41x | 32.96x | 33.99x | -1.518 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 21.79 | 92.64 | 4.25x | 29.01x | 26.62x | -1.462 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.348 | 0.909 | 2.62x | 15.70x | 11.56x | -1.196 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.02 | 1.95 | 1.97x | 12.88x | 9.04x | -1.110 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.50 | 9.33 | 2.67x | 11.20x | 13.39x | -1.049 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 21.77 | 94.21 | 4.33x | 9.99x | 14.16x | -1.000 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.109 | 0.641 | 6.10x | 9.94x | 7.11x | -0.997 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.018 | 0.250 | 15.2x | 9.52x | 23.51x | -0.979 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 21.82 | 92.78 | 4.25x | 9.44x | 16.97x | -0.975 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 21.70 | 92.56 | 4.27x | 8.11x | 22.30x | -0.909 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 16.87 | 91.29 | 5.41x | 7.26x | 8.67x | -0.861 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 13.35 | 80.69 | 6.04x | 6.79x | 7.32x | -0.832 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 8.72 | 52.61 | 6.03x | 5.53x | 9.06x | -0.743 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.39 | 17.54 | 12.8x | 5.52x | 4.11x | -0.742 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.007 | 0.674 | 96.6x | 5.44x | 5.32x | -0.736 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 29.81 | 305.1 | 10.2x | 5.27x | 6.19x | -0.722 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 1.05 | 5.74 | 5.67x | 5.18x | 4.66x | -0.714 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.392 | 4.62 | 12.7x | 5.01x | 5.24x | -0.700 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.15 | 106.4 | 10.5x | 4.58x | 9.15x | -0.661 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 375.1 | 4,298.5 | 11.5x | 3.59x | 3.60x | -0.556 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.25 | 28.73 | 23.4x | 3.42x | 4.73x | -0.534 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 3.40 | 14.57 | 4.29x | 2.12x | 1.89x | -0.326 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 7.66 | 89.30 | 11.7x | 1.95x | 2.78x | -0.290 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.20 | 43.94 | 13.7x | 1.46x | 2.49x | -0.164 |
| `bernoulli:default` | n/a | n/a | n/a | 5.94 | 79.81 | 13.4x | n/a | n/a | n/a |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | 1.15 | 25.71 | 22.4x | n/a | n/a | n/a |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | n/a | n/a | n/a | n/a | n/a | n/a |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | n/a | n/a | n/a | n/a | n/a | n/a |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | n/a | n/a | n/a | n/a | n/a | n/a |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | n/a | n/a | n/a | n/a | n/a | n/a |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | n/a | n/a | n/a | n/a | n/a | n/a |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | n/a | n/a | n/a | n/a | n/a | n/a |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.776 | 6.14 | 8.22x | n/a | n/a | n/a |
| `primes:default` | n/a | n/a | n/a | 0.517 | 2.76 | 5.60x | n/a | n/a | n/a |
| `rfib:default` | n/a | n/a | n/a | 0.112 | 1.27 | 11.2x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.72 | 25.73 | 9.49x | n/a | n/a | n/a |
| `wheel-sieve1:default` | n/a | n/a | n/a | 3.65 | 43.54 | 11.9x | n/a | n/a | n/a |

## Tier-4 runtime vs compiler self-performance (`2026-12-23-post-2f2569c62-s84`)

_Tier-4 single-shot programs (`compile-module-graph`, `self-compile-hello`) run as `mode: "cold-e2e"` runtime binary execution/startup; their ratios never measure the compiler. Compiler self-performance comes only from `type: "compile"` telemetry (`--compile`)._

| Cell | Mode | Native ms | JVM ms | Cold ratio | What it measures |
| --- | --- | --- | --- | --- | --- |
| `compile-module-graph:default` | `cold-e2e` | 22.76 | 1,300.5 | 57.2x | runtime binary execution/startup (not compiler self-performance) |
| `self-compile-hello:backend` | `cold-e2e` | 22.97 | 1,292.2 | 56.2x | runtime binary execution/startup (not compiler self-performance) |
| `self-compile-hello:source_composite` | `cold-e2e` | 22.37 | 1,291.5 | 57.7x | runtime binary execution/startup (not compiler self-performance) |

### Compiler self-performance

`UNRUN` — compiler self-performance not yet recorded (no type="compile" telemetry ingested; cold-e2e Tier-4 startup ratios are runtime measurements, never a compiler substitute)

## 4 · nofib distribution across waves

_Unified color-coded NoFib distribution: one sub-lane per wave in each category row (see HTML chart). Full snapshot ids stay in the Snapshots table. Denominator: 118 upstream GHC NoFib programs (15 imaginary + 35 real + 8 shootout + 60 spectral)._

| Wave | Passed/Total | Overall geomean | p10 | p50 | p90 | imaginary | spectral | shootout | real | Compute geomean (inner) | AOT training / Startup |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `baseline` | 101/118 | 12.7x | 7.85x | 13.4x | 19.4x | 11.1x | 12.9x | 12.3x | 13.5x | — | — (pre-split wall only) |
| `wave-3` | 106/118 | 13.1x | 7.86x | 13.5x | 20.6x | 11.1x | 13.0x | 14.2x | 14.4x | — | — (pre-split wall only) |
| `wave-4` | 112/118 | 14.3x | 7.88x | 13.6x | 27.6x | 11.1x | 13.0x | 21.6x | 17.2x | — | — (pre-split wall only) |
| `wave-5` | 114/118 | 13.7x | 7.86x | 13.6x | 27.5x | 11.1x | 13.3x | 14.1x | 15.9x | — | — (pre-split wall only) |
| `wave-5b` | 114/118 | 7.56x | 5.41x | 7.50x | 10.2x | 5.95x | 7.47x | 9.36x | 8.23x | — | — (pre-split wall only) |
| `wave-6` | 114/118 | 7.15x | 5.02x | 6.92x | 10.5x | 5.72x | 6.82x | 9.22x | 8.16x | — | — (pre-split wall only) |
| `wave-7` | 114/118 | 5.84x | 4.22x | 5.75x | 8.08x | 4.36x | 5.82x | 7.52x | 6.35x | — | — (pre-split wall only) |
| `wave-8` | 114/118 | 5.83x | 4.24x | 5.74x | 7.98x | 4.69x | 5.73x | 8.00x | 6.20x | — | — (pre-split wall only) |
| `wave-9` | 114/118 | 8.71x | 5.96x | 8.75x | 11.9x | 7.83x | 8.22x | 11.7x | 9.51x | — | — (pre-split wall only) |
| `wave-10` | 114/118 | 7.03x | 5.03x | 6.87x | 9.68x | 5.47x | 7.17x | 10.0x | 7.06x | — | — (pre-split wall only) |
| `wave-11` | 114/118 | 6.81x | 4.89x | 6.80x | 9.12x | 5.68x | 6.69x | 9.13x | 7.16x | — | — (pre-split wall only) |
| `wave-12` | 114/118 | 6.81x | 4.38x | 6.86x | 9.70x | 5.61x | 6.40x | 9.07x | 7.81x | — | — (pre-split wall only) |
| `wave-13` | 114/118 | 5.91x | 4.30x | 5.71x | 8.16x | 4.63x | 5.80x | 8.37x | 6.32x | — | — (pre-split wall only) |
| `wave-14` | 114/118 | 6.16x | 4.43x | 5.98x | 8.28x | 5.10x | 5.90x | 8.22x | 6.80x | — | — (pre-split wall only) |
| `wave-15` | 114/118 | 5.62x | 4.30x | 5.44x | 7.66x | 4.69x | 5.40x | 8.00x | 6.06x | — | — (pre-split wall only) |
| `wave-16` | 114/118 | 6.94x | 4.85x | 7.04x | 9.75x | 5.62x | 6.83x | 8.25x | 7.57x | — | — (pre-split wall only) |
| `wave-17` | 114/118 | 6.90x | 4.67x | 6.89x | 9.76x | 5.47x | 6.83x | 8.28x | 7.49x | — | — (pre-split wall only) |
| `wave-18` | 114/118 | 7.21x | 5.03x | 7.24x | 9.84x | 5.91x | 7.11x | 8.46x | 7.84x | — | — (pre-split wall only) |
| `wave-19` | 114/118 | 5.35x | 3.84x | 5.30x | 7.54x | 4.29x | 5.23x | 6.52x | 5.89x | — | — (pre-split wall only) |
| `wave-20` | 114/118 | 5.33x | 3.87x | 5.25x | 7.66x | 4.31x | 5.21x | 6.10x | 5.96x | — | — (pre-split wall only) |
| `wave-21` | 114/118 | 6.41x | 4.51x | 6.41x | 8.80x | 5.03x | 6.33x | 7.40x | 7.09x | — | — (pre-split wall only) |
| `wave-25` | 114/118 | 6.11x | n/a | n/a | n/a | 4.95x | 6.28x | 7.20x | 6.16x | — | — (pre-split wall only) |
| `wave-26b` | 114/118 | 6.06x | 3.66x | 6.29x | 8.51x | 4.92x | 6.26x | 7.07x | 6.09x | — | — (pre-split wall only) |
| `wave-27` | 114/118 | 6.47x | 4.17x | 6.63x | 8.92x | 5.35x | 6.69x | 7.56x | 6.44x | — | — (pre-split wall only) |
| `wave-22a` | 114/118 | 6.17x | 3.68x | 6.38x | 8.63x | 5.00x | 6.38x | 7.23x | 6.19x | — | — (pre-split wall only) |
| `wave-21b` | 114/118 | 6.07x | 3.69x | 6.24x | 8.49x | 4.98x | 6.30x | 6.90x | 6.06x | — | — (pre-split wall only) |
| `wave-28` | 114/118 | 6.14x | 3.70x | 6.35x | 8.63x | 5.03x | 6.36x | 7.00x | 6.14x | — | — (pre-split wall only) |
| `wave-26a` | 114/118 | 6.59x | 4.24x | 6.77x | 9.05x | 5.41x | 6.82x | 7.50x | 6.58x | — | — (pre-split wall only) |
| `wave-24` | 114/118 | 6.36x | 3.94x | 6.58x | 9.03x | 5.08x | 6.58x | 7.16x | 6.47x | — | — (pre-split wall only) |
| `wave-28d` | 114/118 | 6.34x | 4.05x | 6.51x | 8.97x | 5.12x | 6.59x | 7.04x | 6.38x | — | — (pre-split wall only) |
| `wave-29` | 114/118 | 6.70x | 4.36x | 6.95x | 9.32x | 5.54x | 6.97x | 7.55x | 6.64x | — | — (pre-split wall only) |
| `wave-28c` | 114/118 | 6.26x | 4.09x | 6.44x | 8.94x | 5.13x | 6.50x | 6.87x | 6.26x | — | — (pre-split wall only) |
| `wave-30` | 114/118 | 6.54x | 4.33x | 6.77x | 8.88x | 5.46x | 6.85x | 7.13x | 6.42x | — | — (pre-split wall only) |
| `wave-31` | 114/118 | 5.98x | 3.84x | 6.27x | 8.35x | 4.86x | 6.26x | 6.69x | 5.92x | — | — (pre-split wall only) |
| `wave-32` | 114/118 | 6.23x | 3.98x | 6.36x | 8.62x | 4.87x | 6.59x | 6.91x | 6.18x | — | — (pre-split wall only) |
| `wave-33` | 114/118 | 6.63x | 4.40x | 7.02x | 8.95x | 5.23x | 7.10x | 7.47x | 6.37x | — | — (pre-split wall only) |
| `wave-33c` | 114/118 | 6.69x | 4.48x | 7.08x | 9.06x | 5.21x | 7.16x | 7.42x | 6.49x | — | — (pre-split wall only) |
| `wave-33d` | 114/118 | 6.75x | 4.41x | 7.08x | 9.19x | 5.27x | 7.13x | 7.41x | 6.69x | — | — (pre-split wall only) |
| `wave-34a` | 114/118 | 6.64x | 4.23x | 6.97x | 9.63x | 5.03x | 7.03x | 7.17x | 6.70x | — | — (pre-split wall only) |
| `wave-34b` | 114/118 | 6.63x | 4.24x | 6.88x | 9.58x | 5.06x | 6.99x | 7.26x | 6.70x | — | — (pre-split wall only) |
| `wave-34d` | 114/118 | 6.90x | 4.36x | 7.21x | 10.2x | 5.21x | 7.23x | 8.24x | 6.93x | — | — (pre-split wall only) |
| `wave-34k` | 114/118 | 7.03x | 4.49x | 7.34x | 10.3x | 5.63x | 7.22x | 7.52x | 7.29x | — | — (pre-split wall only) |
| `wave-29s` | 114/118 | 7.13x | 4.76x | 7.50x | 9.84x | 5.51x | 7.53x | 7.84x | 7.12x | — | — (pre-split wall only) |
| `wave-35d` | 114/118 | 6.53x | 4.15x | 6.67x | 9.31x | 5.14x | 6.97x | 7.09x | 6.35x | — | — (pre-split wall only) |
| `wave-35h` | 114/118 | 6.05x | 3.89x | 6.27x | 8.35x | 4.66x | 6.50x | 6.81x | 5.86x | — | — (pre-split wall only) |
| `wave-35i` | 114/118 | 5.98x | 3.94x | 6.20x | 8.33x | 4.61x | 6.39x | 6.86x | 5.81x | — | — (pre-split wall only) |
| `wave-36` | 114/118 | 5.86x | 3.39x | 6.27x | 8.58x | 4.35x | 6.26x | 5.38x | 6.08x | — | — (pre-split wall only) |
| `wave-37` | 114/118 | 5.47x | 3.40x | 5.73x | 7.93x | 4.15x | 5.89x | 4.78x | 5.59x | — | — (pre-split wall only) |
| `wave-38` | 114/118 | 5.71x | 3.51x | 6.10x | 8.10x | 4.36x | 6.26x | 5.30x | 5.57x | — | — (pre-split wall only) |
| `wave-39` | 114/118 | 5.91x | 3.74x | 6.25x | 8.48x | 4.53x | 6.49x | 5.20x | 5.80x | — | — (pre-split wall only) |
| `wave-40` | 114/118 | 19.9x | 11.8x | 22.4x | 31.0x | 15.5x | 23.2x | 18.1x | 17.3x | — | — (pre-split wall only) |
| `wave-43` | 103/118 | 21.1x | 12.4x | 23.5x | 36.3x | 16.2x | 24.5x | 18.3x | 18.7x | — | — (pre-split wall only) |
| `wave-44` | 112/118 | 18.9x | 9.84x | 22.1x | 32.9x | 15.8x | 23.0x | 14.8x | 15.2x | — | — (pre-split wall only) |
| `2026-12-01-post-865aa0f49-w94z` | 113/118 | 24.0x | 14.6x | 26.8x | 39.9x | 19.9x | 27.9x | 21.3x | 20.6x | — | — (pre-split wall only) |
| `2026-12-02-post-527db397b-w94z` | 114/118 | 21.1x | 12.7x | 24.1x | 35.7x | 16.6x | 24.7x | 19.0x | 18.3x | — | train 210.3 (full) / startup — |
| `2026-12-06-post-9ed229a39-s65` | 114/118 | 21.2x | 12.4x | 23.6x | 36.0x | 16.8x | 24.7x | 18.9x | 18.5x | — | train 4,655.4 (full) / startup — |
| `2026-12-15-post-839e2c15a-s68` | 79/118 | 31.5x | 22.2x | 32.3x | 44.6x | 29.5x | 32.1x | 44.6x | 31.4x | — | train 4.83 (disabled) / startup — |
| `2026-12-16-post-8223ce7f6-s69` | 116/118 | 38.0x | 25.5x | 37.2x | 56.0x | 32.2x | 39.0x | 50.4x | 37.0x | 47.0x | train 6.00 (disabled) / startup 66.70 |
| `2026-12-18-post-f69a7022a-s70` | 115/118 | 37.8x | 25.3x | 36.7x | 56.6x | 32.3x | 38.7x | 51.6x | 36.3x | 47.1x | train 5.74 (disabled) / startup 66.26 |
| `2026-12-19-post-201142d52-s71` | 116/118 | 37.1x | 24.1x | 37.1x | 57.7x | 33.6x | 38.6x | 39.8x | 35.7x | 46.0x | train 4.86 (disabled) / startup 65.40 |
| `2026-12-19-post-b47ab1183-s72` | 116/118 | 35.8x | 23.8x | 36.7x | 55.9x | 31.2x | 37.8x | 40.4x | 33.7x | 44.5x | train 4.86 (disabled) / startup 66.23 |
| `2026-12-20-post-ff6e5a046-s73` | 116/118 | 36.2x | 24.2x | 37.6x | 55.7x | 30.5x | 39.0x | 41.2x | 33.4x | 45.1x | train 4.88 (disabled) / startup 65.89 |
| `2026-12-20-post-698157bd9-s74` | 116/118 | 35.8x | 23.9x | 37.1x | 53.7x | 32.5x | 37.6x | 39.4x | 33.6x | 44.5x | train 4.95 (disabled) / startup 66.37 |
| `2026-12-21-post-3c615d505-s75` | 116/118 | 35.3x | 23.6x | 36.1x | 52.0x | 30.4x | 37.7x | 39.4x | 32.7x | 43.8x | train 4.99 (disabled) / startup 66.33 |
| `2026-12-21-post-588fc3237-s76` | 116/118 | 34.4x | 22.7x | 35.3x | 53.8x | 29.4x | 36.4x | 38.8x | 32.5x | 42.7x | train 5.11 (disabled) / startup 65.61 |
| `2026-12-21-post-96d120dd1-s77` | 116/118 | 34.2x | 23.6x | 35.1x | 51.9x | 29.3x | 36.4x | 38.1x | 32.0x | 42.4x | train 5.11 (disabled) / startup 64.08 |
| `2026-12-21-post-11414966e-s78` | 116/118 | 35.2x | 23.4x | 36.8x | 53.1x | 29.4x | 37.5x | 37.6x | 33.5x | 43.5x | train 4.98 (disabled) / startup 64.01 |
| `2026-12-21-post-91817210d-s79` | 116/118 | 34.4x | 23.5x | 34.7x | 51.3x | 29.9x | 36.6x | 35.9x | 32.5x | 42.6x | train 5.02 (disabled) / startup 64.42 |
| `2026-12-22-post-7c4f0b2b8-s80` | 116/118 | 33.9x | 23.3x | 34.8x | 51.2x | 28.7x | 36.1x | 36.0x | 32.4x | 42.0x | train 4.93 (disabled) / startup 64.07 |
| `2026-12-22-post-997b7a16a-s81` | 116/118 | 34.3x | 23.6x | 35.0x | 52.0x | 30.0x | 36.4x | 36.8x | 32.4x | 42.5x | train 4.98 (disabled) / startup 64.02 |
| `2026-12-22-post-7009312d4-s82` | 116/118 | 34.7x | 23.1x | 35.9x | 53.9x | 31.8x | 36.7x | 37.7x | 32.2x | 43.0x | train 5.57 (disabled) / startup 64.22 |
| `2026-12-23-post-b42448dab-s83` | 116/118 | 31.3x | 20.8x | 33.5x | 47.5x | 28.0x | 34.8x | 36.2x | 26.4x | 38.7x | train 5.45 (disabled) / startup 63.98 |
| `2026-12-23-post-2f2569c62-s84` | 116/118 | 34.7x | 23.4x | 37.4x | 51.5x | 31.5x | 38.6x | 39.8x | 29.1x | 43.1x | train 5.44 (disabled) / startup 64.20 |


## 4b · NoFib speed stratification (`fast` / `norm` / `slow`)

_Temurin and GraalVM NoFib geomeans stratified by input-size speed. `fast` is the canonical longitudinal slot; `norm` / `slow` grow input sizes to cancel cold-start effects (marginal `ΔJVM/ΔNat`) and expose superlinear RTS/GC scaling. Speeds missing on the latest snapshot show the latest earlier value (`last:`) or an explicit never-run note. Denominator: 118 upstream GHC NoFib programs (15 imaginary + 35 real + 8 shootout + 60 spectral)._

### Speed-stratified summary (latest snapshot: `2026-12-23-post-2f2569c62-s84`)

| Speed | Runtime | Passed / Total | Geomean | log10 | p10 / p50 / p90 | imaginary | real | shootout | spectral |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `fast` | Temurin | 116/118 | 34.7x (116/118 · partial) | 1.540 | 23.4x / 37.4x / 51.5x | 31.5x | 29.1x | 39.8x | 38.6x |
| `fast` | GraalVM | 116/118 | 42.5x (116/118 · partial) | 1.628 | 24.5x / 46.1x / 66.1x | 35.9x | 35.0x | 44.3x | 49.2x |
| `norm` | Temurin | — | last: 10.9x @ `2026-12-06-post-9ed229a39-s65` (113/118 · partial) | — | — | — | — | — | — |
| `norm` | GraalVM | — | last: 13.7x @ `2026-12-06-post-9ed229a39-s65` (115/118 · partial) | — | — | — | — | — | — |
| `slow` | Temurin | — | last: 6.83x @ `2026-12-01-post-865aa0f49-w94z` (108/118 · partial) | — | — | — | — | — | — |
| `slow` | GraalVM | — | last: 9.85x @ `wave-40` (103/118 · partial) | — | — | — | — | — | — |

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
| `2026-11-29-post-wave43-darwin3` | `260181df0` | 21.1x | 11.0x | n/a | 25.5x | 13.6x | n/a |
| `2026-11-30-post-wave44-darwin4` | `8450ed3fe` | 18.9x | 9.85x | n/a | n/a | 12.2x | n/a |
| `2026-11-30-post-w34z-darwin4` | `e314230a5` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-11-30-post-d7fc4af90-w94` | `d7fc4af90` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-01-post-865aa0f49-w94z` | `865aa0f49` | 24.0x | 11.0x | 6.83x | 27.7x | 13.8x | n/a |
| `2026-12-02-post-527db397b-w94z` | `527db397b` | 21.1x | n/a | n/a | n/a | 13.3x | n/a |
| `2026-12-03-post-e2943daad-w94z` | `e2943daad` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-04-post-7127e0f8e-w94z` | `7127e0f8e` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-04-post-07dac20b8-w94z` | `07dac20b8` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-04-post-02136cf07-b100` | `02136cf07` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-06-post-75cd26010-b126` | `75cd26010` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-06-post-9ed229a39-s65` | `9ed229a39` | 21.2x | 10.9x | n/a | 25.2x | 13.7x | n/a |
| `2026-12-06-post-8468f4175-s66` | `8468f4175` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-11-post-3aeaa4664-s67` | `3aeaa4664` | n/a | n/a | n/a | n/a | n/a | n/a |
| `2026-12-15-post-839e2c15a-s68` | `839e2c15a` | 31.5x | n/a | n/a | n/a | n/a | n/a |
| `2026-12-16-post-8223ce7f6-s69` | `8223ce7f6` | 38.0x | n/a | n/a | 51.1x | n/a | n/a |
| `2026-12-18-post-f69a7022a-s70` | `f69a7022a` | 37.8x | n/a | n/a | 49.2x | n/a | n/a |
| `2026-12-19-post-201142d52-s71` | `201142d52` | 37.1x | n/a | n/a | 46.7x | n/a | n/a |
| `2026-12-19-post-b47ab1183-s72` | `b47ab1183` | 35.8x | n/a | n/a | 45.9x | n/a | n/a |
| `2026-12-20-post-ff6e5a046-s73` | `ff6e5a046` | 36.2x | n/a | n/a | 45.6x | n/a | n/a |
| `2026-12-20-post-698157bd9-s74` | `698157bd9` | 35.8x | n/a | n/a | 46.2x | n/a | n/a |
| `2026-12-21-post-3c615d505-s75` | `3c615d505` | 35.3x | n/a | n/a | 45.8x | n/a | n/a |
| `2026-12-21-post-588fc3237-s76` | `588fc3237` | 34.4x | n/a | n/a | 44.6x | n/a | n/a |
| `2026-12-21-post-96d120dd1-s77` | `96d120dd1` | 34.2x | n/a | n/a | 44.9x | n/a | n/a |
| `2026-12-21-post-11414966e-s78` | `11414966e` | 35.2x | n/a | n/a | 44.9x | n/a | n/a |
| `2026-12-21-post-91817210d-s79` | `91817210d` | 34.4x | n/a | n/a | 44.0x | n/a | n/a |
| `2026-12-22-post-7c4f0b2b8-s80` | `7c4f0b2b8` | 33.9x | n/a | n/a | 43.6x | n/a | n/a |
| `2026-12-22-post-997b7a16a-s81` | `997b7a16a` | 34.3x | n/a | n/a | 43.9x | n/a | n/a |
| `2026-12-22-post-7009312d4-s82` | `7009312d4` | 34.7x | n/a | n/a | 42.7x | n/a | n/a |
| `2026-12-23-post-b42448dab-s83` | `b42448dab` | 31.3x | n/a | n/a | 40.4x | n/a | n/a |
| `2026-12-23-post-2f2569c62-s84` | `2f2569c62` | 34.7x | n/a | n/a | 42.5x | n/a | n/a |


## NoFib input-size / time scaling (fast · norm · slow)

No directly measured multi-speed NoFib scaling data yet — ratio-projected series quarantined under INV-TEST-004


## Multi-backend summary (shared 1.00x native baseline)

| Snapshot | Temurin warm | GraalVM warm | CoreCLR 10 warm | CoreCLR 10 cold | R2R cold | NativeAOT warm | LLVM Phase B warm | Wasmtime 47 warm |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-20-post-wave29s-darwin3` | 1.32x (35/39) | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave35h-darwin4` | 1.28x (35/39) | 1.44x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave35i-darwin4` | 1.27x (35/39) | 1.50x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-23-post-wave36-w29ag-darwin3` | 1.25x (35/39) | 1.41x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave37-darwin4` | 1.28x (35/39) | 1.36x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave38-darwin4` | 1.27x (35/39) | 1.34x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-24-post-wave39-darwin4` | 1.18x (35/39) | 1.23x (35/35 warm-eligible (+4 cold-only)) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) |
| `2026-11-29-post-wave43-darwin3` | 1.46x (34/39) | 1.47x (34/53 warm-eligible (+4 cold-only)) | 0.69x (4/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.34x (14/53 warm-eligible (+4 cold-only)) | n/a |
| `2026-12-01-post-865aa0f49-w94z` | 1.48x (37/39) | 2.22x (37/53 warm-eligible (+4 cold-only)) | 0.49x (5/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.38x (29/53 warm-eligible (+4 cold-only)) | 0.64x (5/53 warm-eligible (+4 cold-only)) |
| `2026-12-04-post-7127e0f8e-w94z` | 1.33x (36/39) | 2.36x (36/53 warm-eligible (+4 cold-only)) | 0.44x (5/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.34x (28/53 warm-eligible (+4 cold-only)) | 0.73x (5/53 warm-eligible (+4 cold-only)) |
| `2026-12-04-post-07dac20b8-w94z` | 1.36x (36/39) | 2.51x (36/53 warm-eligible (+4 cold-only)) | 0.45x (5/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.47x (28/53 warm-eligible (+4 cold-only)) | 0.81x (5/53 warm-eligible (+4 cold-only)) |
| `2026-12-04-post-02136cf07-b100` | 1.45x (36/39) | 2.70x (36/53 warm-eligible (+4 cold-only)) | 0.48x (5/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.39x (28/53 warm-eligible (+4 cold-only)) | 0.83x (5/53 warm-eligible (+4 cold-only)) |
| `2026-12-06-post-75cd26010-b126` | 1.48x (36/39) | 2.36x (36/53 warm-eligible (+4 cold-only)) | 3.48x (11/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.46x (28/53 warm-eligible (+4 cold-only)) | 0.76x (5/53 warm-eligible (+4 cold-only)) |
| `2026-12-06-post-9ed229a39-s65` | 1.36x (36/39) | 2.12x (36/53 warm-eligible (+4 cold-only)) | 3.37x (11/53 warm-eligible (+4 cold-only)) | n/a | n/a | n/a (pending canonical .hs compile — INV-TEST-004) | 1.49x (28/53 warm-eligible (+4 cold-only)) | 0.88x (5/53 warm-eligible (+4 cold-only)) |

## Matched-cells head-to-head (`2026-12-06-post-9ed229a39-s65`)

_Latest snapshot `2026-12-23-post-2f2569c62-s84` has no verified backend data; showing the most recent canonical snapshot `2026-12-06-post-9ed229a39-s65` (carried forward)._

Each backend's geomean over the exact intersection of 5 cells resolved on every backend below (`log10(Target/Native) == 0.0` is parity).

| Backend | Overall geomean | Matched geomean | Matched cells | Resolved cells |
| --- | --- | --- | --- | --- |
| Temurin 25 | 1.36x | 1.29x | 5 | 36 |
| GraalVM 25 | 2.12x | 3.49x | 5 | 36 |
| CoreCLR 10 | 3.37x | 0.39x | 5 | 11 |
| LLVM Phase B | 1.49x | 0.63x | 5 | 28 |
| Wasmtime 47 | 0.88x | 0.88x | 5 | 5 |
| NativeAOT | n/a (pending canonical .hs compile — INV-TEST-004) | n/a (pending canonical .hs compile — INV-TEST-004) | 0 | 0 |

Commit cohort: mixed-commit carry-forward (Temurin 25/GraalVM 25 @ 2f2569c62 · CLR (.NET 10)/LLVM BC/WasmGC @ 9ed229a39).

### Category spider (per-category geomean vs native)

| Category | Temurin 25 | GraalVM 25 | CoreCLR 10 | LLVM Phase B | Wasmtime 47 |
| --- | --- | --- | --- | --- | --- |
| Arith & Bignum | 8.84x (15/15) | 9.51x (15/15) | 0.37x (6/15) | 2.36x (14/15) | 0.88x (5/15) |
| Strings & Arrays | 5.34x (6/6) | 5.40x (6/6) | 47.4x (5/6) | 1.28x (5/6) | n/a |
| Higher-Order & Laziness | 5.64x (4/4) | 10.1x (4/4) | n/a | 1.54x (4/4) | n/a |
| Concurrency & STM | 8.70x (5/5) | 13.8x (5/5) | n/a | n/a | n/a |
| Cold Startup | 95.3x (4/4) | 111x (4/4) | n/a | n/a | n/a |
| NoFib | 34.7x (116/118) | 42.5x (116/118) | n/a | n/a | n/a |

### Coverage accounting (Why N < M)

Warm-eligible denominator: cold-only single-shot cells are excluded by design. Present cold-only: `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`. Snapshot-absent cold-only: none.

- Temurin 25: 31/31 warm-eligible
- GraalVM 25: 31/31 warm-eligible
- CoreCLR 10: 11/53 warm-eligible; timeout (3): `atomic-primops-cas:default`, `mvar-pingpong:default`, `thread-ring:default`; compile-fail (20): `alex-happy-parsec-frontends:parsec`, `alex-happy-parsec-frontends:table-driven`, `binary-protocol-codec:default`, `carry-overflow:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `huffman-codec-roundtrip:default`, `lsm-sorted-run-merge:heap-merge`, `lsm-sorted-run-merge:two-way`, `mtl-service-pipeline:default`, `nqueens:default`, `rb-tree-map:default`, `self-codegen-corpus:default`, `stm-contended-bank:default`, `stm-orderbook-p99:default`, `tail-sum:integer-tail`, `text-utf8-pipeline:default`, `thunk-sieve:default`, `word-bitops:direct`, `word-bitops:wrapper`; unsupported-primop (19): `bernoulli:default`, `bignum-arith-show:arith`, `bignum-arith-show:show`, `bytestring-builder-binary:default`, `exception-catch-unwind:async`, `exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:foreignptr-finalize`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `graph-shortest-path:bellman-ford`, `graph-shortest-path:dijkstra`, `incremental-ast-transform:const-fold`, `incremental-ast-transform:inline-let`, `integer-divmod:default`, `json-parse-render:default`, `thread-enumerate:default`, `wheel-sieve1:default`
- LLVM Phase B: 27/53 warm-eligible; timeout (1): `bytestring-builder-binary:default`; compile-fail (14): `alex-happy-parsec-frontends:parsec`, `alex-happy-parsec-frontends:table-driven`, `bignum-arith-show:arith`, `binary-protocol-codec:default`, `ffi-downcall-upcall:callback`, `huffman-codec-roundtrip:default`, `lsm-sorted-run-merge:heap-merge`, `lsm-sorted-run-merge:two-way`, `mtl-service-pipeline:default`, `mvar-pingpong:default`, `self-codegen-corpus:default`, `stm-orderbook-p99:default`, `text-utf8-pipeline:default`, `thread-ring:default`; unsupported-primop (11): `atomic-primops-cas:default`, `exception-catch-unwind:async`, `exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`, `graph-shortest-path:bellman-ford`, `graph-shortest-path:dijkstra`, `incremental-ast-transform:const-fold`, `incremental-ast-transform:inline-let`, `json-parse-render:default`, `stm-contended-bank:default`, `thread-enumerate:default`
- Wasmtime 47: 5/53 warm-eligible; compile-fail (12): `alex-happy-parsec-frontends:parsec`, `alex-happy-parsec-frontends:table-driven`, `binary-protocol-codec:default`, `huffman-codec-roundtrip:default`, `lsm-sorted-run-merge:heap-merge`, `lsm-sorted-run-merge:two-way`, `mtl-service-pipeline:default`, `self-codegen-corpus:default`, `stm-orderbook-p99:default`, `tail-sum:int64`, `tail-sum:integer-tail`, `text-utf8-pipeline:default`; unsupported-primop (36): `addr-scan-copy:default`, `atomic-primops-cas:default`, `bernoulli:default`, `bignum-arith-show:arith`, `bignum-arith-show:show`, `bytearray-compare-copy:copy`, `bytearray-compare-copy:eq`, `bytearray-compare-copy:first-diff`, `bytearray-compare-copy:last-diff`, `bytestring-builder-binary:default`, `carry-overflow:default`, `exception-catch-unwind:async`, `exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:foreignptr-finalize`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `graph-shortest-path:bellman-ford`, `graph-shortest-path:dijkstra`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `incremental-ast-transform:const-fold`, `incremental-ast-transform:inline-let`, `integer-divmod:default`, `json-parse-render:default`, `mvar-pingpong:default`, `nqueens:default`, `rb-tree-map:default`, `stm-contended-bank:default`, `thread-enumerate:default`, `thread-ring:default`, `thunk-sieve:default`, `wheel-sieve1:default`, `word-bitops:direct`, `word-bitops:wrapper`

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

_Standalone paired A/B runs (baseline flags off vs a single feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` flags cells the experiment arm unilaterally dropped; `[!] native drift >2%` flags native-denominator drift._

| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Reconsider when | Key Cell Deltas / Notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `iso-01-scalar-return-abi` | ISO-01 · Scalar Product/Sum Return ABI (`-Dghcjvm.codegen.scalarReturnAbi=true`) | `d75ab3334` | 14.4x → 15.2x (+5.4%) | 14.4x → 15.1x (+4.4%) | 27.3x → 31.7x (+16.0%) | 34.7x → 39.0x (+12.3%) | **OPT-IN** | Single-scalar static returns promoted via Wave 23 `$unboxed`; reconsider multi-slot / unboxed-sum returns in Wave 30 (`-O2` cross-JAR unfoldings) and Wave 33 (Valhalla `value class` carriers). | `tail-sum:int64` -8.6% · `bspt` +35.9%; Speeds up `tail-sum:int64` (`-8.4%`), but polymorphic return guards bloat mixed callers (`rb-tree-map`, `json-parse-render`); superseded by Wave 23 static `$unboxed` sibling workers. |
| `iso-02a-bounded-direct-tail` | ISO-02a · Depth-Bounded Direct Cross-Function Tail Calls (`-Dghcjvm.codegen.boundedDirectTail=true`, `tailBudget=24`) | `5fa39064d` | 14.4x → 14.0x (-2.9%) | 14.4x → 13.9x (-3.9%) | 27.3x → 26.6x (-2.5%) | 34.7x → 34.3x (-1.1%) | **PROMOTE** | Promoted to default (Wave 22A); re-tune `tailBudget=24` only if `JstgOpt` `LambdaLiftPass` + `$jvmDirect` materially alters residual cross-function call depth. | `tail-sum:int64` -17.5% · `sorting` +3.4%; Across-the-board winner: `tail-sum:int64` `-17.5%`, `json-parse-render` `-5.2%`, `rewrite` `-8.5%` (faster on 9/10 NoFib); queued for Wave 22A promotion. |
| `iso-02b-immediate-return-cont` | ISO-02b · Immediate-Return Continuation Bypass (`-Dghcjvm.codegen.immediateReturnCont=true`) | `da9504d2b` | 1.39x → 1.38x (-0.2% ratio, -0.2% JVM) · shared native | 1.38x → 1.39x (+0.2% ratio, +0.1% JVM) · shared native | 27.3x → 28.5x (+4.4%) | 34.7x → 36.7x (+5.7%) | **OPT-IN** | Reconsider after Wave 28–29 `JstgOpt` passes shrink caller bytecode, scoped strictly to tiny leaf scrutinees that stay below HotSpot C2 inline budgets. | `rewrite` -16.0% · `symalg` +11.7%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, compiler_java_opts + 2-seed canary verified): Temurin warm -0.21% (1.387x -> 1.384x: cancel-O0 -6.5%, bytestring-builder -5.0%, bignum:arith -2.5%, tak -2.4%), GraalVM warm +0.20% (bytestring-builder -7.1%, fusion +9.1%). Kept opt-in. |
| `iso-03a-single-entry-thunk` | ISO-03a · Non-Updating `"single-entry"` One-Shot Thunks (`-Dghcjvm.codegen.singleEntryThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.3%) | 14.4x → 13.7x (-4.9%) | 27.3x → 26.8x (-2.0%) | 34.7x → 34.6x (-0.2%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if GHC demand / one-shot cardinality metadata changes. | `tail-sum:int64` -23.6% · `anna` +3.8%; Strong winner across Temurin & GraalVM: `tail-sum:int64` `-21.0%` (`-23.5%` Graal), `higher-order-pap:fusion` `-3.7%`, `nqueens` `-2.5%`, `rewrite` `-18.6%`; queued for Wave 22A promotion. |
| `iso-03b-selector-thunk` | ISO-03b · RTS `SelectorThunk` Graph Shortening (`-Dghcjvm.codegen.selectorThunk=true`) | `bf856abd7` | 14.4x → 13.8x (-4.1%) | 14.4x → 13.8x (-4.3%) | 27.3x → 27.3x (+0.0%) | 34.7x → 34.7x (+0.1%) | **PROMOTE** | Promoted to default (Wave 22A); revisit only if runtime-private `Closure` / `Con` field layout changes (`INV-COMP-005`). | `tail-sum:int64` -22.2% · `bspt` +4.9%; Strong warm winner: `higher-order-pap:fusion` `-6.8%`, `tail-sum:int64` `-20.5%`, `rewrite` `-7.1%` (`-15.7%` Graal); queued for Wave 22A promotion. |
| `iso-04a-manifest-condy` | ISO-04a · CONSTANT_Dynamic Manifest Statics (-Dghcjvm.codegen.manifestCondy=true) | `8eb031009` | 12.2x → 12.2x (-0.4% ratio, -0.4% JVM) · shared native | 12.4x → 12.4x (+0.1% ratio, +0.1% JVM) · shared native | 6.63x → 6.46x (-2.5% ratio, +0.4% JVM) · shared native · [!] native drift >2% (`anna`, `parser`, `scs`, `symalg`, `veritas`) | 8.47x → 8.59x (+1.5% ratio, -0.1% JVM) · shared native · [!] native drift >2% (`parser`, `rewrite`, `symalg`) | **PROMOTE** | Promoted into Wave 22B manifest-paired statics; reconsider bulk cross-module `CONSTANT_Dynamic` only with hot-edge filtering (avoiding Wave 23's 503k constant-pool cold tax). | `symalg` -32.5% · `parser` +21.7%; Compile-time CONSTANT_Dynamic settled manifest Con/Info descriptors (-Dghcjvm.codegen.manifestCondy=true, cafBootstrap=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, 100% -XX:AOTCache-clean): Temurin 25 warm 12.25x -> 12.20x (-0.4% ratio & JVM: unsafe-downcall -22.8%, safe-downcall -6.0%, bignum:show -4.9%, callback -4.1%, atomic-primops-cas -3.7%); GraalVM 25 warm 12.43x -> 12.44x (+0.1% GM, -0.16% total JVM: fusion -4.6%, rb-tree-map -3.8%, callback -3.2%); Temurin NoFib-13 6.63x -> 6.46x (-2.5% ratio, +0.4% JVM); GraalVM NoFib-13 -0.1% JVM (eliminating ISO-09 +57.7% load-time rewrite penalty). Promoted into Wave 22B LinkerCondyBootstrap. |
| `iso-04b-caf-bootstrap` | ISO-04b · Self-Sealing CAF MutableCallSite (-Dghcjvm.codegen.cafBootstrap=true) | `8eb031009` | 12.2x → 12.4x (+1.2% ratio, +1.1% JVM) · shared native | 12.4x → 12.4x (-0.1% ratio, -0.0% JVM) · shared native | 6.63x → 6.62x (-0.1% ratio, +0.1% JVM) · shared native · [!] native drift >2% (`boyer`, `parser`) | 8.47x → 8.65x (+2.2% ratio, +0.3% JVM) · shared native · [!] native drift >2% (`bspt`, `parser`, `rewrite`, `scs`) | **OPT-IN** | Reconsider only if multi-module CLI/server workloads show `CafEntry` lookup hotness after Wave 30 cross-module specialization. | `ffi-downcall-upcall:foreignptr-finalize` -15.9% · `ffi-downcall-upcall:foreignptr-finalize` +40.9%; Self-sealing CAF MutableCallSite with batched syncAll (-Dghcjvm.codegen.cafBootstrap=true, manifestCondy=false; 34/34 warm & 13/13 NoFib byte-identical, 0 crashes, L4/L5 async-revert & no-<clinit> checks green): GraalVM 25 warm 12.43x -> 12.42x (-0.10% ratio, -0.05% JVM); Temurin 25 NoFib-13 6.63x -> 6.62x (-0.14% ratio, +0.14% JVM); GraalVM 25 NoFib-13 +0.32% JVM; Temurin 25 warm 12.25x -> 12.39x (+1.18% ratio, +1.11% JVM due to per-CAF MutableCallSite bootstrap + MH indirection vs statics[k] + instanceof Con peek). Retained opt-in (-Dghcjvm.codegen.cafBootstrap=true, default=false). |
| `iso-05-sealed-flat-pap` | ISO-05 Sealed Flat Pap Split (64B -> 24-32B, flat-preserving adopt + shapeTag tableswitch) | `d26c30d40` | 12.5x → 12.3x (-1.5% ratio, -1.5% JVM) · shared native | 12.6x → 12.5x (-1.0% ratio, -1.0% JVM) · shared native | 6.47x → 6.66x (+2.9% ratio, +1.0% JVM) · shared native · [!] native drift >2% (`binary-trees`, `symalg`) | 8.69x → 8.63x (-0.7% ratio, -0.1% JVM) · shared native · [!] native drift >2% (`binary-trees`, `bspt`) | **PROMOTE** | Promoted to default (Wave 26A); revisit flat-arity shapes only if >4-arg curried hot loops remain after Wave 30 specialization. | `tak:default` -28.4% · `binary-trees` +16.1%; W22C pre-benchmark fixes applied (flat-preserving Pap.adopt R1+R1->R2 / W1+W1->W2 / W1+R1->W1R1, Pap.shapeTag tableswitch avoiding TypeProfileWidth=2 megamorphism, branch-vs-W21-master comparator). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 12.50x -> 12.31x (-1.5% ratio & JVM: tak -22.6% [1.48x -> 1.15x], safe-downcall -20.1% [2.28x -> 1.82x], thread-enumerate -9.1%, unsafe-downcall -6.4%, atomic-primops-cas -4.1%, tail-sum:int64 -3.2%); GraalVM 25 warm 12.63x -> 12.50x (-1.0% ratio & JVM: foreignptr-finalize -18.0%, tak -13.0%, async -9.6%, tail-sum:int64 -4.3%); Graal NoFib-13 8.69x -> 8.63x (-0.7%); Temurin NoFib-13 +1.0% JVM. Promoted into Wave 26A (wide Con kept off). |
| `iso-06-tmc` | ISO-06 Tail Modulo Cons (dedicated Con.TmcR2 + storeStoreFence; final Con.R2.r1 restored) | `da9504d2b` | 1.39x → 1.39x (+0.4% ratio, +0.4% JVM) · shared native | 1.38x → 1.39x (+0.7% ratio, +0.7% JVM) · shared native | 6.99x → 7.06x (+1.0% ratio, -0.2% JVM) · shared native · [!] native drift >2% (`anna`, `rewrite`, `sorting`, `veritas`) | 9.15x → 9.09x (-0.7% ratio, -0.6% JVM) · shared native · [!] native drift >2% (`anna`, `parser`, `veritas`) | **OPT-IN** | Reconsider as an `opt :: MSTG -> MSTG` `TmcLoop` pass after `LambdaLiftPass` + `$jvmDirect` for strict-spine / non-fusable list builders (`++`, `mapAccumL`). | `tak:default` -8.4% · `thunk-sieve:default` +11.1%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, compiler_java_opts + 2-seed canary verified): tak -8.4% T / -6.2% G, cancel-O0 -7.0% T, bytestring-builder -6.3% T / -5.1% G; overall +0.43% T / +0.70% G. Kept opt-in for strict-spine builders. |
| `iso-07a-top-stack-cache` | ISO-07a · Scalar Top-of-Stack Ref Cache (-Dghcjvm.codegen.topStackCache=true, topR0..3) | `d7b465603` | 13.6x → 14.5x (+6.7% ratio, +6.8% JVM) · shared native · **CRASHED / INVALID** | 13.8x → 15.0x (+8.5% ratio, +8.4% JVM) · shared native · **CRASHED / INVALID** | 6.88x → 6.92x (+0.6% ratio, +0.0% JVM) · shared native · [!] native drift >2% (`boyer`, `parser`, `symalg`) | 8.93x → 8.86x (-0.8% ratio, -0.5% JVM) · shared native · [!] native drift >2% (`bspt`, `parser`, `rewrite`) | **REJECT** | Do not reconsider: structurally superseded as `JstgOpt` + `ShadowFrameLowering` + `$jvmDirect` keep live loop state in real JVM locals instead of `Fiber.rs`. | **CRASHED / INVALID (`exception-catch-unwind:cancel-O0`, `exception-catch-unwind:sync`)**; `stm-contended-bank:default` -14.2% · `ffi-downcall-upcall:safe-downcall` +51.0%; W22C pre-benchmark fixes applied (static final TOP_CACHE_ON, refs-only topR0..3 helpers, gated rsHighWater). Falsified on both correctness and throughput: unilateral 0/3 crashes on exception-catch-unwind:{sync,cancel-O0} (range-unwind misses cached topR slots), plus +6.7% Temurin warm (13.61x -> 14.52x) and +8.8% GraalVM warm (14.77x -> 16.07x) regression from topRCount/spillTopCache safe-point overhead; superseded by Wave 14 ShadowFrameLowering and Wave 24 $jvmDirect register locals. |
| `iso-07b-coalesced-stack-nulling` | ISO-07b · Safe-Point-Coalesced Stack Nulling (-Dghcjvm.rts.coalescedStackNulling=true) | `d7b465603` | 14.0x → 14.5x (+3.8% ratio, +3.9% JVM) · shared native | 14.2x → 14.7x (+3.7% ratio, +3.7% JVM) · shared native | 6.88x → 7.04x (+2.3% ratio, -0.5% JVM) · shared native · [!] native drift >2% (`anna`, `boyer`, `eff/S`, `parser`, `veritas`) | 8.93x → 8.98x (+0.6% ratio, -0.8% JVM) · shared native · [!] native drift >2% (`boyer`, `eff/S`, `rewrite`, `scs`, `sorting`, `veritas`) | **REJECT** | Do not reconsider: hot loops bypass `Fiber.rs` pushes via `$pureRec`/`$jvmDirect`, leaving `rsHighWater` tracking pure overhead on remaining frames. | `ffi-downcall-upcall:unsafe-downcall` -22.4% · `tail-sum:integer-tail` +26.9%; Safe-point-coalesced rs[rsp..rsHighWater] nulling (-Dghcjvm.rts.coalescedStackNulling=true vs false, Wave 22C static-final gated, 0 crashes across 34/34 warm & 13/13 NoFib): per-push rsHighWater tracking + bulk Arrays.fill at safe points regresses Temurin warm +3.8% (14.00x -> 14.54x) and GraalVM warm +3.7% (14.21x -> 14.73x) because ShadowFrameLowering + $pure/$jvmDirect already avoid stack pushes on hot loops; rejected. |
| `iso-07c-generational-zgc` | ISO-07c — JDK 25 Generational ZGC (-XX:+UseZGC) vs default G1GC | `da9504d2b` | 1.39x → 1.46x (+5.6% ratio, +8.2% JVM) · shared native | 1.38x → 1.48x (+7.3% ratio, +9.8% JVM) · shared native | 6.50x → 6.29x (-3.3% ratio, -3.7% JVM) · shared native · [!] native drift >2% (`parser`) | 8.23x → 8.20x (-0.3% ratio, -4.1% JVM) · shared native · [!] native drift >2% (`anna`, `eff/S`, `parser`, `rewrite`, `sorting`, `symalg`) | **OPT-IN** | Reconsider as default for allocation-heavy Tier-4 / `nofib/real` / server profiles once Wave 28–29 fusion & scalar passes strip short-lived boxing churn. | `tak:default` -49.1% · `ffi-downcall-upcall:unsafe-downcall` +171.2%; Wave 41 CompilerEpoch re-eval @ da9504d2b (34/34 warm byte-identical, 2-seed canary verified): tak -49.1% T / -42.0% G and integer-divmod -24.3% T / -23.2% G, but FFM critical(true) region-pinning regresses unsafe-downcall +129.5% T / +171.2% G and foreignptr +86.9% T (+5.56% T / +7.28% G overall). Confirmed opt-in only (--gc zgc for pure-allocation workloads). |
| `iso-08-eval-bootstrap-pic` | ISO-08 · Polymorphic `EvalBootstrap` Force-Site Inline Caches (`-Dghcjvm.codegen.evalBootstrap=true`) | `b5a502aed` | 15.3x → 17.9x (+17.3%) | 15.3x → 17.5x (+14.2%) | 26.3x → 28.0x (+6.5%) | n/a | **REJECT** | Reconsider only with compile-time monomorphic force-site proof (Wave 30 cross-module demand/type analysis); polymorphic `MethodHandle` PICs blow C2/Graal inline budgets. | `tail-sum:int64` -11.1% · `higher-order-pap:opaque-pap` +38.1%; Speeds up monomorphic `tail-sum:int64` (`-11.1%`), but `MethodHandle` PIC guards bloat C2/Graal inlining at polymorphic force sites (`opaque-pap`, `rb-tree-map`, `thunk-sieve`). |
| `iso-09-loader-condy-specialize` | ISO-09 `-Dghcjvm.loader.condySpecialize=true` (class-load Constant_Dynamic import fold) | `4fbdc6a96` | 11.1x → 10.8x (-3.2% ratio, -2.6% JVM) · [!] native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `exception-catch-unwind:async`, `ffi-downcall-upcall:callback`, `ffi-downcall-upcall:safe-downcall`, `ffi-downcall-upcall:unsafe-downcall`, `fib:default`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `rb-tree-map:default`, `stm-contended-bank:default`, `tak:default`) | 11.9x → 11.1x (-7.0% ratio, -4.7% JVM) · [!] native drift >2% (`bignum-arith-show:show`, `exception-catch-unwind:async`, `higher-order-pap:opaque-pap`, `stm-contended-bank:default`, `thunk-sieve:default`) | 6.41x → 10.1x (+57.7% ratio, +57.8% JVM) · [!] native drift >2% (`banner`, `bernouilli`, `binary-trees`, `boyer`, `cryptarithm1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `eliza`, `exp3_8`, `fibheaps`, `fish`, `gg`, `grep`, `hartel/genfft`, `hartel/ida`, `hartel/parstof`, `hartel/sched`, `hartel/wave4main`, `knights`, `lambda`, `lcss`, `multiplier`, `para`, `pic`, `reverse-complement`, `rewrite`, `scc`, `simple`, `sorting`, `sphere`) | 8.40x → 12.4x (+47.9% ratio, +49.7% JVM) · [!] native drift >2% (`banner`, `boyer`, `cichelli`, `compress`, `cryptarithm2`, `digits-of-e2`, `eff/CS`, `eliza`, `fibheaps`, `gamteb`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/genfft`, `hartel/ida`, `hartel/listcopy`, `hartel/parstof`, `hartel/sched`, `hartel/typecheck`, `hartel/wang`, `hidden`, `infer`, `knights`, `lambda`, `life`, `maillist`, `mandel2`, `mkhprog`, `multiplier`, `paraffins`, `pidigits`, `pretty`, `primes`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `spectral-norm`, `symalg`, `tak`, `veritas`) | **OPT-IN** | Class-load rewriting superseded by static manifest pairing (Wave 22B); reconsider build/link-time cross-JAR specialization in Wave 30 so cold start and `-XX:AOTCache` stay intact. | `ffi-downcall-upcall:safe-downcall` -43.5% · `pretty` +136.1%; GraalVM 25 warm -12.6% (12.71x -> 11.11x; -13.1% direct JVM wall); Temurin 25 warm flat (+1.9%); runtime ClassFile.transformClass on class load regresses cold-start (+81.8% Temurin cold 12.24x -> 22.25x, +89.4% Graal cold 12.64x -> 23.94x, +57.7% Temurin NoFib 6.41x -> 10.11x) and bypasses -XX:AOTCache. Kept opt-in (default false); link-time specialization moves to Wave 22B. |
| `iso-10-trace-jit` | ISO-10 · Runtime `TraceJIT` Hidden-Class Superblocks (`-Dghcjvm.rts.traceJit=true`) | `6fcf0567e` | 14.0x → 17.1x (+21.8% ratio, +21.9% JVM) · shared native | 14.2x → 17.5x (+22.8% ratio, +22.8% JVM) · shared native | 7.02x → 7.93x (+12.9% ratio, +11.6% JVM) · shared native · [!] native drift >2% (`eff/S`, `parser`, `scs`) | 9.01x → 9.94x (+10.3% ratio, +8.3% JVM) · shared native · [!] native drift >2% (`anna`, `binary-trees`, `eff/S`, `parser`, `symalg`) | **REJECT** | Do not reconsider on HotSpot/GraalVM: `JstgOpt` + `$pureRec`/`$jvmDirect` lower hot paths to C2/Graal method-JIT register loops, shrinking `Dispatcher` traffic every wave. | `eff/S` -3.2% · `higher-order-pap:fusion` +52.5%; W22C pre-benchmark fixes applied (lock-free hotness counters, 1-entry tryEnter cache, single-owner entry nursery buffering, per-step stepGate proof). 34/34 warm & 13/13 NoFib byte-identical (0 crashes): Temurin 25 warm 14.04x -> 17.10x (+21.8% ratio, +21.9% JVM: addr-scan-copy +41.1%, atomic-primops-cas +39.6%, tail-sum:int64 +38.7%, fusion +36.8%); GraalVM 25 warm 14.22x -> 17.47x (+22.8% ratio, +22.8% JVM); Temurin 25 NoFib-13 7.02x -> 7.93x (+12.9% ratio, +10.9% JVM); GraalVM 25 NoFib-13 9.01x -> 9.94x (+10.3% ratio, +8.3% JVM). Runtime Dispatcher block-trace recording/guards/side-exits lose to C2/Graal method-JIT inlining and static $pureRec/$unboxed/$jvmDirect lowering. |
| `iso-w41-01` | ISO-W41-01 · Stingy Allocation-Site Selector Peek (`-fstingy-selector-peek`) | `4c350c9dc` | 1.41x → 1.40x (-0.3% ratio, -0.3% JVM) · shared native | 1.42x → 1.39x (-2.0% ratio, -2.0% JVM) · shared native | 26.4x → 26.8x (+1.3% ratio, -0.1% JVM) · [!] native drift >2% (`circsim`, `rewrite`, `veritas`) | 32.4x → 34.5x (+6.4% ratio, +4.9% JVM) · [!] native drift >2% (`circsim`, `para`, `rewrite`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fstingy-selector-peek`): re-evaluate when `JstgOpt` selector-thunk shapes or `Con` carrier layout changes; promote only on `Thunk$Selector` alloc + `enterForCaseReturn` wins with zero eager `RecSelError`. | `higher-order-pap:fusion` -34.3% · `rewrite` +26.8%; Round-2 promotion ABBA @ 4c350c9dc (34/34 warm + 13/13 NoFib-fast byte-identical): outlined Thunk.selectorPeek* flipped fusion from regression to clear warm win (-0.33% T / -2.00% G for 01; -0.86% T [1.3967x] / -2.28% G [1.3866x] for 05); NoFib-fast +1.29% T/+6.44% G (01) and +1.41% T/+3.16% G (05), kept opt-in pending lazy-NoFib norm check. |
| `iso-w41-02` | ISO-W41-02 · Unboxed Scalar-Result Thunks (PrimResult) (`-funboxed-scalar-thunks`) | `da9504d2b` | 1.39x → 1.39x (+0.5% ratio, +0.5% JVM) · shared native | 1.38x → 1.40x (+1.1% ratio, +1.1% JVM) · shared native | 27.1x → 25.6x (-5.7% ratio, -5.4% JVM) · [!] native drift >2% (`bernouilli`, `bspt`, `circsim`, `sorting`) | 31.2x → 29.9x (-3.9% ratio, +1.3% JVM) · [!] native drift >2% (`boyer`, `bspt`, `circsim`, `constraints`, `para`, `rewrite`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-funboxed-scalar-thunks`): re-evaluate when scalar-thunk demand slips or `Thunk` carrier layout changes; promote only on box-alloc + G1GC card-mark wins with bit-identical `Con` box-on-demand. | `sorting` -26.0% · `higher-order-pap:fusion` +16.3%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib byte-identical, compiler_java_opts + 2-seed canary verified): Temurin NoFib-fast -5.71%, GraalVM NoFib-fast -3.92%, NoFib-norm parser -1.48% & cacheprof -1.30%, bytestring-builder -8.8% T / -6.9% G; warm geomean +0.49% T / +1.12% G due to 3rd Thunk subclass crossing HotSpot TypeProfileWidth=2 bimorphic cliff on thunk-sieve (+11.0%). Kept opt-in. |
| `iso-w41-03` | ISO-W41-03 · Hot-Edge CONSTANT_Dynamic Info + Con0 Folding (`-fcondy-cross-module`) | `da9504d2b` | 1.39x → 1.43x (+2.9% ratio, +2.9% JVM) · shared native | 1.38x → 1.42x (+2.9% ratio, +2.9% JVM) · shared native | 28.7x → 27.9x (-3.0% ratio, -1.9% JVM) · [!] native drift >2% (`bernouilli`, `boyer`, `circsim`, `sorting`) | 33.6x → 33.0x (-1.7% ratio, -2.8% JVM) · [!] native drift >2% (`circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fcondy-cross-module`): re-evaluate when cross-module hot-edge mix or constant-pool budgets change; promote only with `<= 256` condy entries/class and `-XX:AOTCache` clean cold start. | `circsim` -12.5% · `bignum-arith-show:show` +87.1%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.41% byte-identical, compiler_java_opts + 2-seed canary verified): bytestring-builder -12.1% T / -5.7% G and cancel-O0 -5.5% T, but bignum:show regresses +83.8% T / +87.1% G (+2.88% T / +2.86% G overall). Kept strictly opt-in. NoFib-fast (13/13 lazy): -2.96% T (28.71x->27.86x) / -1.75% G (33.64x->33.05x). |
| `iso-w41-04` | ISO-W41-04 · Bounded Lazy Spill Window (evalWhnf, depth<=16) (`-flazy-spill-window`) | `da9504d2b` | 1.39x → 1.39x (+0.3% ratio, +0.3% JVM) · shared native | 1.38x → 1.39x (+0.7% ratio, +0.7% JVM) · shared native | 28.7x → 28.0x (-2.6% ratio, -3.2% JVM) · [!] native drift >2% (`anna`, `bernouilli`, `circsim`, `sorting`) | 33.6x → 34.2x (+1.6% ratio, +1.3% JVM) · [!] native drift >2% (`cacheprof`, `circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-flazy-spill-window`): re-evaluate when `Fiber` reserve/push traffic or `Capability` staging depth changes; promote only on `Fiber`-self drops with top-down `0..depth-1` materialization intact. | `bytestring-builder-binary:default` -9.9% · `higher-order-pap:fusion` +20.8%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.39% byte-identical, 2-seed canary verified): Batch 1 warm -0.49% T / -0.18% G (fusion -19.6% T / -26.1% G); Batch 2 warm +0.33% T / +0.72% G (bytestring-builder -9.9% T / -6.6% G, cancel-O0 -6.8% T, NoFib veritas -1.05%). Kept opt-in pending park-path spillBounce fast-check. NoFib-fast (13/13 lazy): -2.64% T (28.71x->27.95x) / +1.60% G (33.64x->34.18x). |
| `iso-w41-05` | ISO-W41-05 · GRIN Points-To eval Devirtualization (`-fgrin-eval-devirt`) | `4c350c9dc` | 1.41x → 1.40x (-0.9% ratio, -0.9% JVM) · shared native | 1.42x → 1.39x (-2.3% ratio, -2.2% JVM) · shared native | 26.4x → 26.8x (+1.4% ratio, -0.2% JVM) · [!] native drift >2% (`bspt`, `circsim`, `rewrite`) | 32.4x → 33.5x (+3.2% ratio, +0.2% JVM) · [!] native drift >2% (`knights`, `parser`, `rewrite`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fgrin-eval-devirt`): re-evaluate when closed-world points-to sets or force-site polymorphism changes; promote only on static-dispatch wins with full claim/publish memoization and the `DEFAULT_SLOW` fallback retained. | `higher-order-pap:fusion` -26.6% · `rewrite` +21.4%; Round-2 promotion ABBA @ 4c350c9dc (34/34 warm + 13/13 NoFib-fast byte-identical): $jvmDirect-guarded GRIN devirt flipped fusion from regression to clear warm win (-0.33% T / -2.00% G for 01; -0.86% T [1.3967x] / -2.28% G [1.3866x] for 05); NoFib-fast +1.29% T/+6.44% G (01) and +1.41% T/+3.16% G (05), kept opt-in pending lazy-NoFib norm check. |
| `iso-w41-06` | ISO-W41-06 · Split f$cpr + f$strictFields Producer Cloning (`-fdemand-producer-clone`) | `da9504d2b` | 1.39x → 1.40x (+0.8% ratio, +0.8% JVM) · shared native | 1.38x → 1.40x (+0.9% ratio, +0.9% JVM) · shared native | 28.7x → 28.1x (-2.2% ratio, -2.0% JVM) · [!] native drift >2% (`bernouilli`, `bspt`, `sorting`) | 33.6x → 35.0x (+4.1% ratio, +3.6% JVM) · [!] native drift >2% (`bernouilli`, `circsim`, `constraints`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-fdemand-producer-clone`): re-evaluate when caller demand summaries or `MstgOptGeneral` cloning budgets change; promote only on field-thunk-allocation wins under proven all-continuation strict demand. | `bytestring-builder-binary:default` -9.0% · `circsim` +14.2%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.01% [12.15x -> 12.13x] byte-identical, compiler_java_opts + 2-seed canary verified): NoFib-norm cacheprof -1.31%, knights -1.06%, parser -0.87%, bytestring-builder -9.0% T / -8.7% G; warm +0.76% T / +0.89% G. Kept opt-in. NoFib-fast (13/13 lazy): -2.21% T (28.71x->28.08x) / +4.06% G (33.64x->35.00x). |
| `iso-w41-07` | ISO-W41-07 · indy Optimistic Eval v2 (SpeculativeEvalBootstrap) (`-foptimistic-eval-v2`) | `da9504d2b` | 1.39x → 1.40x (+0.8% ratio, +0.8% JVM) · shared native | 1.38x → 1.40x (+1.1% ratio, +1.1% JVM) · shared native | 28.7x → 26.2x (-8.7% ratio, -6.7% JVM) · [!] native drift >2% (`bernouilli`, `circsim`, `parser`, `rewrite`, `sorting`) | 33.6x → 34.4x (+2.2% ratio, +2.1% JVM) · [!] native drift >2% (`boyer`, `circsim`, `constraints`, `knights`, `sorting`) | **OPT-IN** | Pending Wave 41 A/B (`-foptimistic-eval-v2`): re-evaluate when dynamic-totality mix or `SpeculativeEvalBootstrap` fault rates change; promote only on hot-eager wins with allocate-only fallbacks and batched `syncAll` flips. | `rewrite` -22.6% · `higher-order-pap:fusion` +27.8%; Wave 41 ABBA @ da9504d2b (34/34 warm + 14/14 NoFib-norm +0.25% byte-identical, compiler_java_opts + 2-seed canary verified): NoFib-norm spectral/rewrite -2.35%, real/parser -1.26%, real/bspt -1.20%, warm cancel-O0 -6.7% T & tak -2.7% T (+0.77% T / +1.09% G overall). Kept opt-in. NoFib-fast (13/13 lazy): -8.74% T (28.71x->26.20x) / +2.16% G (33.64x->34.36x). |
| `w18-frontend-cotune-shootout` | W18-Cotune · Selective GHC Frontend Passes (`--frontend-cotune`: `-fdicts-strict -fspec-constr -flate-dmd-anal`) | `2c62191ce` | n/a | n/a | 11.7x → 11.3x (-3.1%) | n/a | **PROMOTE** | Promoted to default across boot-archive, `SourceDriver`, and `FullBackendDriver` (Waves 25 & 28D); re-audit individual GHC flags during Wave 30 `-O2` sweep. | `fasta` -6.6% · `reverse-complement` -1.1%; Paired 3-shootout A/B (`fasta` `5.51x`, `reverse-complement` `8.08x`, `k-nucleotide` `32.75x`); queued for boot-archive re-export & default enablement in Waves 22A/25. |
| `w22b-pre-loader-fix` | Wave 22B (pre-Loader-fix 6-suite on darwin-3: warm record 10.97× Temurin / 11.68× Graal; exposed +335ms Loader.check cold decode fixed in c070ac0b5) | `c0ee97d22` | 11.0x → 11.0x (-0.8% ratio, -0.8% JVM) · shared native | 11.8x → 11.7x (-1.2% ratio, -1.0% JVM) · shared native | 6.14x → 6.99x (+13.8% ratio, +17.4% JVM) · shared native · [!] native drift >2% (`anna`, `ansi`, `awards`, `banner`, `bernouilli`, `boyer`, `boyer2`, `calendar`, `circsim`, `compress`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/VSD`, `exact-reals`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `gcd`, `gen_regexps`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `kahan`, `lcss`, `life`, `lift`, `linear`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pidigits`, `power`, `pretty`, `primetest`, `prolog`, `puzzle`, `reptile`, `reverse-complement`, `rewrite`, `rfib`, `scc`, `simple`, `sorting`, `spectral-norm`, `sphere`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`) | 8.10x → 8.59x (+6.1% ratio, +16.8% JVM) · shared native · [!] native drift >2% (`anna`, `ansi`, `atom`, `awards`, `banner`, `bernouilli`, `binary-trees`, `boyer`, `boyer2`, `bspt`, `cacheprof`, `calendar`, `cichelli`, `circsim`, `clausify`, `compress`, `compress2`, `constraints`, `cryptarithm1`, `cryptarithm2`, `cse`, `digits-of-e1`, `digits-of-e2`, `dom-lt`, `eff/CS`, `eff/CSD`, `eff/S`, `eff/VSD`, `eff/VSM`, `eliza`, `exact-reals`, `exp3_8`, `expert`, `fasta`, `fem`, `fft2`, `fibheaps`, `fish`, `fluid`, `fulsom`, `gcd`, `gen_regexps`, `gg`, `grep`, `hartel/comp_lab_zift`, `hartel/event`, `hartel/fft`, `hartel/genfft`, `hartel/ida`, `hartel/listcompr`, `hartel/listcopy`, `hartel/nucleic2`, `hartel/parstof`, `hartel/sched`, `hartel/solid`, `hartel/transform`, `hartel/typecheck`, `hartel/wang`, `hartel/wave4main`, `hidden`, `hpg`, `infer`, `integer`, `integrate`, `k-nucleotide`, `kahan`, `knights`, `lambda`, `last-piece`, `lcss`, `life`, `lift`, `linear`, `mandel`, `mandel2`, `mate`, `minimax`, `mkhprog`, `multiplier`, `n-body`, `para`, `paraffins`, `parser`, `pic`, `pidigits`, `power`, `pretty`, `primes`, `primetest`, `prolog`, `puzzle`, `queens`, `reptile`, `reverse-complement`, `rewrite`, `rsa`, `scc`, `scs`, `simple`, `sorting`, `spectral-norm`, `sphere`, `symalg`, `tak`, `treejoin`, `veritas`, `wheel-sieve1`, `wheel-sieve2`, `x2n1`) | **OPT-IN** | Historical pre-fix checkpoint: `Loader.check` double decode fixed in `c070ac0b5` and merged into Wave 22B/24 baseline. | `stm-contended-bank:default` -24.2% · `eff/S` +65.3%; 35/35 Temurin warm 11.05× -> 10.97× (-0.8%) & GraalVM warm 11.82× -> 11.68× (-1.1%, new warm record); routed to A/B per Gate 2 (<3% geomean move) while fixing Loader.check double elementList() cold decode in c070ac0b5 and $StaticLink manifest pairing in 280826e78 (b<N>$sdirect). |
| `w22b-w23-sdirect-gate2` | Wave 22B + Wave 23 Merged Gate-2 Probe (in-class `b<N>$sdirect` 191/207 + `$unboxed` 27/207 on darwin-3) | `280826e78` | 14.2x → 14.1x (-0.6% ratio, -0.6% JVM) · shared native | n/a | 7.70x → 8.23x (+6.9% ratio, +8.5% JVM) · shared native · [!] native drift >2% (`cryptarithm1`, `cryptarithm2`, `fft2`, `hpg`, `n-body`, `sphere`, `veritas`) | n/a | **OPT-IN** | Promoted with Wave 24 (`$jvmDirect`) in `2d9f81366`; reconsider `LinkerCondyBootstrap` only for profiled hot cross-JAR edges in Wave 30. | `higher-order-pap:opaque-pap` -3.0% · `parser` +11.0%; Gate 1 real boot-archive firing: 207/207 manifest-paired classes (0 $StaticLink), 191/207 b<N>$sdirect modules, 27/207 $unboxed modules. Gate 2 shared-native (darwin-3 vs W28): opaque-pap 22.23× -> 21.56× (-3.03%), bytestring-builder-binary 17.86× -> 17.61× (-1.40%), bignum:arith 91.42× -> 90.20× (-1.34%), fusion -0.51%, tak -0.36%; staged for combined longitudinal promotion with Wave 24 ($jvmDirect) after scoping bulk linkerCondy to opt-in. |
| `w23-unboxed-gate2` | Wave 23 Gate-2 Probe (`$unboxed` 15 pure-`<init>` `UnboxedRet` shapes + `ImportDirectLowering` `WeakDocKey` GC fix on darwin-4) | `31b4fdab9` | 14.8x → 14.8x (-0.2% ratio, -0.2% JVM) · shared native · [!] native drift >2% (`bignum-arith-show:arith`, `bignum-arith-show:show`, `higher-order-pap:fusion`, `higher-order-pap:opaque-pap`, `tak:default`) | n/a | 29.9x → 31.6x (+5.8% ratio, +6.7% JVM) · shared native · [!] native drift >2% (`n-body`, `sphere`) | n/a | **OPT-IN** | Promoted in `2d9f81366`, with local `LetRec` `$wgo` blocker lifted by Wave 28B `LambdaLiftPass`; reconsider multi-slot unboxed returns in Wave 30 / Wave 33. | `tak:default` -6.1% · `sphere` +9.9%; Gate 1 real boot-archive firing: 0/207 -> 26/207 $unboxed classes & 0/207 -> 52/207 ImportBootstrap classes. Gate 2 shared-native ABBA (darwin-4): tak -6.11% warm, tail-sum:integer-tail -1.95%, rb-tree-map -1.22%, carry-overflow +0.26% (GHC -O1 inlines $wprobe into local LetRec $wgo; awaits Wave 28B LambdaLiftPass). Also isolated +121-145ms cold NoFib tax to default-on bulk LinkerCondyBootstrap (502,943 CP entries; fixed by keeping linkerCondy opt-in). |


## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Longitudinal wave snapshots require `--tier all` (39 cells including Tier-4 `json-parse-render`); partial `--tier 1,2,3` ingests are rejected unless `--allow-partial-tier` is passed.
- `--reuse-native-from` preserves per-fork `native_fork_ns` / `native_geomean_ns` (never substituting the arithmetic-mean `native_mean_ns` into geometric-mean ratios) and keeps sub-tick `0 ns` cells (`bignum-arith-show:sentinel-t22671`) `unresolved`.
- `nofib_summary` is strictly Temurin (`jvm_variant == "temurin"`); GraalVM NoFib JSONs use `--ingest-graal-nofib-json` (`graal_nofib_summary`).
- NoFib compute vs AOT/startup split (Lane 105): `inner_geomean_ratio` (pure Haskell compute, excl. JVM/AOT startup) and the top-level `aot` block (`aot_train_ms`, `aot_cache_bytes`, `aot_cache_hit`) are listed SEPARATELY from the wall-clock geomean; AOT training is never in perf timings. Pre-split snapshots render `— (pre-split wall only)`.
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

<!-- PLATFORM-STRATIFICATION:START -->
## Platform Stratification

_Snapshots are grouped by canonical platform (`aarch64-darwin` vs `x86_64-linux`). Trendlines and deltas are computed strictly within one platform: an `x86_64-linux` snapshot never diffs against, and never overwrites, the `aarch64-darwin` latest._

| Platform | Snapshots | Latest snapshot | Host | Warm geomean | Delta vs previous (same platform) |
| --- | --- | --- | --- | --- | --- |
| `aarch64-darwin` | 78 | `2026-12-23-post-2f2569c62-s84` | aarch64-darwin-5 | 7.910x | -0.93% (log10 -0.004) `2026-12-23-post-b42448dab-s83` -> `2026-12-23-post-2f2569c62-s84` |
| `unknown` | 5 | `2026-11-11-post-wave5` | None | 51.029x | +1.44% (log10 +0.006) `2026-11-11-post-wave4` -> `2026-11-11-post-wave5` |

### Per-platform trendlines (warm geomean)

- `aarch64-darwin` (78): `2026-11-12-post-wave5-darwin3`: 24.705x -> `2026-11-12-post-wave6-darwin3`: 24.715x -> `2026-11-12-post-wave7-darwin3`: 18.583x -> `2026-11-12-post-wave8-darwin3`: 16.465x -> `2026-11-12-post-wave9-darwin3`: 17.485x -> `2026-11-13-post-wave10-darwin3`: 12.502x -> `2026-11-13-post-wave11-darwin3`: 11.668x -> `2026-11-13-post-wave12-darwin3`: 14.959x -> `2026-11-13-post-wave13-darwin3`: 16.126x -> `2026-11-13-post-wave14-darwin3`: 15.626x -> `2026-11-13-post-wave15-darwin3`: 13.945x -> `2026-11-14-post-wave16-darwin3`: 12.377x -> `2026-11-14-post-wave17-darwin3`: 12.407x -> `2026-11-14-post-wave18-darwin3`: 12.743x -> `2026-11-14-post-wave19-darwin3`: 11.205x -> `2026-11-14-post-wave20-darwin4`: 11.250x -> `2026-11-15-post-wave21-darwin3`: 11.147x -> `2026-11-15-post-wave25-darwin3`: 11.143x -> `2026-11-15-post-wave26b-darwin3`: 11.169x -> `2026-11-15-post-wave27-darwin3`: 11.088x -> `2026-11-15-post-wave22a-darwin3`: 11.076x -> `2026-11-15-post-wave21-5-darwin3`: 11.022x -> `2026-11-15-post-wave28-darwin3`: 11.049x -> `2026-11-15-post-wave26a-darwin4`: 11.053x -> `2026-11-16-post-wave24-darwin3`: 9.450x -> `2026-11-17-post-wave28d-darwin3`: 7.722x -> `2026-11-17-post-wave29-darwin3`: 6.089x -> `2026-11-18-post-wave28c-darwin3`: 3.801x -> `2026-11-18-post-wave30-darwin3`: 3.769x -> `2026-11-18-post-wave31-darwin3`: 3.484x -> `2026-11-19-post-wave32-darwin3`: 2.746x -> `2026-11-19-post-wave33-darwin3`: 2.249x -> `2026-11-19-post-wave33c-darwin3`: 2.183x -> `2026-11-19-post-wave33d-darwin3`: 2.179x -> `2026-11-20-post-wave34a-darwin3`: 1.921x -> `2026-11-20-post-wave34b-darwin3`: 1.804x -> `2026-11-20-post-wave34d-darwin3`: 1.638x -> `2026-11-20-post-wave34k-darwin3`: 1.389x -> `2026-11-20-post-wave29s-darwin3`: 1.321x -> `2026-11-22-post-wave35d-darwin4`: 1.307x -> `2026-11-23-post-wave35h-darwin4`: 1.282x -> `2026-11-23-post-wave35i-darwin4`: 1.272x -> `2026-11-23-post-wave36-w29ag-darwin3`: 1.252x -> `2026-11-24-post-wave37-darwin4`: 1.280x -> `2026-11-24-post-wave38-darwin4`: 1.274x -> `2026-11-24-post-wave39-darwin4`: 1.177x -> `2026-11-25-post-wave40-darwin4`: 1.538x -> `2026-11-29-post-wave43-darwin3`: 1.461x -> `2026-11-30-post-wave44-darwin4`: 1.333x -> `2026-11-30-post-w34z-darwin4`: 1.401x -> `2026-11-30-post-d7fc4af90-w94`: 1.551x -> `2026-12-01-post-865aa0f49-w94z`: 1.483x -> `2026-12-02-post-527db397b-w94z`: 1.581x -> `2026-12-03-post-e2943daad-w94z`: 1.603x -> `2026-12-04-post-7127e0f8e-w94z`: 1.333x -> `2026-12-04-post-07dac20b8-w94z`: 1.357x -> `2026-12-04-post-02136cf07-b100`: 1.447x -> `2026-12-06-post-75cd26010-b126`: 1.478x -> `2026-12-06-post-9ed229a39-s65`: 1.363x -> `2026-12-06-post-8468f4175-s66`: 1.421x -> `2026-12-11-post-3aeaa4664-s67`: 1.765x -> `2026-12-15-post-839e2c15a-s68`: 23.264x -> `2026-12-16-post-8223ce7f6-s69`: 21.754x -> `2026-12-18-post-f69a7022a-s70`: 21.545x -> `2026-12-19-post-201142d52-s71`: 16.407x -> `2026-12-19-post-b47ab1183-s72`: 13.453x -> `2026-12-20-post-ff6e5a046-s73`: 13.158x -> `2026-12-20-post-698157bd9-s74`: 12.873x -> `2026-12-21-post-3c615d505-s75`: 11.263x -> `2026-12-21-post-588fc3237-s76`: 9.822x -> `2026-12-21-post-96d120dd1-s77`: 9.030x -> `2026-12-21-post-11414966e-s78`: 8.695x -> `2026-12-21-post-91817210d-s79`: 8.334x -> `2026-12-22-post-7c4f0b2b8-s80`: 8.345x -> `2026-12-22-post-997b7a16a-s81`: 8.365x -> `2026-12-22-post-7009312d4-s82`: 8.069x -> `2026-12-23-post-b42448dab-s83`: 7.985x -> `2026-12-23-post-2f2569c62-s84`: 7.910x
- `unknown` (5): `2026-11-09-pre-wave1`: 67.889x -> `2026-11-10-post-wave2`: 56.778x -> `2026-11-10-post-wave3`: 48.344x -> `2026-11-11-post-wave4`: 50.304x -> `2026-11-11-post-wave5`: 51.029x

### Provenance (INV-TEST-004)

_Every snapshot is classified `verified` (canonical same-source `.hs` provenance), `legacy` (JVM-only historical data, never a canonical claim), `quarantined` (hand-emitted kernel markers: never head-to-head), or `refused` (unprovenanced live claim: the render fails closed)._

Verdicts: `21` verified, `62` legacy, `0` quarantined, `0` refused.

| Snapshot | Platform | Verdict | Detail |
| --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | `unknown` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-10-post-wave2` | `unknown` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-10-post-wave3` | `unknown` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-11-post-wave4` | `unknown` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-11-post-wave5` | `unknown` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-12-post-wave5-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-12-post-wave6-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-12-post-wave7-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-12-post-wave8-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-12-post-wave9-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave10-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave11-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave12-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave13-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave14-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-13-post-wave15-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-14-post-wave16-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-14-post-wave17-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-14-post-wave18-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-14-post-wave19-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-14-post-wave20-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave21-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave25-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave26b-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave27-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave22a-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave21-5-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave28-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-15-post-wave26a-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-16-post-wave24-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-17-post-wave28d-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-17-post-wave29-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-18-post-wave28c-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-18-post-wave30-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-18-post-wave31-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-19-post-wave32-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-19-post-wave33-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-19-post-wave33c-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-19-post-wave33d-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-20-post-wave34a-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-20-post-wave34b-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-20-post-wave34d-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-20-post-wave34k-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-20-post-wave29s-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-22-post-wave35d-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-23-post-wave35h-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-23-post-wave35i-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-23-post-wave36-w29ag-darwin3` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-24-post-wave37-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-24-post-wave38-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-24-post-wave39-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-25-post-wave40-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-29-post-wave43-darwin3` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb'] each carry canonical accept provenance |
| `2026-11-30-post-wave44-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-30-post-w34z-darwin4` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-11-30-post-d7fc4af90-w94` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-01-post-865aa0f49-w94z` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-02-post-527db397b-w94z` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-03-post-e2943daad-w94z` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-04-post-7127e0f8e-w94z` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-04-post-07dac20b8-w94z` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-04-post-02136cf07-b100` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-06-post-75cd26010-b126` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-06-post-9ed229a39-s65` | `aarch64-darwin` | `verified` | INV-TEST-004: live non-JVM backends ['clr_net10', 'llvm_phaseb', 'wasmgc_wasmtime47'] each carry canonical accept provenance |
| `2026-12-06-post-8468f4175-s66` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-11-post-3aeaa4664-s67` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-15-post-839e2c15a-s68` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-16-post-8223ce7f6-s69` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-18-post-f69a7022a-s70` | `aarch64-darwin` | `legacy` | JVM-only head-to-head data with no provenance claim and no synthetic markers: historical legacy path, never a canonical claim |
| `2026-12-19-post-201142d52-s71` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-19-post-b47ab1183-s72` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-20-post-ff6e5a046-s73` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-20-post-698157bd9-s74` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-21-post-3c615d505-s75` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-21-post-588fc3237-s76` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-21-post-96d120dd1-s77` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-21-post-11414966e-s78` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-21-post-91817210d-s79` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-22-post-7c4f0b2b8-s80` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-22-post-997b7a16a-s81` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-22-post-7009312d4-s82` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-23-post-b42448dab-s83` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |
| `2026-12-23-post-2f2569c62-s84` | `aarch64-darwin` | `verified` | INV-TEST-004: snapshot-level canonical-hs-pipeline provenance claim verified (complete flags + SHA-256 digests) |

### Compiler-Variant Matrix (canonical order)

_Latest snapshot per platform across the eight canonical variants. `measured`/`baseline` cells are ledger-backed; `gap` cells are honest non-measurements (never fabricated telemetry). Quarantined/refused snapshots contribute no measured cells._

| Platform | `stock` | `stock-stable-ghc` | `ghc-ng-ncg` | `ghc-ng-llvm` | `temurin-jar` | `temurin-ncg` | `temurin-llvm` | `graal-jar` |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `aarch64-darwin` | baseline (shared native denominator in 32 cell(s)) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | measured (32 paired cells, warm geomean 7.910x) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | measured (GraalVM warm summary present) |
| `unknown` | baseline (shared native denominator in 33 cell(s)) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | measured (33 paired cells, warm geomean 51.029x) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no dedicated ledger series (not measured; never fabricated)) | gap (no GraalVM summary) |

### Ledger Freshness

`perf-history.json`: `2026-12-22T22:55:05Z`, 0.0h old (threshold 24h): **fresh**.
<!-- PLATFORM-STRATIFICATION:END -->
