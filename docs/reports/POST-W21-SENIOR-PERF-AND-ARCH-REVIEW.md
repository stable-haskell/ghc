<!-- SPDX-License-Identifier: Apache-2.0 -->
# Post-Wave-21 Independent Senior Performance & Architecture Review

- **Reviewed baseline:** `master` @ `c8aca388a` (Post-Wave-21 + `ISO-09`: Temurin 25 warm `11.15x`, cold `12.24x`, NoFib `5.33x` [AOT] / `6.41x` [no-AOT]; GraalVM 25 warm `12.71x` on `darwin-3` / `11.24x` on `darwin-4`, `ISO-09` Graal warm `11.11x`).
- **Independent reviewers:** `grok-4.7-xhigh`, `composer-2.5`, and `muse-spark-1.3 --effort xhigh` (read-only full-codebase audits, cross-checked directly against repository source files per `INV-TEST-002`).

---

## 1. Shipped Smoking-Gun Bugs Caught in Existing Code (Waves 13–21)

### 1.1 `[Verified Fact]` `RtsSwitchPoints` Was Never Wired to `SwitchPoint` in Production (`1–4` ARM64 `ldar` Volatile Reads per Guard)
- **Source locations:** [`RtsSwitchPoints.java`](../../jvm/rts/src/ghcjvm/rts/RtsSwitchPoints.java) (lines `117–129`, `203–255`), [`Info.java`](../../jvm/rts/src/ghcjvm/rts/Info.java) (lines `816–831`), [`ByteArray.java`](../../jvm/rts/src/ghcjvm/rts/ByteArray.java) (lines `450–452`, `791–799`), [`Addr.java`](../../jvm/rts/src/ghcjvm/rts/Addr.java) (line `539`).
- **Root cause:** `mhSingleCapability`..`mhSingleFiberUnbounded` are declared `private static volatile MethodHandle` (so C2/Graal could not constant-fold them even if called) and have **zero production callers** in `jvm/`. Every production guard invokes the `volatile boolean` getters instead:
  1. Every `$direct` backedge and `AllocationCharge` check calls `Info.isSingleFiberUnbounded()` → `singleFiberUnbounded && singleCapabilityActive && noAsyncThrow` (**3 ARM64 `ldar` acquire loads** per iteration).
  2. Every shadow-frame guard calls `Info.isNoPrompts()` (**1 `ldar` acquire load**).
  3. Every scalar `ByteArray.readInt8` / `writeInt8` byte access calls `singleCapWords()` + `lengthOwner.inlineLength` (**4 `ldar` acquire loads per byte**: `lengthOwner.pin`, `singleCapabilityActive`, `noPinOrShrink`, `lengthOwner.inlineLength`), blocking HotSpot C2 loop hoisting, coalescing, and `SuperWord` auto-vectorization.
- **Required fix (`Wave 21.5`):**
  - Replace the unused `volatile MethodHandle` fields in `RtsSwitchPoints` with **`private static final MutableCallSite`** instances + **`private static final MethodHandle INVOKER_* = MCS_*.dynamicInvoker()`** initialized to `MethodHandles.constant(boolean.class, true)` (and resettable in `resetForTests()` via `setTarget` + `MutableCallSite.syncAll`). Route `isSingleCapability()`, `isNoPinOrShrink()`, `isSingleCapabilityAndNoPinOrShrink()`, `isNoPrompts()`, `isNoAsyncThrow()`, and `isSingleFiberUnbounded()` through `invokeExact()` on those `static final` invokers so C2/Graal fold valid guards to **0 instructions (0 `ldar`s)**.
  - Store `private final boolean unpinnedAtBirth` on `ByteArray`: when `INVOKER_SINGLE_CAP_NO_PIN_OR_SHRINK` holds and `unpinnedAtBirth` is `true`, `lengthOwner.pin` is provably `null` and `lengthOwner.inlineLength == capacity` (`final int`), dropping per-byte volatile barriers from **`4 → 0`**.

### 1.2 `[Verified Fact]` All Three Wave-20 Compiler Hooks in `Codegen.java` (`countedLoopHoistNote`, `isSpeculativeIsLoopOp`, `isShowFusionOp`) Have Zero Callers
- **Source locations:** [`Codegen.java`](../../jvm/compiler/src/ghcjvm/compiler/Codegen.java) (lines `12936–12978`), [`BigNatIntrinsic.java`](../../jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java) (lines `1325–1351`), [`BigNatOps.java`](../../jvm/rts/src/ghcjvm/rts/BigNatOps.java) (lines `7919–7945`).
- **Root cause:** All three Wave-20 compiler hooks sit side-by-side in `Codegen.java` as uncalled dead stubs:
  1. `countedLoopHoistNote()` (`Codegen.java:12950`): `bytearray-compare-copy:{eq,copy,first-diff,last-diff}` (`26.9x–27.7x`, `2.39 s` combined warm wall time) never hoisted `ByteArray.countedLoopView(ba)` outside its three scalar `fillBytes` (`x2`) / `checksumBA` byte loops (`12.58M` byte ops/sample).
  2. `isShowFusionOp` (`Codegen.java:12976`): `bignum-arith-show:show` (`43.5x`, `0.955 ms` vs `0.027 ms` native) never called `BigNatOps.foldShowBytes`, still allocating `1,234` heap `Con.R2` `(:)` cells per call and folding them in the STG `Fiber` loop.
  3. `isSpeculativeIsLoopOp` (`Codegen.java:12965`): `tail-sum:integer-tail` (`14.6x`) never activated the unboxed `long` speculative `IS` loop accumulator.
- **Additional `bignum-arith-show` root causes (`Main.hs:26-48`):** Both `arith` (`20 x 32 = 640` loop trips) and `show` (`20` calls) run below HotSpot C2's `10,000` `CompileThreshold` (executing in C1/Interpreter!), recompute `(2 :: Integer) ^ 4096` via 12 generic `(^)` squaring steps instead of an $O(1)$ `pow2` bit-shift, and in `arith` reduce positive `2–3` limb intermediates modulo `64`-limb `2^4096 - 159` without native `ghc-bignum`'s 2-instruction `nLimbs(a) < nLimbs(m)` fast return.
- **Required fix (`Wave 21.5` + `Wave 26C` + `Wave 26F`):** Wire all three dead hooks in `Codegen.java` & `ClassFileWriter.hs`, add `BigNatOps.pow2(k)` + `0 <= a < m` (`nLimbs(a) < nLimbs(m)`) `integerMod`/`integerRem` $O(1)$ short-circuit, cover `BigNatOps` + `Integer` hot paths in Leyden `AotWarmupMain`, and lower counted byte loops to SWAR/bulk `long[]` / `Arrays` operations.

---

## 2. Critical Soundness, Leyden `-XX:AOTCache`, & C2 Traps in Waves 22–33

1. **Wave 22B Load-Time `ClassFile.transformClass` vs Leyden `-XX:AOTCache` + Sticky `condy` CAF Bug (`INV-RTS-003`):**
   - `[Verified Fact]` `ISO-09` proved that load-time bytecode rewriting via `ClassFile.transformClass` + `defineClass(byte[])` regresses Temurin cold start by `+81.8%` (`12.24x → 22.25x`) and NoFib by `+57.7%` (`6.41x → 10.11x`) because dynamically rewritten classes miss JDK 25's `-XX:AOTCache`.
   - `[Verified Fact]` Per JVMS §5.4.3.6, if a `CONSTANT_Dynamic` (`condy`) bootstrap method throws an exception (such as async `throwTo` `L4`/`L5` during CAF evaluation), the JVM **caches the failure permanently in the constant pool**, reproducing `<clinit>` poisoning (`INV-RTS-003` breach).
   - **Fix:** Emit **compile-time `invokestatic TargetModule.b<N>$direct` / `$pure` / `$pureRec` / `$unboxed` / `$jvmDirect`** directly into `.class` files (validated by `Loader.check`), restrict `condy` / `ConstantCallSite` `ImportBootstrap` strictly to settled immutable descriptors (`Info`, nullary `Con` singletons), and route mutable CAFs through **`CafBootstrap` (`MutableCallSite`)** with batched `syncAll`.
2. **Wave 26A Non-CAS Single-Cap `Thunk` Claim Race ([`Thunk.java:55-65`](../../jvm/rts/src/ghcjvm/rts/Thunk.java)):**
   - `[Verified Fact]` `Thunk.java:55-65` documents why `SP_SINGLE_CAPABILITY` alone cannot guard a plain read+store `Thunk` claim: an off-carrier FFM callback, `BoundThread`, or capability expansion calling `SwitchPoint.invalidateAll` cannot retract a carrier thread that already entered the `if` branch, risking double evaluation (`L2`/`L5` violation).
   - **Fix:** Either enforce stop-the-carrier safe-point quiescence + `Thread.currentThread() == singleCarrierThread` before any second thread can access `Thunk`s (verified by concurrent `L2`/`L5` negative-plant litmus tests), or keep single-word LSE `compareAndSet` (`~2–3 ns` uncontended) on `Thunk` claim.
3. **Wave 23 `$unboxed` `Capability.retW0..3` / `retR0..1` Scratch Lanes vs Scalar-Replaced Return Carriers:**
   - `[Inference]` Mutable `Capability` return-scratch fields introduce heap side effects across non-inlined calls, risk silent clobber on nested `$unboxed` calls, and leak GC roots (`INV-HEAP-002`) if `retR*` is not scrubbed.
   - **Fix:** Return **small, 100%-pure-`<init>` immutable carrier objects** (`RetWW`, `RetWD`, `RetWR`, `RetW2R1`, with cold `BOUNCE` spills outlined out of line) so HotSpot C2 EA and Graal PEA scalar-replace multi-returns to **0 heap bytes in CPU registers** (and upgrade cleanly to Valhalla `value record`s in Wave 33).
4. **C2 Bimorphic Inline Cache Cliff (`TypeProfileWidth = 2`) & `< 200B` Fast-Path Budget:**
   - Avoid adding wide polymorphic `Con.R5..R8` subclasses (`Wave 25`) or >2-receiver virtual `Pap.apply*` hierarchies (`Wave 28`) at shared call sites (`ISO-05` megamorphism lesson: keep `PapSpecializer` for monomorphic/bimorphic sites and `tableswitch (pap.shapeTag)` for polymorphic fallback).
   - Enforce a `< 200`-byte hot fast-path bytecode budget (under AArch64 C2 `FreqInlineSize = 325B`), outline cold slow paths, and predispatch hot `case` arms *before/alongside* `-fspec-constr` (`Wave 25`) and `$jvmDirect` (`Wave 24`).
5. **Wall-Time Skew & Cross-Wave Benchmark Confounds (`Wave 22C`):**
   - `[Verified Fact]` `88%` of warm JVM suite wall time (`6.64 s / 7.60 s`) sits in just 4 workloads: `json-parse-render` (`3.17 s` = `41.7%`, `[Char]` `++`/`concatMap`), 4x `bytearray-compare-copy` (`2.39 s` = `31.5%`), `word-bitops` (`0.76 s` = `10.0%`, `foldl'` over `take`/`iterate` boxed `[Word64]` lists), and `addr-scan-copy` (`0.32 s` = `4.2%`). Meanwhile `bignum-arith-show:{arith,show}` (`92.9x` & `43.5x`) take `0.87 ms + 0.96 ms` (`0.02%` of suite time) on **64-limb (4096-bit)** integers where 1–2 limb fast paths never fire.
   - Stamp host (`darwin-3` vs `darwin-4`), `-XX:AOTCache` active state, exact `--ghc-opt` (`-O1` vs `-O2`), and total `jvm_ms` wall sum alongside geomean in `perf_dashboard.py`.

---

## 3. Ranked New Optimization Waves (`Waves 21.5, 26C–26G`)

1. **`Wave 21.5`:** True `static final MutableCallSite.dynamicInvoker()` guards in `RtsSwitchPoints` + `ByteArray.unpinnedAtBirth` + emitted `ByteArray.countedLoopView` loop hoisting.
2. **`Wave 26C`:** Bulk/SWAR counted `ByteArray#` & `Addr#` loop lowering (`fillBytes`, `checksumBA`, `Arrays.fill`/`mismatch`, 64-bit `long[]` word coalescing; targets `2.71 s` across 5 cells).
3. **`Wave 26D`:** Producer→consumer list pipeline deforestation (`foldl'` / `$wgo` over `take`, `iterate`, `replicate`, `enumFromTo`, `map`, `filter` → zero-alloc `$pureRec` scalar register loops; targets `word-bitops` `15–16.5x → 1–2x`).
4. **`Wave 26E`:** Chunked `[Char]` / `String` builder sink + `unpackAppendCString#` fusion + full `base` unfolding boot refresh (targets `json-parse-render` `3.17 s` + NoFib string kernels).
5. **`Wave 26F`:** Pure-JDK C2/Graal-intrinsified `java.math.BigInteger` crossover at `>= 32` limbs (`2048/4096`-bit `mul`/`sqr`/`powMod`/`quotRem`/`show` via OpenJDK `_multiplyToLen` / `_montgomeryMultiply` assembly intrinsics; `INV-FFI-001` compliant, targets `bignum-arith-show` `92.9x / 43.5x → < 8x`).
6. **`Wave 26G`:** `< 200B` hot fast-path outlining + hot-arm `case` predispatch + post-merge audit of in-flight Waves 23–26 branches (`Ret*` pure carriers, `Con` bimorphic cap, `Thunk` `L2`/`L5` quiescence).

---

## 4. Multi-Target & Long-Horizon Architecture Refinements

- **`MSTG 3.0`:** Parameterize SIMD tile / region-escape thresholds via `TargetProfile`; keep storable `Addr#` as `(ownerRef, byteOffset : Int64)` while restricting `ManagedSlice` (`Span<byte>`) to non-suspending basic blocks (`INV-STACK-003`); name weak-reference creation `MakeHaskellWeak` (`INV-HEAP-003`).
- **`CLR` (`clr-unknown-net10-ghc`):** Use a dedicated mutable `ConTmcR2` subclass for `TMC` (ECMA-335 III.1.8.1.2.2 `ilverify` rejects `ldflda` mutation of `initonly` `ConR2.r1` outside `.ctor`) + ARM64 release store on shared publication; keep explicit `depth`/`tailBudget` bounce checks alongside advisory `tail.` (`INV-STACK-001..005`, never `tail.` past unmaterialized shadow frames or local `Span<byte>`); restrict zero-instruction `IsFixedSingleCap` on `.NET NativeAOT` to startup-frozen `-N1`.
- **`LLVM Bitcode` (`Phase A` & `Phase B`):** Never attach `noalias` to general Haskell function pointer parameters (only fresh heap allocation returns and `Hp` vs `Sp`); never attach `!invariant.load` to pre-acquire `Thunk` payloads or pre-freeze `TmcR2` tails; use explicit cold-edge `Sp` spills from `fastcc` SSA loops before considering `gc.statepoint`.
- **`Resumable IRs`:** Enforce strict Day-1 byte-identical pipeline commutation on the backend seams first (`USTG → MSTG-Core → MSTG-Opt → ClassFile / CIL / Bitcode`), then extend outward to `STG` and canonical `Core` checkpoints (`core-prep` / post-simplifier).
