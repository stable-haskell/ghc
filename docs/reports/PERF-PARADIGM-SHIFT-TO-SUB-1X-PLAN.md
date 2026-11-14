# Breaking the `~12×` Wall and Reaching `1×–2×` and `<1×` Native GHC Performance

**Date:** 2026-11-14  
**Baseline Commits (`master`):** `ce68c0af6` (Wave 18 dashboard snapshot: `12.74×` warm geomean, `6.90×` Temurin / `8.84×` Graal NoFib-114 geomean) → `5cac04ee3` (Wave 19 merge)  
**Evidence Standard (`INV-TEST-002`):** `[Verified Fact]` = directly measured on repository source, JSTG JSON artifacts, or recorded benchmark snapshots; `[Inference]` = direct consequence of verified facts and JVM/CPU mechanics; `[Hypothesis]` = falsifiable performance projection with an explicit gate check.

---

## 1. Executive Summary: Why We Plateaued at `~12×` and Why `<1×` Is Achievable

Across Waves 11–18 (`+86,853 / -6,780` lines), the 35-cell warm benchmark geomean moved from **`11.67×` to `12.74×`** (`[Verified Fact]`, `docs/reports/perf-history.json`). Isolated experiments explained both halves of this paradox:

1. **Why universal STG interpreter tweaks hit a wall (`[Verified Fact]`):**
   - Today's default codegen compiles Haskell STG into an explicit register-and-frame state machine (`Code.run` + `Fiber.w[]`/`r[]` + `Dispatcher` + heap `Con`/`Thunk`/`Pap`).
   - Every extra branch or status guard added to the universal `Fiber` / `Code` / `Thunk` path (`W11→W18` `unwindKind`/`lowestCatchRsp`/`specialTop` checks, `Thunk` single-word CAS, `ISO-01` scalar-return status guards, `ISO-08` `EvalBootstrap` PICs) taxes billions of dynamic transitions and triggers HotSpot C2 `FreqInlineSize` / escape-analysis cliffs.
2. **What happened on the `3 / 35` cells that *did* escape the interpreter (`[Verified Fact]`):**
   - `collatz:default`: **`0.62×` native** (`3.47 ms` JVM vs `5.56 ms` native GHC `-O2` — **`1.60×` faster than native GHC**)
   - `tak:default`: **`1.79×` native** (`1.42×` at W17)
   - `fib:default`: **`2.12×` native**
3. **Why `>99.3%` of real Haskell still misses that fast path today (`[Verified Fact]`):**
   - A read-only census across **651 compiled GHC 9.14 JSTG modules** on disk (`61,733` functions, `141,136` call sites) proves that **laziness is not what blocks lowering**: GHC's `-O1`/`-O2` Demand Analyzer, Worker/Wrapper split, `SpecConstr`, and Inliner have *already* converted **`51%–58%` of all functions** into strict, zero-thunk-allocating, known-call kernels, and **`72%–75%` of all call sites** into exact-arity statically known calls.
   - Instead, `PureWorkerLowering.java` currently rejects **`99.34%` of `base` functions** and **`99.97%` of `cabal-install` functions** because it forbids reference returns (even `Bool`!), unboxed-tuple returns (`(# a, b #)`), cross-module calls, local closure free variables, and zero-width `State#` (`Rep.VOID`) array/pointer primops.

This document records the empirical JSTG census (Section 2), the 35-cell suite audit and 1-day falsification gate (Section 3), and the three-stage engineering plan from **`12.74× → 3.5×–4.5×` (Waves 22–26)**, to **`1.0×–2.0×` parity (Waves 27–30)**, and finally **`<1.0×` native (Waves 31–33)** while preserving every repository invariant (`INV-COMP-001..006`, `INV-STACK-001..005`, `INV-RTS-001..004`, `INV-HEAP-001..005`, `INV-FFI-001..003`).

---

## 2. Empirical Census of 651 Real GHC 9.14 JSTG Modules (`[Verified Fact]`)

We measured two full JSTG corpora in `.build/`:
- **`boot-archive`** (`.build/boot-archive/docs/*.jstg.json`): **207 modules** (`ghc-internal`, `base`, `ghc-bignum`), containing **19,428 functions**, **12,135 thunks**, and **31,169 non-zero-arg call sites**.
- **`eco-cabal-install`** (`.build/eco-cabal-install/jstg/*/*.jstg.json`): **444 modules** (`parsec-3.1.18.0`, `Cabal-3.17.0.1`, `Cabal-syntax-3.17.0.0`, `cabal-install-3.17.0.0`, `cabal-install-solver-3.17.0.0`, `stm-2.5.3.1`, `pretty`, `filepath`, `os-string`, `exceptions`), containing **42,305 functions**, **52,358 thunks**, and **109,967 non-zero-arg call sites**.

### 2.1 Function Eligibility vs Rejection Gates (61,733 Functions)

Every non-`let-no-escape` STG function (`args > 0`) falls into exactly one of six mutually-exclusive buckets (`[Verified Fact]`):

| Bucket | Structural Definition | `boot-archive` (`19,428` FUNs) | `eco-cabal-install` (`42,305` FUNs) | Primary Unlock Wave |
| :--- | :--- | ---: | ---: | :--- |
| **A. Eligible today** | Single scalar return, $\le 6$ args, intra-module calls only, no ADT `case`/`Con`, 0 heap thunks | **129 (`0.66%`)** | **11 (`0.026%`)** | Already live (`$pure` / `$pureRec`) |
| **B1. Multi-return pure workers** | Returns unboxed tuple `(# a, b #)` (`singleResult == null`), known calls, 0 heap thunks | 69 (`0.36%`) *(+1,908 tuple `ConE`s)* | 254 (`0.60%`) *(+4,096 tuple `ConE`s)* | **Wave 23 (`$unboxed` sibling ABI)** |
| **B2. Cross-module strict ADT/scalar** | Known intra + cross-module exact calls, ADTs/`Bool`/`Con`, **0 lazy heap thunks** | **1,495 (`7.70%`)** | **6,542 (`15.46%`)** | **Wave 22B + Wave 24 (`$jvmDirect`)** |
| **B3. Intra-module strict ADT/scalar** | Known intra-module calls only, ADTs/`Bool`/`Con`, **0 lazy heap thunks** | **9,746 (`50.16%`)** | **15,118 (`35.74%`)** | **Wave 24 (`$jvmDirect`)** |
| **E. `State#` (`IO` / `ST`) workers** | Carries zero-width `Rep.VOID` `State#` token (`ByteArray#`, `Addr#`, `IORef`, or RTS ops) | **2,858 (`14.71%`)** | **4,115 (`9.73%`)** | **Wave 24B (`Rep.VOID` array loops) + Wave 29** |
| **C. Lazy-allocating known-call** | Known calls only, but allocates $\ge 1$ local heap `Thunk` (`let`) on some path | 2,289 (`11.78%`) | 5,927 (`14.01%`) | **Wave 26A (`Thunk.Once` / non-CAS) + Wave 32 (`OptimisticEval`)** |
| **D. Higher-order / PAP callers** | Invokes a formal parameter, local variable, or non-exact `Pap` (`Apply`) | 2,842 (`14.63%`) | 10,338 (`24.44%`) | **Wave 28 (Typed `Pap.apply*`) + Wave 31 (C2 Speculation)** |

**Key structural discoveries from the function census (`[Verified Fact]`):**
1. **The `Bool` / ADT Return Paradox:** Out of `61,733` functions, `53,637` (`86.9%`) have a single `lifted`/`unlifted` return type — including *every* Haskell predicate returning `Bool` (`False | True`) or `Ordering` (`LT | EQ | GT`)! `if (lane.isRef()) continue;` in `PureWorkerLowering.java:481` rejects `100%` of recursive predicates (`safe` in `nqueens`, `elem`, `<=`, `member`) from `$pureRec`.
2. **Local Closure Free Variables:** `4,659` (`24.0%`) of `base` functions and `16,256` (`38.4%`) of `cabal-install` functions are local helper closures (`where go !acc i = ...` capturing loop bounds like `len` or `seed`). `PureWorkerLowering` currently ignores non-zero-free-var local closures, rejecting even pure scalar loops like `tail-sum:int64`!
3. **`$w*` Worker Prevalence:** GHC's Worker/Wrapper pass emitted `1,678` `$w*` workers in `boot-archive` and `7,629` `$w*` workers in `cabal-install` (`18.0%` of all functions). Among functions with explicit multi-slot `type_reps`, `88.5%` (`649 / 733`) are `$w*` CPR/tuple workers currently forced onto `Fiber` array banks.
4. **Unused JSTG v2.3 `OptFacts` Plumbing:** `Reader.java:398-462` (`W17-1`) already parses and validates `"2.3-draft"` optimization facts (`tag_sig: "whnf" | "con_tag_1..8"`, `strictness: ["S","L","A"]`, `one_shot`, `cpr: "flat_con"`), **but** `frontend/src/GhcJvm/Frontend/Export.hs:167,190` still stamps `"2.2-draft"`, so `0 / 651` modules on disk currently carry `OptFacts`!

### 2.2 Call-Site Saturation & Cross-Module Tax (141,136 Call Sites)

Across all `app` expressions with $\ge 1$ argument (`[Verified Fact]`):

| Call-Site Category | `boot-archive` (`31,169`) | `eco-cabal-install` (`109,967`) | Current Lowering vs Target |
| :--- | ---: | ---: | :--- |
| **1. Local join point (`let-no-escape`)** | `3,071` (`9.9%`) | `7,252` (`6.6%`) | Local jump / label |
| **2. Intra-module local function (exact arity)** | `1,807` (`5.8%`) | `5,163` (`4.7%`) | Closure call → **Lambda-lifted `$jvmDirect`** |
| **3. Intra-module top function (exact arity)** | `7,924` (`25.4%`) | `18,841` (`17.1%`) | `$direct` → **`$jvmDirect` / `$unboxed`** |
| **4. Cross-module function (exact arity)** | **`9,558` (`30.7%`)** | **`50,957` (`46.3%`)** | Opaque `this.infos[k]` → **Wave 22B `invokestatic`** |
| *Subtotal: Statically known, exact-arity calls* | **`22,360` (`71.7%`)** | **`82,213` (`74.8%`)** | **Directly monomorphizable** |
| **3b/4b/4c. Known target, under/over-saturated** | `5,203` (`16.7%`) | `10,723` (`9.8%`) | Specialized `Pap` / 2-step direct call |
| **5 + 6. Unknown higher-order var / thunk (`Apply`)** | **`3,606` (`11.6%`)** | **`17,031` (`15.5%`)** | **Wave 28 `apply*` + Wave 31 C2 profile inlining** |

### 2.3 Local Heap Thunk Taxonomy (46,240 Heap Thunk Sites)

| Local Heap Thunk Property | `boot-archive` (`9,860`) | `eco-cabal-install` (`36,380`) | Optimization |
| :--- | ---: | ---: | :--- |
| `"update": "updatable"` | `9,001` (`91.3%`) | `31,698` (`87.1%`) | Wave 26A non-CAS single-cap claim (`Thunk.java`) |
| `"update": "single-entry"` | **`859` (`8.7%`)** | **`4,682` (`12.9%`)** | `ISO-03` `SingleEntryThunk` (no CAS, no `UpdateFrame`) |
| Pure selector shape (`case x of Con .. -> f_i`) | `243` (`2.5%`) | `1,843` (`5.1%`) | `ISO-03` `SelectorThunk` (`ADR 0013` §3 shortening) |

---

## 3. Audit of All 35 Warm Benchmark Cells & 1-Day Falsification Gate

Classifying all 35 warm cells in snapshot `2026-11-14-post-wave18-darwin3` (`12.74×` geomean) by actual kernel bottleneck (`[Verified Fact]`):

1. **Already Lowered to `$pureRec` (`3 / 35` cells = `8.6%`):**
   - `collatz:default` (`0.62×`), `tak:default` (`1.79×`), `fib:default` (`2.12×`).
2. **Directly Compiler-Unlockable via Waves 22–26 (`20 / 35` cells = `57.1%`, currently `9.35×–104.80×`):**
   - **Strict ADT / list / scalar / `$w*` kernels (`10` cells):**
     - `rb-tree-map:default` (`12.09×` — `data Tree = E | T !Color !Tree !Int !Int !Tree` is 100% bang-strict, 0 runtime thunks),
     - `nqueens:default` (`9.35×` — `safe` walks strict `(c : placed)` and returns `Bool`),
     - `tail-sum:int64` (`13.91×` — `go !acc i` rejected only due to captured free vars `s, nn`),
     - `tail-sum:integer-tail` (`15.78×`), `word-bitops:wrapper` (`17.15×`), `word-bitops:direct` (`14.79×`),
     - `carry-overflow:default` (`12.36×` — unboxed-tuple `plusWord2#` / `addIntC#`),
     - `higher-order-pap:fusion` (`11.59×`), `bytestring-builder-binary:default` (`19.71×`), `json-parse-render:default` (`10.85×`).
   - **`State#` (`Rep.VOID`) `ByteArray#` / `Addr#` / `BigNat` primop loops (`8` cells):**
     - `bytearray-compare-copy:{copy,eq,first-diff,last-diff}` (`32.23×`, `32.14×`, `31.42×`, `31.25×` — `~700 ms` dominated by `8.4M` iterations of `fillBytes` `State#` byte-write tail loop + `4.2M` iterations of `checksumBA` `indexWord8Array#` tail loop),
     - `addr-scan-copy:default` (`24.19×` — identical `fillBuf`/`checksumBuf` `State#` `Addr#` loops),
     - `bignum-arith-show:{arith,show}` (`104.80×`, `38.19×` — sub-ms C1 warmup + `BigNat` limb loops),
     - `integer-divmod:default` (`11.77×`).
   - **Leaf `unsafe` FFI wrappers (`2` cells):** `ffi-downcall-upcall:{unsafe-downcall,foreignptr-finalize}` (`32.23×`, `32.01×`).
3. **Not Solved by Static Pure/Strict Lowering Alone (`12 / 35` cells = `34.3%` — Targeted by Waves 26A, 28, 29):**
   - *Genuine lazy stream graph (`1` cell):* `thunk-sieve:default` (`15.84×`) — requires Wave 26A non-CAS single-cap `Thunk` claim + `Thunk.Once`.
   - *Deliberately `NOINLINE`-opaque PAP (`1` cell):* `higher-order-pap:opaque-pap` (`24.36×`) — requires Wave 28 virtual `Pap.apply*` bimorphic inline caching.
   - *RTS scheduler / `MVar` / `STM` / exception unwind / FFI callback (`10` cells):* `exception-catch-unwind:{sync,async,cancel-O0}` (`24.76×`, `19.25×`, `17.27×`), `atomic-primops-cas` (`8.65×`), `mvar-pingpong` (`8.17×`), `thread-enumerate` (`8.08×`), `stm-contended-bank` (`7.38×`), `ffi-downcall-upcall:callback` (`5.85×`), `thread-ring` (`4.70×`), `ffi-downcall-upcall:safe-downcall` (`2.40×`) — requires Wave 29 RTS fast paths.

### 3.1 The 1-Day 4-Kernel Falsification Gate (Execute First)

Before scaling Waves 22–26 across the whole compiler, validate the core hypothesis on **4 sentinel cells** in an isolated prototype:
1. `nqueens:default` (`9.35×`): admit `Bool`/enumeration tag returns + strict `Con` list scrutiny in `$jvmDirect`.
2. `rb-tree-map:default` (`12.09×`): admit bang-strict ADT (`Tree`) scrutiny & allocation in `$jvmDirect`.
3. `tail-sum:int64` (`13.91×`): lambda-lift read-only captured free vars (`s, nn`) in local `go` into `$pureRec`.
4. `bytearray-compare-copy:eq` (`32.14×`): admit `Rep.VOID` (`State#`) + `ByteArray#`/`MutableByteArray#` read/write primops into loop lowering.

**Pass criterion:** All 4 cells must drop into **`< 3.0×` native** (`3×–10×` speedup) with 100% differential/stack/async-exception conformance. If any cell fails to drop below `3.0×`, JFR-diagnose the residual bottleneck immediately before widening scope.

---

## 4. Stage 1 Roadmap: `12.74× → 3.5×–4.5×` (Waves 22–26 — Escaping the STG Interpreter)

```mermaid
flowchart LR
  JSTG["GHC 9.14 JSTG v2.3\n(OptFacts: whnf, S/L/A, cpr)"] --> G["Two-Tier Compiler Lowering"]
  G -->|"Known pure/strict/VOID\n(58-75% of code)"| FAST["Typed JVM Workers\n$pure / $pureRec / $unboxed / $jvmDirect"]
  G -->|"Dynamic lazy / async / yield\nfallback"| SLOW["Exact RTS Machine\nCode.run + Fiber + Thunk + Dispatcher"]
  FAST -->|"depth==0 | fuel==0 |\nunforced Thunk"| SLOW
```

1. **Wave 22A — `Export.hs` JSTG `2.3-draft` `OptFacts` Activation + `--frontend-cotune` Boot Refresh + Proven ISO Promotion:**
   - Upgrade `frontend/src/GhcJvm/Frontend/Export.hs` to emit `"2.3-draft"` `tag_sig` (`whnf` / `con_tag_*` from `idLFInfo_maybe`), `strictness` (`S`/`L`/`A` from `idDmdSig`), `one_shot`, and `cpr` (`flat_con`), and re-export all 207 `boot-archive` modules with `--frontend-cotune`.
   - Promote proven standalone winners `boundedDirectTail` (`ISO-02a`), `singleEntryThunk` (`ISO-03a`), and `selectorThunk` (`ISO-03b`), and include `GHC.Internal.Bignum.*` in Leyden `AotWarmupMain`.
2. **Wave 22B — Load-Time Cross-Module Monomorphization (`Loader.java` / `Linker.java`):**
   - Eliminate the `46.3%` cross-module `this.infos[k]` / `this.cons[k]` / `this.statics[k]` indirection tax via post-`Loader.check` `java.lang.classfile` `CONSTANT_Dynamic` (`condy`) folding and direct `invokestatic Target.$jvmDirect` / `$unboxed` linking across modular `.jar`s.
3. **Wave 23 — Multi-Result `$unboxed` Sibling Worker ABI:**
   - Emit static `$unboxed` entrypoints returning primary scalar/ref in the JVM return register and secondary lanes (`≤ 4` `long`/`double` + `≤ 2` refs) in `Capability` scratch fields (`retW0..3`, `retD0..3`, `retR0..1`) for known callers only, unlocking all `$w*` unboxed-tuple and CPR workers without bloating polymorphic `Code.run` callers.
4. **Wave 24 — Bounded-Depth `$jvmDirect` Over ADTs, `Bool` Tags, Local Free-Var Loops, & `State#` Array Primops:**
   - Admit `Bool`/enumeration unboxed tag returns, lambda-lifted local closures (`free ≤ 4`), bang-strict/`whnf` ADT traversal & `Con` construction (`MAX_JVM_DIRECT_DEPTH = 64` + `PURE_QUANTUM` fuel checks), and non-suspending `Rep.VOID` (`State#`) `ByteArray#`/`MutableByteArray#`/`Addr#` loops (`bytearray-compare-copy`, `addr-scan-copy`).
   - On `!(x instanceof Con)` (an actual lazy `Thunk` at runtime), `depth == 0`, or `fuel == 0`, return `BOUNCE` / materialize onto `Fiber` (`INV-STACK-001..005`).
5. **Wave 25 — Default `-funbox-small-strict-fields` + Wider Flat `Con` Shapes (`W2R2`, `W3R1`, `W4`, `R5..R8`) + Native `double` Lanes.**
6. **Wave 26A & 26B — Dispatch-Observed Non-CAS Single-Cap `Thunk` Claim + `TMC` (`ISO-06`) + Stream Fusion + Inline 1–2 Limb `BigNat` `div`/`mod` + Mega-Switch Splitting (Graal CLI compile cure).**

---

## 5. Stage 2 Roadmap: `3.5×–4.5× → 1.0×–2.0×` Native Parity (Waves 27–30)

Even after `55%–75%` of static code runs in `$jvmDirect`/`$unboxed`, four specific native-GHC advantages must be matched to bring the full suite geomean into **`1.0×–2.0×`**:

### Wave 27 — Nursery-Competitive Memory & Escape Analysis (`UseCompactObjectHeaders` + Coalesced Alloc Charge + ZGC)
- **Why native GHC wins today:** GHC bumps `Hp += N` once per basic block (2 instructions, 8-byte header, zero write barrier on young initialization). On JVM, per-object `allocCounter` updates (`D-112`) add load/add/store traffic on every `new Con` and risk inhibiting loop vectorization, while default 12–16B headers + G1GC card barriers inflate young-gen traffic.
- **Technical plan:**
  1. **Keep `Con.<init>` / `Pap.<init>` 100% pure field stores** (zero static/counter side effects inside `<init>`) so HotSpot C2 `-XX:+DoEscapeAnalysis` and Graal Partial Escape Analysis scalar-replace short-lived `Maybe`, `(a, b)`, `Either`, and iterator `Con`s to **0 bytes / 0 instructions**.
  2. **Basic-block / fuel-quantum allocation charge coalescing:** Sum static `Con`/`Thunk`/`Pap` byte sizes per basic block (matching GHC's `Hp += block_bytes`!) and flush `Fiber` allocation-limit checks at safe points (`INV-STACK-003`), preserving exact `allocationLimit` semantics.
  3. **JDK 25 `-XX:+UseCompactObjectHeaders` (`JEP 450/519`) + Generational ZGC / ParallelGC profiles:** Shrinks every JVM object header to **8 bytes** (matching GHC's 8-byte info pointer!), shrinking `Con.W1` / `Con.R1` / `Thunk.R1` from `24B → 16B` (`-33%` L1/L2 cache footprint).

### Wave 28 — Higher-Order Fast-Apply (`Pap` / `Func` Virtual `apply*` + C2 Bimorphic Inline Cache)
- **Target:** The `11.6%–15.5%` unknown higher-order call sites (`higher-order-pap:opaque-pap` `24.36×`, `parsec`, `real/eff/*`, dictionary methods).
- **Technical plan:**
  - Add typed virtual fast-apply methods on `Closure` / `Pap` (`applyW(cap, f, long x, depth)`, `applyR(cap, f, Object x, depth)`, `applyWW`, `applyRR`, `applyWR`).
  - Specialized flat `Pap` subclasses (`Pap.W2_applyW`, etc.) override `applyW` to invoke `TargetClass.f$jvmDirect(cap, f, this.w0, this.w1, x, depth - 1)` directly in registers without touching `Fiber.w[]`/`r[]`.
  - Unlike `ISO-08` (`invokedynamic` `MethodHandle` PIC trees that bloated C2 inline budgets), a plain Java virtual call `fn.applyW(...)` uses **zero extra bytecode** and unlocks HotSpot C2's native **bimorphic receiver class inline cache**, inlining `mkPAP` straight across `{-# NOINLINE applyPAP #-}`!

### Wave 29 — Zero-Overhead RTS Fast Paths (`Fiber`, $O(1)$ `Catch` Unwind, Lock-Free `MVar`/`STM`, Direct `unsafe` FFM)
- **Target:** The `10 / 35` RTS/FFI suite cells (`2.4×–32.2×`) that otherwise mathematically floor the 35-cell geomean above `2.1×`:
  1. **Split `Fiber.pushContinuation` vs `pushSpecialFrame`:** 4-instruction inline push for normal continuations (`unwindKind == 0`), zero `lowestCatchRsp`/`specialTop` branches on ordinary calls.
  2. **$O(1)$ `lowestCatchRsp` Exception Unwind + Per-Fiber Update-Frame Bitmap:** Jump directly to `lowestCatchRsp` on `Abi.RAISE`, reverting only `Thunk` update frames marked in a 64-bit stack-word bitmap (`exception-catch-unwind:sync` `24.8× → <2.5×`).
  3. **Inline CAS Uncontended `MVar` & Stack-Allocated 2-Slot `StmTxn`:** Fast-path uncontended `takeMVar`/`putMVar` and $\le 2$-`TVar` `atomically` blocks without `RtsLock` or heap log allocation (`mvar-pingpong`, `stm-contended-bank`, `atomic-primops-cas` `7.4–8.7× → 1.5–2.2×`).
  4. **Direct Static `MethodHandle.invokeExact` for `ccall unsafe` Inside `$jvmDirect`:** Because `foreign import ccall unsafe` cannot block, GC, or re-enter Haskell (`INV-FFI-002`), invoke `static final` JDK 25 FFM downcall handles directly from `$jvmDirect` without unmounting `Fiber` (`unsafe-downcall` & `foreignptr-finalize` `32.2× → ~1.1×–1.4×`).

### Wave 30 — Full GHC `-O2` Frontend Unfolding & Specialization Parity
- Compile `boot-archive` and `-O2` user builds with full GHC `-O2` cross-module unfoldings (`-fexpose-all-unfoldings` on small combinators, `-fspecialise-aggressively`, `-fdicts-strict`, `-fspec-constr`) paired with Wave 22B load-time monomorphization so cross-package typeclass dictionaries and stream combinators specialize identically to Hadrian `-O2` native builds.

---

## 6. Stage 3 Roadmap: `1.0×–2.0× → <1.0×` Native (Waves 31–33 — Beating `ghc -O2` via JIT/SIMD/Valhalla)

`collatz` (`0.62×` native) already proves that when `Fiber` overhead is removed, HotSpot C2 can beat `ghc -O2`'s static native code generator (`NCG`) by `38%`. Static ahead-of-time `ghc -O2` has **five fundamental structural blind spots** that a modern JVM (`JDK 25+` C2 / Graal / Vector API / Valhalla / Leyden) can exploit to push the overall benchmark geomean **below `1.0×` native**:

| Dimension | Static `ghc -O2` Native (`NCG`) Limitation | JVM Backend Superpower (`Waves 31–33`) | Target Ratio vs Native |
| :--- | :--- | :--- | ---: |
| **1. Dynamic Higher-Order & Dictionary Calls** | Indirect jump `jmp *(%rbx)` across separate-compilation / dynamic `Pap` boundaries; **zero runtime profile inlining** | **Wave 31A:** C2/Graal runtime receiver-type profiling speculatively inlines hot `Pap.apply*` / effect continuations with a 1-cycle deopt class guard | **`0.70× – 0.95×`** |
| **2. Loop Vectorization (SIMD)** | `ghc -O2` NCG **has no auto-vectorizer** (`1` scalar `Int64`/`Word8`/`Double` per loop turn; `Hp` checks block LLVM too) | **Wave 31B:** Strip-mined 1024-step fuel loops unlock C2 `SuperWord` / Graal NEON & AVX2 auto-SIMD + explicit `jdk.incubator.vector` intrinsics for `ByteArray#`, `Addr#`, `ByteString`, `Text`, `BigNat` | **`0.15× – 0.65×`** |
| **3. Conservative Static Laziness** | Static Demand Analysis *must* allocate heap `Thunk`s whenever strictness isn't provable across all static branches | **Wave 32:** **Fault-Reverting `OptimisticEval`** — runtime force-rate counters speculatively evaluate `99.9%`-forced pure thunks inline under bounded fuel; on `BOUNCE` or arithmetic/async fault, materialize the exact unevaluated `Thunk` (`const 42 (1 \`div\` 0) == 42` stays 100% intact!) | **`0.65× – 0.90×`** |
| **4. Boxed ADTs & Arrays of Structs** | Boxed `Array (Complex Double)` / `Maybe` / non-CPR ADTs always chase heap pointers; no Partial Escape Analysis | **Wave 33A:** **Graal PEA + Project Valhalla `value class` (`JEP 401`)** for identity-free `Con.W1/W2/R1/R2` & `Pap` — scalarized in registers across calls and flattened contiguously inside `Con[]` arrays! | **`0.50× – 0.90×`** |
| **5. Cold CLI Startup & Short Runs** | Raw Mach-O starts in `~2 ms` (GHC's traditional advantage on short runs) | **Wave 33B:** **Project Leyden AOT Code + Method-Profile Cache (`-XX:AOTCache`, `JEP 483/514/515`)** — Tier-4 compiled `boot-archive` + RTS code hot from `t = 0 ms` | **`~1.0×` warm, `<1.5×` cold** |

### Why Geomean `< 1.0×` Is Mathematically Realistic (`[Hypothesis]` with Falsifiers)

Across the 35-cell suite (and 114-program NoFib):
- **Vectorizable / register-unrolled scalar, bitwise, `ByteArray#`, `Addr#`, `ByteString`, and `BigNat` cells (`~40%` of cells):** Strip-mined SIMD + C2/Graal PGO targets **`0.20× – 0.75×` native** (anchored by `collatz` already at `0.62×` without SIMD).
- **Speculatively-inlined higher-order, parser, and strict/Valhalla ADT cells (`~40%` of cells):** `$jvmDirect` + compact headers + Valhalla value `Con`s + speculative `Pap.apply*` targets **`0.75× – 1.15×` native**.
- **Irreducibly concurrent / async-unwind / knot-tied lazy-graph cells (`~20%` of cells):** Wave 29 RTS fast paths + non-CAS single-cap `Thunk` targets **`1.20× – 1.80×` native**.
- **Composite geometric mean:** $0.45^{0.40} \times 0.92^{0.40} \times 1.45^{0.20} \approx \mathbf{0.76\times - 0.95\times}$ **native GHC `-O2`**.

---

## 7. Architectural Invariant Preservation Matrix

Every optimization across Waves 22–33 is strictly subordinate to the repository's non-negotiable invariants:

| Invariant | How Waves 22–33 Preserve It Without Compromise |
| :--- | :--- |
| **`INV-COMP-001..006`** | Pinned GHC 9.14 frontend + versioned JSTG (`2.3-draft` optional `OptFacts` with sound fallback); zero Python in shipped toolchain; `Closure` remains runtime-private; [`Codegen.java`](../../jvm/compiler/src/ghcjvm/compiler/Codegen.java) and [`native-hs/`](../../native-hs/) stay synchronized. |
| **`INV-STACK-001..005`** | `$pureRec`, `$unboxed`, and `$jvmDirect` are strictly **depth-bounded (`MAX_DEPTH = 64`) and fuel-bounded (`PURE_QUANTUM`) accelerators**. At `depth == 0`, `fuel == 0`, stack inspection, or unforced `Thunk`, execution bounces/materializes onto the explicit `Fiber` stack. `StackOverflowError` is impossible. |
| **`INV-RTS-001..004`** | Fibers/capabilities own scheduling; `CafBootstrap` never uses guest `<clinit>`; non-CAS `Thunk` claim is gated on dispatch-observed single-capability safe points (`ADR 0013` `L1–L5`); `TMC` mutates only unescaped thread-local tail cells followed by `VarHandle.storeStoreFence()`. |
| **`INV-HEAP-001..005`** | Ordinary JVM objects (and standard Valhalla `value class` JVM objects under opt-in JDK preview, noting `StableName#` identity table keying before enabling on `StableName`-reachable types); zero custom packed guest heap; exact `WeakTrace` root scanning. |
| **`INV-FFI-001..003`** | Standard JDK 25 FFM `Linker` `MethodHandle`s only; direct `invokeExact` without unmount applies **exclusively** to `ccall unsafe` (which by Haskell FFI contract cannot block, GC, or re-enter Haskell); `safe`/`interruptible` calls keep full root registration and bound-thread/unmount discipline. |
| **`INV-TEST-001..003`** | Zero oracle, threshold, or expected-output edits; every wave validates against differential native GHC outputs, `StackCheck`, `AsyncCheck`, `WeakCheck`, and `LitmusCheck`. |
