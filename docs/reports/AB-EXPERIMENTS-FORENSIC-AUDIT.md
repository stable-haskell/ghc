# Forensic Audit: Standalone A/B Campaigns, Benchmarked ISOs, and Pre-Benchmark `ISO-04..10` Traps

**Date:** 2026-11-14  
**Scope:**
1. **7 Recorded A/B Campaigns:** `ab_experiments` in `docs/reports/perf-history.json`, `scripts/perf_dashboard.py` (`733b687b4`), and raw campaign JSONs in `/tmp/bench-darwin3-results/{iso-01-03,iso-02,iso-08,w18}`.
2. **Benchmarked ISOs & `feat/w22a` Merge:** `exp/iso-01` (`d75ab3334`), `exp/iso-02` (`5fa39064d`), `exp/iso-03` (`b720c0d34` + `bf856abd7`), `exp/iso-08` (`3943bd421` + `b5a502aed`), `w18-cotune` (`2c62191ce`), and `feat/w22a` (`62c2f5412`).
3. **Unbenchmarked ISOs (Queued for Wave 22A / Wave 26A):** `exp/iso-04` (`ed7660e56`), `exp/iso-05` (`b9b8e2e7e`), `exp/iso-06` (`6570b7c00`), `exp/iso-07` (`62b5f9765`), `exp/iso-09` (`7edbe0e81`), and `exp/iso-10` (`16bb60442`).

**Evidence Standard (`INV-TEST-002`):** `[Verified Fact]` = directly observed in git commits, source lines, JSTG JSONs, or raw benchmark outputs; `[Inference]` = direct mechanical consequence of verified facts and HotSpot C2 / Graal / CPU semantics; `[Hypothesis]` = falsifiable candidate cause requiring a targeted diagnostic counter or rerun.

---

## 1. Executive Verdict Matrix

| Target | Recorded Delta (Temurin Warm / NoFib) | Audit Verdict | Primary Mistake / Defect Found | Required Fix / Optimization |
|---|---|---|---|---|
| **A/B Harness** (`perf_dashboard.py`) | 7 entries in `perf-history.json` | **Flawed metric** | Compares `(JVM/Native)` across runs up to 3h10m apart (up to `17.2%` native drift); **silently drops crashed cells** | Interleave ABBA against shared native run; fail closed on dropped/crashed cells; log git SHA & `-D` flags |
| **ISO-01** `scalarReturnAbi` | `+2.0%` / `+5.4%` (regress) | **Incomplete code** | **Zero consumer unpack emitted** — allocates 3 heap objects per return instead of 0 | Drop; superseded by static `$unboxed` sibling entrypoints (Wave 23) |
| **ISO-02a** `boundedDirectTail` | `-2.9%` / `-2.5%` (**win**) | **Real win (keep)** | Admits self-recursion (`caller == callee`, forcing bounce every 24 iters); duplicates arg-load bytecode | Exclude `caller == callee`, skip budget on leaf tail calls, pass budget in local/arg (`Wave 22C`) |
| **ISO-02b** `immediateReturnCont` | `+0.1%` / `+4.5%` (dropped) | **Salvageable win** | Unbounded AST duplication (`~1.7×` `tak` bloat); `+14.9%` `thunk-sieve` was `-17.2%` native drift! | Salvage `-18.2%` `tail-sum` / `-16.0%` `rewrite` via `AST <= 8` size gate or shared join label (`Wave 22C`) |
| **ISO-03a** `singleEntryThunk` | `-4.3%` / `-1.9%` (**win**) | **Real win (widen)** | Rejects diamond `case` paths, word-capturing thunks, and `"clone*"` array primops; retains env | Allow per-path single-entry, call `Thunk.singleEntry(words, refs)`, fix primop set, `clearEnv()` (`Wave 22C`) |
| **ISO-03b** `selectorThunk` | `-4.1%` / `+0.0%` (promoted) | **Carries active debt** | **`new ShortenedField(ft)` heap wrapper + 2-frame forcing** on unevaluated fields; GC trace tax | **Urgent (`Wave 22C`):** Delete `ShortenedField` + `FORWARD_FRAME` + `WeakTrace` hook + dead body block |
| **ISO-08** `EvalBootstrap` PIC | `+24.5%` / `+6.5%` (regress) | **Broken & slower** | Crashed `rewrite`/`nqueens` (`ClassCastException` silently dropped!); forked post-Wave-17; slower than `W3-1` | Drop PIC; keep only transitive `unwrapWhnfOrNull` helper (with `instanceof Con` check) |
| **W18-Cotune** `--frontend-cotune` | n/a / `-3.1%` (3 shootout) | **Understated win** | `boot-archive` SHA (`9e1a3561…`) identical in both arms — **`base`/`bytestring` were NOT cotuned!** | Rebuild `boot-archive` with cotune so cross-module `-fspec-constr` fires (`Wave 22A`) |
| **ISO-06** `TMC` *(unbenchmarked)* | *Pending* | **CRITICAL TRAP** | Matches ~0 real GHC functions (`map`/`filter` refused) **while de-`final`-izing `Con.R2.r1` + fence globally!** | Restore `final Con.R2.r1` (use separate `Con.TmcR2` cell) + unwrap `$w*`/joins/`Int#` counters (`Wave 22C`) |
| **ISO-05** `FlatPap` *(unbenchmarked)* | *Pending* | **2 Traps Found** | 10 `Pap` subclasses trigger C2 megamorphic cliff; `Apply.adopt` re-boxes grown flat PAPs back to `Pap.N` | Keep flat shapes on growth (`R1->R2`), `tableswitch` in `Apply`, benchmark branch-vs-`master` (`Wave 22C`) |
| **ISO-07** `TopCache` *(unbenchmarked)* | *Pending* | **3 Traps Found** | Gates are **non-`final` statics**; `rsHighWater` runs unconditionally; runtime 4-way `switch` per push/pop | Make flags `static final`, cache refs only with static slot methods, factor out `ZGC` (`Wave 22C`) |
| **ISO-04** `Caf/Condy` *(unbenchmarked)* | *Pending* | **Startup Fence Tax** | Fires `MutableCallSite.syncAll` once per CAF ($N$ global fences); `cafBootstrap` shadows `manifestCondy` | Batch `syncAll` at link end; add seal counters; run 3-arm matrix (`off`, `condy-only`, `caf-only`) |
| **ISO-09** `LoaderCondy` *(unbenchmarked)* | *Pending* | **Cold-Start Tax** | Parses + rebuilds **every** loaded class even with 0 matches; overlaps `ISO-04` | Skip rebuild when 0 matches; add site counters; separate cold vs warm vs `ISO-04` |
| **ISO-10** `TraceJIT` *(unbenchmarked)* | *Pending* | **Global Lock Tax** | `observe` takes `synchronized (GEN_LOCK)` on **every `CONTINUE` block**; no block-body inlining | Lock-free/sampled hotness + 1-entry `tryEnter` cache + hoist `stepGate` before benchmarking |

---

## 2. Methodology & Harness Mistakes in the 7 Recorded A/B Runs

### 2.1 Ratio-of-Ratios Without Shared Native Control (Up to 17pp False Swing)
- **`[Verified Fact]`** `ab_warm_metric` (`scripts/perf_dashboard.py:1136-1173`) pairs `base_ratio = jvm_mean / native_mean` against `exp_ratio` from separate runs taken **19 minutes to 3 hours 10 minutes apart** (`iso01-off` started `05:12Z`; `iso02-immret` started `08:22Z`, with `mean_loadavg_1m` spanning `2.25–3.21` and `max_loadavg_1m` peaking at `4.12` on an 8-CPU host while `noisy_host` only trips above `8.0`).
- **`[Verified Fact]` Smoking Gun #1 (`ISO-02b` `thunk-sieve` Temurin `+14.9%` "regression"):**
  - Base (`iso01-off`): `jvm = 24.390 ms`, `native = 1.615 ms` (`15.10×`).
  - Exp (`iso02/immret`): `jvm = 24.201 ms` (**`-0.8%` faster**), `native = 1.338 ms` (**`-17.2%` faster** → `18.09×`).
  - Nearly 100% of the reported `+14.9%` regression was cross-run native-denominator drift. On GraalVM in the same experiment, `thunk-sieve` moved `-1.2%` (`native -1.3%`, `jvm -1.2%`).
- **`[Verified Fact]` Smoking Gun #2 (`ISO-02b` `opaque-pap` Temurin `+9.8%`):** Native moved `0.481 ms → 0.441 ms` (`-8.2%` jitter on a sub-millisecond timing) while JVM moved `10.354 ms → 10.814 ms` (`+4.4%`). At `blocks = 3`, the base file's own 95% CI on `opaque-pap` is `12.25×..34.70×` (`±45%`).
- **`[Verified Fact]`** Conversely, cells with large JVM deltas and flat native times are trustworthy: `tail-sum:int64` had native within `±0.6%` while JVM dropped `-17.5%` (`ISO-02a`), `-18.2%` (`ISO-02b`), and `-21.0% / -23.5%` (`ISO-03a`).

### 2.2 Silent Crash Dropping (Survivorship Bias in `ISO-08`)
- **`[Verified Fact]`** `bench_cells_to_map` (`scripts/perf_dashboard.py:619-684`) and `_nofib_ok_ratios` (`scripts/perf_dashboard.py:1185-1200`) silently drop `unresolved` or failed cells, and `ab_warm_metric` / `ab_nofib_metric` pair on the **set intersection** of surviving cells.
- **`[Verified Fact]`** In `ISO-08` (`/tmp/bench-darwin3-results/iso-08/`):
  - Warm `nqueens:default` failed completely on JVM (`jvm_blocks: 0/3`, `native_blocks: 3/3`) on both Temurin and Graal.
  - NoFib `rewrite` crashed on all 3 forks (`status: 4`) with:
    `ghc-jvm: fault: java.lang.ClassCastException: class ghcjvm.rts.Thunk$R1 cannot be cast to class ghcjvm.rts.Con`
  - `iso-08/nofib-graal.json` was never produced (`graal_nofib: null`).
- **`[Verified Fact]`** `perf_dashboard.py` silently shrank `paired` from `8 → 7` (recomputing `base_geomean` from `14.41× → 15.30×`) and `10 → 9` (`27.32× → 26.28×`) with zero failure warning in `perf-history.json`.

### 2.3 Lineage Confounding on `ISO-08` & Missing Provenance
- **`[Verified Fact]`** `exp/iso-01` (`d75ab3334`), `exp/iso-02` (`5fa39064d`), and `exp/iso-03` (`b720c0d34 → bf856abd7`) are single-parent commits directly on `0d51961b0`.
- **`[Verified Fact]`** `exp/iso-08` (`b5a502aed ← 3943bd421 ← 5781ffe0c ← bcbcb09e7 ← 6f1241dda`) forked **after the Wave 17 merge (`6f1241dda`)**, confounding Wave 17 runtime changes with `EvalBootstrap` when paired against `iso01-off`.
- **`[Verified Fact]`** Raw JSONs record neither the `jvm-ghc` git SHA nor the active `-Dghcjvm.codegen.*` flags (`jvm_extra_flags: []`), making `ISO-02a` vs `ISO-02b` and `ISO-03a` vs `ISO-03b` indistinguishable from raw JSON metadata alone.

### 2.4 Understated `W18-Cotune` A/B (`-3.05%` Was Intra-Main Only)
- **`[Verified Fact]`** Both `/tmp/bench-darwin3-results/w18/nofib/nofib-temurin.json` (`frontend_cotune: false`, `13:23Z`) and `nofib-cotune.json` (`frontend_cotune: true`, `13:04Z`) carry the **identical `boot_archive_compiler_rts_sha256: 9e1a3561…`**.
- **`[Inference]`** Because `boot-archive` (`base`, `bytestring`, `ghc-internal`) was not recompiled with `--frontend-cotune` (`-fdicts-strict -fspec-constr -flate-dmd-anal`), cross-module specialization across `Data.ByteString` boundaries could not fire. The measured `-3.05%` (`fasta -6.6%`, `k-nucleotide -1.4%`, `reverse-complement -1.1%`) reflects intra-`Main` optimization only.

### 2.5 Biased 8-Cell Subset & Unexplained `3.7×` NoFib Native Shift
- **`[Verified Fact]`** The 8-cell warm subset (`7× Tier-1 + json-parse-render`) omitted **all 11 Tier-2 cells** (bytearray/bignum/bitops), **all 10 Tier-3 cells** (concurrency/catch/FFI), and **all 3 `$pureRec` cells (`collatz`, `fib`, `tak`)** — allowing `ISO-02b`'s `~1.7×` `tak` bloat regression to slip past the 8-cell A/B until `feat/w22a` integration.
- **`[Verified Fact]`** Across the exact same 10 NoFib programs, JVM medians moved only `3.8%–6.3%` between the ISO campaign and Wave 18 (`anna` `4351 ms → 4518 ms`), whereas **native medians shifted `2.6×–5.6×`** (`anna` `93.5 ms → 360.6 ms`, `rewrite` `60.0 ms → 338.0 ms`), swinging the 10-benchmark ratio geomean from `27.32×` to `7.38×` with `native_ghc_flags: []` unlogged in both.

---

## 3. Code Audit & Individual Optimizations for Benchmarked ISOs (`01`, `02a/b`, `03a/b`, `08`, `feat/w22a`)

### 3.1 `ISO-01` (`scalarReturnAbi`, `d75ab3334`) — Consumer Unpack Never Emitted
- **`[Verified Fact]`** `Codegen.tryScalarConReturn` (`Codegen.java:10122-10243`) stores up to 2 words + 2 refs into `Capability` heap fields (`retInfo`, `retW0..1`, `retR0..1`) and encodes `FLAG | (tag << 4) | RETURN`, **but zero caller unpack code exists anywhere in the diff.**
- **`[Verified Fact]`** Every caller (`normalizeDirectResult` at `Codegen.java:9090, 9755`, `Dispatcher`, `Code.runDirect*`, `Info.invokeDirect*`) immediately invokes `Capability.materializeScalarReturn` (`Capability.java:205-243`), which clones `Info.fieldReps()` (`fieldReps.clone()`), allocates `new long[nw]` + `new Object[nr]`, and calls `Con.make(...)` — allocating **3 heap objects instead of 1** per scalar return while non-scalar transfers walk `scheduler.caps.get(id)` and store 5 zeros.
- **Action:** Keep rejected; static `$unboxed` sibling entrypoints (`Wave 23`) eliminate heap boxing at compile time with zero universal return-boundary tax.

### 3.2 `ISO-02a` (`boundedDirectTail`, `5fa39064d`, promoted in `feat/w22a`) — 3 Further Optimizations
- **`[Verified Fact]`** `feat/w22a` (`62c2f5412`) already hardened two gaps: caching `mountedCap` on `Fiber` and checking `inboxPending()`.
- **Remaining optimizations (`Wave 22C`, `[Inference]`):**
  1. **Exclude self-tail-calls (`caller == callee`) in `boundedTailEligible`:** Self-recursive tail calls that aren't lowered as local loops currently pay a budget check per iteration and a forced `Dispatcher` bounce every 24 links.
  2. **Skip budget checks on leaf tail calls:** When the statically known `$direct` callee makes no further tail calls, Java frame depth grows by at most 1 and needs no `tailBudget` decrement.
  3. **Pass `int tailBudget` locally or share slow-path arg spilling:** Removes `Capability.tailBudget` heap traffic (and cross-fiber thrashing) and avoids duplicating arg-load bytecode on both fast and slow branches (`sorting` `+3.4%` Graal).

### 3.3 `ISO-02b` (`immediateReturnCont`, `5fa39064d`, dropped in `feat/w22a`) — Salvaging `-18%` / `-16%`
- **`[Verified Fact]`** `inlineImmediateReturn` (`Codegen.java:9240-9256`) lowered the **entire continuation AST `k` inline a second time** at every `$direct` call site with **zero AST size gate**, causing multiplicative bytecode blowup on nested calls (`~1.7×` slower `tak`), while still emitting `pushFrame` + `popFrame` on the fast path.
- **How to salvage (`Wave 22C`, `[Inference]`):**
  - Gate `inlineImmediateReturn` on tiny continuations (`AST nodes <= 8` single-alt scalar/unbox continuations), **or** jump to a single shared in-method join label so the continuation body is emitted once per call site. Captures `-18.2%` `tail-sum:int64` and `-16.0%` `rewrite` with zero `tak` bloat.

### 3.4 `ISO-03a` (`singleEntryThunk`, `b720c0d34`, promoted in `feat/w22a`) — Widen Admission & Clear Env
- **`[Verified Fact]`** Four artificial restrictions currently cap `SingleEntryThunkLowering` (`SingleEntryThunkLowering.java:68-94`):
  1. Checks **total syntactic uses `uses.size() <= 1`** instead of its own documented *at-most-once-per-control-flow-path* criterion, rejecting mutually exclusive `case` branches.
  2. `Codegen` requires `words.isEmpty() && refs.size() <= 2`, leaving `Thunk.singleEntry(words, refs)` (`Thunk.java:424`) dead code and excluding all `Int#`/word-capturing one-shot thunks.
  3. `isSuspiciousOpName` substring-vetoes `"clone"`, rejecting entire functions that call `cloneArray#` / `cloneMutableByteArray#` instead of continuation-capture primops (`control0#`/`prompt#`).
  4. `SingleEntry.enter` never calls `clearEnv()`, retaining captured refs until the thunk cell itself dies.

### 3.5 `ISO-03b` (`selectorThunk`, `bf856abd7`, promoted in `feat/w22a`) — Urgent `ShortenedField` Removal
- **`[Verified Fact]`** `feat/w22a` (`62c2f5412`) inherited `bf856abd7`'s `ShortenedField` record verbatim (`14` references):
  1. When a `Selector` thunk projects a tuple field `f_k` that is an **unevaluated `Thunk`**, `tryShorten` (`Thunk.java:1090`) and `SelectorFrame` (`Thunk.java:1194`) allocate a **fresh heap wrapper `new ShortenedField(ft)`** and force in **two `ENTER` phases with two stack frames** (`SelectorFrame` + `FORWARD_FRAME`), explaining `bspt` (`+3.0% / +4.9%`), `sorting` (`+4.3%` Graal), and `symalg` (`+3.4%`).
  2. `WeakTrace.java:1306-1312` runs `instanceof Thunk.Selector` + `tryShorten()` on **every GC-traced object** (`Selector.refs()` allocates `new Object[]{…}` per call).
  3. `Codegen` still emits the unreachable selector body block on every selector site.
- **Action (`Wave 22C`):** Delete `ShortenedField` and `FORWARD_FRAME`; shorten in-place *only* when the projected field is already settled WHNF (`!(ft instanceof Thunk)`), remove the `WeakTrace` mutation hook, and omit the dead selector body block.

### 3.6 `ISO-08` (`EvalBootstrap` PIC, `3943bd421` + `b5a502aed`) — Soundness Hole & Negative ROI
- **`[Verified Fact]`** `3943bd421` unwrapped only one `INDIRECTION` level without rechecking `instanceof Con` (`rewrite` `ClassCastException` crash). Even after `b5a502aed` added transitive unwrapping, settled `Pap`/function indirections still bypass `instanceof Con` into constructor dispatch.
- **`[Verified Fact]`** Replacing `W3-1`'s ~12-bytecode inline `stateAcquire + instanceof Con` check with `invokedynamic` + `MutableCallSite` + `guardWithTest` chains + `synchronized` adaptation (`+38%` `opaque-pap`, `+37%` `fusion`) is inherently slower. Keep only transitive `unwrapWhnfOrNull` (guarded by `instanceof Con`).

---

## 4. Pre-Benchmark Audit of Unbenchmarked ISOs (`04`, `05`, `06`, `07`, `09`, `10`)

### 4.1 `ISO-06` (`TMC`, `6570b7c00`) — CRITICAL: ~0 Real Claims + Ungated Global `Con.R2` Tax
- **`[Verified Fact]` Near-zero claim rate on real GHC 9.14 output:** `TmcLowering.decide` (`TmcLowering.java:293-530`) requires the recursive call to sit in **evaluated `case`-scrutinee position**. Verified directly against `.build/boot-archive/docs/GHC.Internal.{Base,List}.jstg.json`: real GHC `map` and `filter` emit `let sat = map f xs in (:) ...` (lazy `let`-bound thunk tail, preserving infinite-stream termination) and are **refused** (`Iso06TmcCheck.java:245`), alongside unboxed `Int#` counters (`replicate`/`take`), `$w*` workers, and join points.
- **`[Verified Fact]` Ungated global tax violating `TODO.md` spec:** `Con.java:774` **permanently removes `final` from `Con.R2.r1` and adds an unconditional `VarHandle.storeStoreFence()` to `new Con.R2(...)`** across the entire runtime regardless of `-Dghcjvm.codegen.tmc`! Both arms of an on/off run inside `exp/iso-06` lose C2 `final`-field folding and execute a fence on every `(:)` and `(,)` cell.
- **Mandatory pre-benchmark fix (`Wave 22C`):** Restore `final` on `Con.R2.r1` (use a separate `Con.TmcR2` subclass for TMC spines only) and run `TmcLowering.drainStats()` + unwrap `$w*` workers, join points, and `Int#` word-counter lanes before benchmarking.

### 4.2 `ISO-05` (`Sealed Flat Pap + Wide Con`, `b9b8e2e7e`) — Megamorphic `Apply` + `adopt` Re-Boxing
- **`[Verified Fact]`** Part 1 structurally splits `Pap` (ungated) into **10 subclasses (`C0, R1, R2, W1, W2, W1R1, W1R2, W2R1, W2R2, N`)** with abstract virtual methods (`wordAt`, `refAt`, `argReps`, `copyWordsInto`), triggering HotSpot C2's `TypeProfileWidth=2` megamorphic vtable cliff when $\ge 3$ PAP shapes meet in `Apply`.
- **`[Verified Fact]`** `Apply.adopt` (`Pap.java:1001-1004`) **unconditionally allocates array-backed `new Pap.N(...)`**, throwing away the 24B flat layout on multi-step partial application!
- **Mandatory pre-benchmark fix (`Wave 22C`):** Add flat-preserving growth (`R1 + R1 -> ofR2`, `W1 + W1 -> ofW2`), switch on a `byte shapeTag` (`tableswitch`) in `Apply` instead of 10-way virtuals, and benchmark **branch-vs-`master`**.

### 4.3 `ISO-07` (`topStackCache` + `coalescedStackNulling` + `ZGC`, `62b5f9765`) — Non-`final` Flags & `switch` Access
- **`[Verified Fact]`** (1) `Fiber.TOP_CACHE_ON` and `COALESCE_NULLING_ON` (`Fiber.java:225, 232`) are **non-`final` `static boolean`s**, preventing C2 dead-code elimination even when off; (2) `if (rsp > rsHighWater) rsHighWater = rsp` (`Fiber.java:473, 964, 980`) runs **unconditionally** on every ref/info push; (3) `setTopW(topWCount++, v)` dispatches through a runtime 4-way `switch` and caches `long` word slots that never had GC write barriers.
- **Mandatory pre-benchmark fix (`Wave 22C`):** Make flags `static final`, gate `rsHighWater` under `COALESCE_NULLING_ON`, cache **refs only** via static slot helpers (`pushTopR0..3`), and benchmark `--gc zgc` separately.

### 4.4 `ISO-04` (`CafBootstrap` + `ManifestBootstrap`, `ed7660e56`) — Per-CAF `syncAll` Fence Storm
- **`[Verified Fact]`** `CafSite.seal` (`CafBootstrap.java:133`) executes `MutableCallSite.syncAll` once per CAF ($N$ global fences during startup), `statics[]`/`cons[]` arrays are still built in full, and `cafBootstrap=true` shadows `manifestCondy=true` on CAFs (`Codegen.java:12030-12042`).
- **Pre-benchmark fix:** Batch `syncAll` after link bursts, add seal counters, and run the 3-arm matrix (`off/off`, `condy-only`, `caf-only`).

### 4.5 `ISO-09` (`Loader` `condySpecialize`, `7edbe0e81`) — Unconditional Classfile Parse+Rebuild
- **`[Verified Fact]`** `intConstant` (`Loader.java:476-488`) covers `iconst_*`, `bipush`, `sipush`, and `ldc` cleanly, **but** `Loader.condySpecialize` (`Loader.java:327-355`) parses and rebuilds **every loaded module class** even when 0 windows match, taxing cold startup without logging rewrite counts.
- **Pre-benchmark fix:** Pre-scan and return original bytes untouched when 0 windows match, add rewritten/total site counters, separate cold vs warm, and compare directly against `ISO-04`.

### 4.6 `ISO-10` (`Dispatcher` `TraceJit`, `16bb60442`) — Global `GEN_LOCK` on Every Block
- **`[Verified Fact]`** Clean `static final` gate when off (`Dispatcher.java:31`), **but when on:** `TraceJit.observe` (`TraceJit.java:243-273`) acquires **`synchronized (GEN_LOCK)` on every `CONTINUE` block**, `tryEnter` (`TraceJit.java:307-345`) probes a `ConcurrentHashMap` on every dispatch-loop head, and compiled hidden-class superblocks (`emitRun`, `TraceJit.java:596-660`) still call `enterNurseryBuffering` + virtual `Code.run` + `stepGate` per step without block-body inlining.
- **Pre-benchmark fix:** Replace `GEN_LOCK` counting with lock-free/sampled hotness, guard `tryEnter` with an `Info` anchor bit or 1-entry cache, and hoist `enterNurseryBuffering` + `stepGate` to superblock boundaries before benchmarking.
