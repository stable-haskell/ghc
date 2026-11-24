# Deep-Dive: `bignum-arith-show:{arith,show,sentinel-t22671}` & `integer-divmod`

- Status: forensic design report. No code changes.
- Scope: compiler + `ghc-bignum` boot JSTG + RTS on the JVM (Temurin 25 / GraalVM 25).
- Base tree: `07d4ebf8a` (Wave 11–13B, includes `WO-W34AP` `7567f54a0` and `WO-W34AO` `ba699d01b`).
- Sibling reference (READ-ONLY): `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/wt-w34b-jd`
  uncommitted diff = in-flight Wave 14 `WO-W34AR`.
- Latest perf snapshot in either tree: `2026-11-24-post-wave37-darwin4`
  (predates `W34AP`; see §1.3 for what that implies).
- Label legend (`INV-TEST-002`): **[F]** = read directly from code/snapshot in
  this session; **[H]** = inference or work-order assertion needing the stated
  measurement. Work-order-claimed post-`W34AP` ratios are **[U]** (unattested:
  no snapshot, no commit-message numbers).

## 0. Verdict up front

Verified post-Wave-37 Temurin warm ratios **[F]** (`docs/reports/perf-history.json`,
snapshot `2026-11-24-post-wave37-darwin4`):

| Cell | Native | JVM Temurin 25 | Ratio | GraalVM 25 | CLR .NET 10 |
|---|---|---|---|---|---|
| `arith` | `0.0093 ms` | `0.0623 ms` | **6.66x** | 8.36x (`0.0753 ms`) | 4.41x (`0.0344 ms`) |
| `show` | `0.0219 ms` | `0.186 ms` | **8.48x** | **19.36x** (`0.278 ms`) | 0.78x (`0.0425 ms`, own native `0.054 ms`) |
| `integer-divmod` | `1.575 ms` | `3.763 ms` | **2.39x** | 2.03x (`3.155 ms`) | 4.37x (`5.768 ms`) |
| `sentinel-t22671` | cold `81.2 ms` | cold `1077 ms` (13.27x) | warm: none (cold-only) | cold 14.76x | — |

Three different diseases, not one **[F]** (paths, verified by direct `Carbon#High` senior code audit of `Main.hs` + `BigNatOps.java`):

> [!IMPORTANT]
> **Senior Review Ground-Truth Corrections (`Carbon#High` Direct Audit of `Main.hs` & `BigNatOps.java`):**
> 1. **`arith` (`6.66x` @ `post-wave37`) executes ZERO `BigInteger.divideAndRemainder` calls **[F]**:** In `Main.hs:26-41`, `limb seed r` is positive and `<= 2` limbs (`< 2^128`), `x * y` is `<= 4` limbs, and after all 32 rounds `acc = sum_{r=0..31} x_r * y_r < 32 * 2^256 = 2^261` is **`<= 5` limbs**, whereas `modulus = 2^4096 - 159` is **`64` limbs**. Both STG `fastModReturnA` (`isSmallVsWide`: `an < bn` at `BigNatOps.java:8988`) and counted-loop `countedDiv` (`compareCountedMag < 0` at `BigNatOps.java:1132`) short-circuit `a mod modulus = a` in $O(1)$ without ever reaching `BIGINTEGER_QUOTREM_CROSSOVER = 32`! Why `post-wave37` spent `62.3 µs` vs `9.3 µs` native: (a) boxed `rounds :: Int` defeated `CountedIntegerLoopPlan` pre-`W34AP` (`7567f54a0`), forcing 32 STG rounds × ~10 heap `ByteArray`+`Con.R1` allocations (`~320` heap allocs/call), (b) `modulus = 2^bits - 159` inside `arithKernel bits rounds seed` is recomputed per `seed` on JVM while GHC `-O2` full-laziness floats it to `bits`, and (c) even inside `runCountedIntegerLoop` (`BigNatOps.java:364,709`), post-`W34AP`/`W34AR` still runs a **quad-switch interpreter** (`execCountedQuads`: 15 quads × 32 rounds = 480 switch dispatches + `COUNTED_SCRATCH.get()` + eager 64-limb `System.arraycopy` of `modulus` in `initCountedReg` at `:839` on every call!). Meanwhile, genuine `an >= bn >= 32` modular reductions (RSA/`modPow`) *do* hit `BIGINTEGER_QUOTREM_CROSSOVER = 32` (`§4`, Proposal `R-1`).
> 2. **`sentinel-t22671` (`~206.5 ms` 1st eval → `0.024 ms` warm) is CAF memoization + `integerShowLength`, NOT a refusal **[F]**:** `Main.hs:61` asserts `n == 315653` (so a refusal would throw `error`), `BigNatOps.integerShowLength` (`:11676`) calls `integerToStringBytes(n, Integer.MAX_VALUE)` (bypassing `SHOW_MAX_BYTES = 2048` and rendering all 315,653 digits via `BigInteger`/`decimalBytesDC` on first evaluation in `~206.5 ms`), and `sentinelKernel :: Int` (`Main.hs:57-63,73`) has **zero parameters** — it is a top-level **CAF** (`INV-RTS-003`)! Warmup iteration 1 evaluates and updates the CAF to `I# 315653#`; every subsequent warm iteration reads the evaluated CAF in `0.024 ms`.
> 3. **New Top-Ranked Proposal `R-0` for `arith` (Post-Wave-14):** Emit **direct JVM bytecode** (unboxed `long`/limb locals, zero `execCountedQuads` switch interpreter, lazy/view-only `initCountedReg` without copying 64-limb invariant moduli unless mutated, and full-laziness hoisting of `seed`-invariant subexpressions like `2^bits - 159`) to close the remaining `runCountedIntegerLoop` interpreter tax from `~2–3x` down to **`~1.0–1.3x`**.

1. **`arith` (6.66x pre-`W34AP`): STG heap-allocation + per-call modulus rebuild pre-`W34AP`, and `execCountedQuads` quad-interpreter + 64-limb `initCountedReg` copy post-`W34AP`/`W34AR` (plus `BIGINTEGER_QUOTREM_CROSSOVER = 32` for genuine wide `an >= bn` workloads).**
   (Note: an initial pass hypothesized 65÷64 `BigInteger` reductions per round; direct magnitude bounds prove `acc + x*y <= 5` limbs `< 64` limbs in `arithKernel`, while `bn >= 32 && an0 >= bn` at `BigNatOps.java:90,4579` remains a real bottleneck on full-width `modPow`/crypto workloads.)
2. **`show` (8.48x Temurin, 19.36x Graal): engine + per-character tax.**
   The 65-limb magnitude renders on the pure-limb `decimalBytesBase` path
   (no `BigInteger` below 256 limbs), but pre-`W34AP` the result materialized
   as ~1234 `(:)` cons cells + boxed `C#` chars re-forced by `foldl'`.
   Post-`W34AP`, affine consumers fuse to one `foldByteArrayLinear` call
   (§2.4); non-affine consumers still pay per-byte `C#` + closure apply.
3. **`integer-divmod` (2.39x): dispatch + allocation per pair, zero `BigInteger`.**
   At `bits=256` (≤4 limbs) every op already runs on pure-limb scalar/Knuth
   kernels (`quotRemKnuth44`, `divSameLenCon`). The gap is ~547 ns per
   division-op of unwrap/validity/`effLen` dispatch, `Con`/`ByteArray` packing,
   `ThreadLocal` cache bookkeeping and allocation charging — not arithmetic.
4. **`sentinel-t22671` (cold-only): the RTS *refuses* and falls back to STG.**
   `2^(2^20)` is 16,385 limbs (~128 KiB), far above the default
   `SHOW_MAX_BYTES = 2048`, so `integerToString`/`cshowsPrec2` return `false`
   and the ~315,653-digit rendering runs as ~16,600 lazy
   `bigNatQuotRemWord#` iterations in STG. Warm stays `null` (timeout).

The ranked proposals in §6 are all benchmark-agnostic: zero-copy limb
arithmetic, small-integer fast paths, reciprocal-based division, and generic
decimal/`[Char]` fusion. Nothing keys on `4096`, `2^bits`, `10^18` literals at
call sites, or any benchmark shape.

## 1. Exact progression: Wave 37 → `07d4ebf8a` → Wave 14 (`wt-w34b-jd`)

### 1.1 What `07d4ebf8a` added over the post-Wave-37 snapshot [F]

Two perf commits sit between the latest snapshot (`23258282e`) and HEAD,
so **no `perf-history.json` snapshot in either worktree measures them**.
Their mechanisms are verified present in code; their ratios are not.

**`7567f54a0` (`WO-W34AP`): `foldByteArrayLinear#` + boxed-limit counted loop.**

- `Primops.java:2065-2078`: `foldByteArrayLinear#` (`ByteArray#`, four
  `Int#` coefficients → one `Int#` affine byte-fold) registered in
  `INTERNAL_SPECS`. `07d4ebf8a` itself only changes the map type
  (`LinkedHashMap` → `HashMap`, `Primops.java:276`).
- `ShowBytesFamily.java:16-47`: emitter forwards the five slots to
  `BigNatOps.foldByteArrayLinear` (`MT_FOLD_LINEAR`).
- `BigNatOps.java:11736-11753`: the RTS box. General affine left fold
  (`acc = acc*accMul + byteMul*byte + addConst`, wrapping 64-bit = GHC
  `Int#` semantics bit-for-bit). The `accMul == 1` leg reassociates to
  `acc0 + byteMul*byteSum + addConst*len` — one loop-carried dependency, so
  C2/Graal auto-vectorize it; the general leg (e.g. Horner `accMul == 10`)
  folds in order.
- `opt/StreamFoldFusionPass.java:3527-3528,4189-4347`: affine consumer
  matching (`AffineFold(accMul, byteMul, addConst)`) rewrites affine
  `foldl'`-over-show consumers to a single RTS call instead of a floated
  per-module loop. `showKernel`'s digit sum
  (`\acc c -> acc + (ord c - ord '0')`) is exactly affine with
  `accMul = 1, byteMul = 1, addConst = -48`.
- `JvmDirectWorkerLowering.java` (`CountedIntegerLoopPlan`): peels one strict
  single-arm `I#` unbox of loop-invariant boxed trip counts (the `arithKernel`
  rounds leg). Cited from commit stat/message; exact lines not re-read here.
- `AotWarmupMain.java`: Tier-4 C2 profile training for the new path
  (extended to 5500 iterations by `W34AR`, §1.2).

**`ba699d01b` (`WO-W34AO`): `Knuth44` + related fast paths.**

- `BigNatFastArithShow.java:204-260`: `quotRemTruncSmall` (1–4-limb unsigned
  divider on `conLimb` scalars: 1-limb-divisor top-down `quot128` leg, else
  normalized base-2⁶⁴ Knuth D `quotRemKnuth44` with zero scratch `long[]`)
  plus the flooring counterpart `quotRemFloorSmall`. Only exact-size trimmed
  quotient/remainder backings are allocated.
- `deriveFloorFromTrunc` trunc→floor derivation without re-division.

### 1.2 What in-flight Wave 14 (`WO-W34AR`, `wt-w34b-jd` uncommitted diff) changes [F]

Verified read-only from `git diff HEAD` in `wt-w34b-jd` (4 files, +420/−62:
`Primops.java`, `AotWarmupMain.java`, `BigNatFastArithShow.java`,
`BigNatOps.java`; new test `Wave34ARBignumJitAndDivModCheck.java`).
Crossover constants are **untouched** (no hunk near `BigNatOps.java:79-92`),
so §3 stands in Wave 14 too.

- **JEP 515 `i2c` adapter elimination in `writeQuarters`.**
  Pre-`W34AR` (`BigNatOps.java:11651-11660` context) each of the 16 steps ×
  `nq` quarters ran 16 per-limb `divQuot1e19` calls (~1024 calls/iter for a
  4-quarter block). `W34AR` adds per-quarter live tops (quarters decay to
  zero from the top) and one inlined Barrett slice division
  (`BigNatFastArithShow.divSlice1e19`) per quarter per step — ≤64 compiled
  slice calls per `showKernel`, zero per-limb cross-method calls.
  `divSlice1e19` mirrors `DEC_CHUNK`/`RECIP_1E19` locally so no call crosses
  into `BigNatOps` (zero `i2c` transitions per limb); the `rem == 0` fast leg
  skips both hardware divisions on already-decayed limbs; the
  `P1HI_GUARD` miss leg falls back to `quot128`.
- **`stepCountedRound` outlining.** `execCountedRounds` delegates each round
  (exit test + body quads + fault fold) to a compact `stepCountedRound` so the
  method compiles to Tier-4 C2 early and all 8 operations per round execute
  inside compiled code (32 interpreter transitions per `arithKernel` instead
  of 256+). Stated C2 budget in the diff comment: `< 220B`.
- **C2-safe `IS(0/±1) × wide` `integerMul`** (`mulSmallWideOrNull` +
  `tryMulLimbsCon` hook at `BigNatOps.java:8230` hunk): `×0` answers `IS(0)`,
  `×1` reuses wide with zero allocation, `×(−1)` negates reusing the immutable
  `ByteArray` magnitude with zero byte copy, with canonicalization edges
  (`-1 × IP(2^63) == IS(Long.MIN_VALUE)`, `W1`/`MIN_VALUE` handling).
- **`divSameLenCon` quotient-1 subtraction** (`subSameLenQuot1` +
  `divSameLenFast`/`divSameLenFloor` outlining): O(1) top-limb gate proves
  `|a| < 2|b|` (the same-bit-width `k` distribution that dominates
  `integer-divmod`: quotient ∈ {−2..1} on >95% of pairs), then one linear
  borrow loop computes `r = |a| − |b|` and confirms `q == 1` exactly —
  zero Knuth division on a hit, with a conservative miss back to Knuth.
- **`deriveFloorFromTrunc` outlining** (`incMagByOne`/`subMagsInto` cold
  out-of-line) to keep the hot entry under C2's inline budget; same for the
  `truncKnuthCon` wide tail (`truncKnuthWide`).
- **Warmup 3000 → 5500 iterations** (past the 5000 Tier-4 threshold, per the
  diff comment) covering `divSlice1e19`, `write19`, `foldByteArrayLinear`.

### 1.3 Claims that do NOT verify — corrections to the work-order premise [F/U]

1. **The `6.361x` show / `0.024 ms` sentinel figures are unattested [U].**
   Both worktrees' `perf-history.json` end at `2026-11-24-post-wave37-darwin4`
   (49 snapshots); neither contains a post-`W34AP` run, and neither commit
   message (`7567f54a0`, `07d4ebf8a`) records numbers. The only `6.36x`
   ratios in history belong to unrelated benchmarks (`thread-ring`,
   `atomic-primops-cas`, older waves). The `6.361x` figure is arithmetically
   self-consistent (`(8.483−6.361)/8.483 = −25.0%`, ≈ `139 µs` vs `22 µs`
   native) and its *magnitude* is plausible for removing ~3700 cons/box/apply
   events from the fused path (§3.2) — but plausibility is not measurement.
   Treat `8.483x → 6.361x` and the sentinel `1077 ms → 0.024 ms` as
   work-order assertions pending a fresh snapshot, not verified facts.
2. **The sentinel `0.024 ms` cannot be a full render [H].**
   315,653 digits in 24 µs is 0.076 ns/digit — physically impossible for a
   byte-at-a-time engine. If measured at all, it can only be the
   `SHOW_MAX_BYTES` refusal fast path (`false` return, no render), not a
   rendering. Any honest sentinel milestone must state which leg was timed.
3. **`StreamFoldFusionPass` path.** The work order cites
   `StreamFoldFusionPass.java`; the file lives at
   `jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java` [F].
   The pre-`W34AP` per-byte `C#` + ordinary-apply fused loop the draft
   describes is `FoldShowLowering.java:36-110`, which still exists; `W34AP`
   adds the *second*, single-call affine path in `StreamFoldFusionPass`.
4. **Base conversion is already reciprocal-based, not `udiv`-bound [F].**
   The work order's Gap-B framing ("repeated `Long.divideUnsigned` … 10–12
   cycle AArch64 `udiv` latency") misdescribes the serial engine:
   `divQuot1e19` (`BigNatOps.java:11258-11267`) is a Barrett step built on
   two `Math.unsignedMultiplyHigh` + fixups with `RECIP_1E19 =
   ceil(2^127/10^19)` (`BigNatOps.java:11240`); hardware `divideUnsigned`
   appears only on the `hi == 0` single-limb leg and the slice `rem == 0`
   fast leg. The real serial cost is the **loop-carried `rem` dependency**
   across limbs (unpipelinable), not `udiv` latency. §5 re-derives the budgets.
5. **Divide-and-conquer conversion already exists [F].**
   `decimalBytesDC` with the `POW_1E19_{16,32,64}` power cache
   (`BigNatOps.java:172-173,11451+`) handles the wide leg; the 65-limb shape
   sits on the serial leg by threshold gating, not for lack of a DC engine.

## 2. Benchmark kernels (ground truth)

Sources: `benchmarks/suite/tier2/bignum-arith-show/Main.hs`,
`benchmarks/suite/tier2/integer-divmod/Main.hs`.

### 2.1 `arith`: 32 rounds of small-times-small, one big reduction each

`modulus = 2^4096 − 159` (64 limbs); per round `x`, `y` are ~1–2-limb
`IS`-overflowed values, `x*y` is ≤4 limbs (pure-limb `mul44`), and
`(acc + x*y) mod modulus` is a **65-limb ÷ 64-limb** reduction —
`bn = 64 >= BIGINTEGER_QUOTREM_CROSSOVER (32)`, so one full `BigInteger`
round-trip per round, 32 per call [F, §3.1 for the census].

### 2.2 `show`: render `2^4096 + seed` (1234 digits), fold the digits

`2^4096` is bit 4096 = 65 limbs; `2^4096 < 10^1234`, hence 1234 digits =
65 base-`10^19` chunks. Post-`W34AP` the `foldl'` digit-sum consumer is
affine and rewrites to one `foldByteArrayLinear` call (§1.1); non-affine
consumers stay on the `FoldShowLowering` per-byte loop or the slow
cons-cell path.

### 2.3 `integer-divmod`: 2000 signed pairs, `quotRem` + `divMod` each

Operands are ≤4 limbs; every op runs on pure-limb scalar/Knuth kernels with
the `LAST_QUOTREM` one-entry cache deriving `divMod` from `quotRem`. 4000
division-ops in `3.76 ms` = ~940 ns per pair-op vs ~395 ns native [F].

### 2.4 `sentinel-t22671`: refusal boundary, not arithmetic

`SHOW_MAX_BYTES = 2048` (`BigNatOps.java:139`) vs 131,068 payload bytes →
RTS returns `false` → ~16,600 STG `bigNatQuotRemWord#` iterations over a
shrinking 16k-limb dividend. Warm `null` = never reaches steady state
in-window [F].

## 3. Execution paths and cost quantification on `07d4ebf8a`

### 3.1 `arith`: `62.3 µs` total vs `9.3 µs` native (gap `53 µs`)

| Component | Size | Status | Estimate |
|---|---|---|---|
| 32 × `BigInteger.divideAndRemainder` (65÷64 limbs, Burnikel-Ziegler) | 520 B mags | [F] path, [H] time | ~0.5–1.0 µs each → 16–32 µs |
| 32 × fresh `toBigInteger` (dividend) + 2 × `fromBigInteger` | ~6 objects + ~1.5 KiB/round | [F] allocations | ~10–15 µs + GC pressure |
| Modulus conversion | 64 limbs, same carrier | [F] 1 miss + 31 ConvCache hits | ≈ 0 after round 1 |
| Haskell loop overhead (`$wgo`/`$wlimb` dispatch, `IntegerFastOps` unwrap, `boxIS`/`pack`, charges, fuel) | 32 rounds × ~8 Integer ops | [F] path, [H] time | ~10–20 µs |
| `x`, `y` reductions, `x*y`, add | ≤4 limbs, pure limbs | [F] cheap | < 5 µs |

Per-round: `~1.9 µs` ours vs `~290 ns` GMP (native total `9.349 ms`… i.e.
`9.349 µs` per call / 32 rounds **[F]**; the division-vs-overhead split
within a round is **[H]**).

Endianness tax [F]: `ByteArray` is little-endian `long[]`; `BigInteger` is
big-endian `int[]`. Crossings ≥32 limbs ride the `BE_LONG_VH` VarHandle view
(`BigNatOps.java:159`); below 32 limbs they use shift-and-mask chains.

### 3.2 `show`: `186 µs` total vs `21.9 µs` native (gap `164 µs`)

| Component | Size | Status | Estimate |
|---|---|---|---|
| `decimalBytesBase` serial: ~33 two-chunk passes + tail, top-down Barrett `divQuot1e19` chain over 65→1 limbs (~2100 limb steps, each ~2 `umulh` + mult + fixups, serial `rem` chain) | 65 limbs | [F] path, [H] time | ~30–60 µs |
| `prependDigitsFromAscii`: 1234 `Con.R2` cells + `digitCache` `boxChar` + batched charge | 1234 cells | [F] allocations | ~40–70 µs + GC |
| `foldl'` forcing: 1234 scrutinies + `C#` unbox + closure apply/char | 1234 applies | [F] path, [H] time | ~30–60 µs |

Post-`W34AP` affine shapes delete rows 2–3 entirely (one `foldByteArrayLinear`
call over the boxed bytes; `integerToStringBytesBoxed`
(`BigNatOps.java:11715`) still pays the engine
in row 1 plus one 1234-byte box) **[F]** (mechanism) — the ~`47 µs` implied by
the unattested `6.361x` figure (§1.3) is consistent with rows 2–3 shrinking to
~zero while row 1 stands, which is why that figure is *plausible but
unverified* **[U/H]**.

### 3.3 `integer-divmod`: `3.76 ms` total vs `1.58 ms` native (gap `2.19 ms`)

4000 division-ops, all pure-limb: gap ≈ **547 ns per op** [F arithmetic].
Census per op [F]: 2× `unwrapEvaluatedCon` + `unwrapValid`, validity +
2–3 `effLen`/`effLimbs` scans, 1–2 limb kernels, 2× `pack`, 2×
`chargeCon`/`chargeAfterSuccess`, 1× `ThreadLocal.get` + cache store/probe,
fiber register traffic. No conversion tax, no algorithmic gap.

### 3.4 Why GraalVM 25 degrades on `show` (19.36x vs 8.48x) — all [H]

No Graal compilation/JFR data exists in either worktree; ordered by
discriminating power of the stated experiment:

- **H-show-G1: `Con.R2` spine defeats Graal PEA where C2 salvages it.**
  JFR `jdk.ObjectAllocationInNewTLAB` (`Con.R2`, `byte[]`) on both VMs.
- **H-show-G2: fused-loop apply overhead** (if the fused shape keeps a
  per-byte `f` application through the ordinary protocol, Graal may hold an
  indirect call where C2 inlines). `-Dgraal.PrintInlining` on the fused `go`.
- **H-show-G3: `Long.divideUnsigned` lowering** (`hi == 0` tiny leg,
  `quot128`/`rem128` word scans, slice `rem == 0` leg). JMH `divQuot1e19`
  micro-loop on both VMs. Note the serial Barrett chain itself is
  `umulh`-based, so a Graal gap here would implicate Graal's `umulh`/chain
  scheduling, not `udiv` lowering.
- **H-show-G4 (excluded for `show`, kept for `arith`): `BE_LONG_VH`.**
  The 65-limb show path never crosses the ≥32-limb conversion boundary with
  VarHandle traffic shaped as bottleneck; the conversion boundary *is* on the
  `arith` path (§3.1), where R-1 explicitly avoids per-limb VarHandle.

Cross-backend hygiene [F]: each column carries its own native baseline
(GraalVM native `0.014 ms` vs Temurin-native `0.022 ms` for `show`), so only
same-column ratios compare. CLR's 0.78x means CoreCLR is close to *its*
baseline on that host, not that it beats GMP.

## 4. Residual Gap A — `arith` (65-limb mod 64-limb & medium-width `BigNat`)

**Answer to the work-order question [F]: yes, 65÷64 still crosses to
`BigInteger` on *both* `07d4ebf8a` and in Wave 14.**
`BIGINTEGER_QUOTREM_CROSSOVER = 32` (`BigNatOps.java:90`) is untouched by the
`wt-w34b-jd` diff (no hunk near lines 79–92; hunk list §1.2). The
`bigNatQuotRem` gate at `BigNatOps.java:4579`
(`bn >= 32 && an0 >= bn`) fires for `bn = 64`; sibling gates at
`4426`/`4495` cover `quot`/`rem`; `QUOTREM_LIMB_CAP = 256` (`:59`) bounds the
pure-limb `quotRemMag` leg at `:4435/:4504/:4590`. There is no pure-Java
Knuth path for any 65÷64 shape today — only `BigInteger` (round-trip with
big-endian `byte[]` copy/reversal per crossing) or, above the cap, refusal.

GMP's `mpn_tdiv_qr` does these 32 reductions inside the measured `9.349 µs`
native total (~290 ns/round amortized **[H]** for the split). The structural
defects vs GMP are: (1) endian-reversal copies on every crossing, (2) JDK
Burnikel-Ziegler setup amortized over a single 65÷64 reduction (its worst
shape: setup-to-work ratio maximal just above the crossover), (3) 3
`BigInteger`+`byte[]`+`ByteArray` allocation clusters per round that pure
`long[]` code would never emit.

Design envelope for the fix (proposal R-1, §6): in-place/scratch-slab Knuth D
directly on `limbsDirect` `long[]` (already little-endian — **no
`LONG_LE` VarHandle view**: a view over `byte[]` would add indirection on top
of the `long[]` the loop already holds; VarHandle stays where it pays, at the
`byte[] ↔ BigInteger` boundary `BE_LONG_VH`), normalized-divisor prefix
caching / invariant-divisor `v1` reciprocal via the house Barrett idiom
(`RECIP_1E19` precedent), and fiber-local scratch so intermediate `q`/`r`
never allocate.

## 5. Residual Gap B — `show` (post-fusion engine + Graal cliff)

Step-by-step for the 65-limb (`1,234`-digit) render **[F]** (mechanism):

1. **Base conversion.** `decimalBytesFromMag` → `decimalBytesBase`
   (`eff = 65 < 256 = BIGINTEGER_SHOW_CROSSOVER`, `BigNatOps.java:11620`):
   serial two-chunks-per-pass loop (`divPass2Chunks`, `:11296`) of top-down
   Barrett `divQuot1e19` steps (`BigNatOps.java:11296,11374`) over the shrinking array (~65+64+… ≈ 2145 limb
   steps, each 2 `umulh` + `q*d` mult + compare/fixup with a loop-carried
   `rem`). `O(n²)` limb steps; no `Long.divideUnsigned` on the hot chain
   (correction §1.3.4). Pre-`W34AR` the quarter-blocked leg additionally paid
   ~1024 per-limb cross-method calls per render through the JEP 515 `i2c`
   adapter; `W34AR` compiles this to ≤64 inlined `divSlice1e19` calls **[F]**.
2. **Consumer fold.** Affine shapes (digit sum, length): one
   `foldByteArrayLinear` call, zero per-byte boxes/applies **[F]**. Anything
   the affine matcher declines (nonlinear scaling, data-case on the char,
   producer not resolving through `showProducerArg`'s one-`let`/nil-tail
   window): still one `C#` box + one ordinary apply per byte (1234×), or the
   full 1234-cell cons path **[F]** (`FoldShowLowering.java:56-74` states the
   per-byte costs explicitly).
3. **Graal 19.36x cliff.** Post-`W34AP`/`W34AR` the fused affine path has no
   spine and no per-byte apply, so a *fresh* Graal run discriminates cleanly
   **[H]**: cliff gone → it was spine/apply (H-show-G1/G2), confirmed
   post-hoc; cliff remains → it is inside the `decimalBytesBase` engine
   itself (Barrett-chain scheduling, `writeQuarters` tops loop, or
   `readInt8`-boxed-bytes loop in `foldByteArrayLinear`), i.e. H-show-G3
   territory. That bisection is the highest-value single measurement left.

## 6. Residual Gap C — `integer-divmod` (2.39x Temurin, 4.37x CoreCLR)

Even with `Knuth44` + `divSameLenCon` + `W34AR` quotient-1, 4000 pure-limb
ops cost ~2.19 ms over native (~547 ns/op) **[F]** arithmetic. The layers
(`integerQuotRem` → `fastModReturnA`/`isSmallWord` → `truncShortCon` →
`truncKnuthCon` → `quotRemSmall`/`divSameLenCon`/`quotRemMag`) re-derive
unwrap, validity, and `effLen` up to 4× per pair **[F]**; `noteQuotRemPair`
costs a `ThreadLocal.get()` + 4 stores per op **[F]**; every result packs a
fresh `ByteArray`+`Con` and charges twice **[F]**. Unboxed multi-return exists
only as `UnboxedRet.RetRR` inside `deriveFloorFromTrunc` — the pair op still
returns heap `Con`s through fiber registers **[F]**.

## 7. Ranked generic Wave 15+ proposals (100% language-wide, zero benchmark shaping)

Ranking by (expected gap closed × generality ÷ risk). Every proposal
quantifies over program shapes (limb counts, strictness, representation),
never over values or call sites. Sketches cite the house idiom they extend.

### R-1. Reciprocal (`unsignedMultiplyHigh`) limb division on `limbsDirect` + fiber scratch (closes Gap A)

Raise the pure-limb quotrem ceiling from 32 toward ~256 limbs (measured,
R-5's JMH sweep re-pins it) with in-place Knuth D over `limbsDirect(a/b)`
views, divisor-prefix/`v1`-reciprocal caching for loop-invariant divisors,
and a fiber-local `long[]` ring sized by the named structural capacity
(`QUOTREM_LIMB_CAP` limbs — never by a benchmark magnitude):

```java
// sketch: zero-copy Knuth D, no BigInteger, no endian reversal.
static boolean bigNatQuotRemLimbs(Fiber f, long[] a, int an, long[] b, int bn,
    long[] q, long[] r, long[] recip /* fiber scratch, v1 cache */) {
  // normalize by shift (register), Barrett/qhat via unsignedMultiplyHigh
  // (divQuot1e19 idiom, BigNatOps.java:11258), subtractive correction loop
  // in place; q/r are caller scratch, packed once by the caller.
  ...
}
```

Generality: Knuth D is the textbook engine for exactly this size range (GMP
uses `mpn_tdiv_qr` here); it speeds every medium-width division in every
program (`modPow` inner loops, `divMod`, GCD-adjacent code). Risk control:
allocating `quotRemMag` stays as the general fallback above the re-pinned
crossover; differential `integer-divmod` oracle + `[8..256]`-limb JMH sweep
gates the pin. Expected: removes ~32 conversion round-trips → `arith`
6.66x → ~2–3x (remainder is Haskell loop overhead, R-4's target).

### R-2. Unboxed accumulator/element worker specialization for linear folds (closes Gap B residue)

Generalize the `W34AP` affine single-call win along the worker/wrapper axis:
whenever a `foldByteArrayLinear#`-eligible consumer's step *and* seed are
provably unboxable to `(long acc, int byte) -> long` (affine today; any
`$jvmDirect`-compilable step tomorrow), compile the whole fold to one
`JvmDirect` worker loop over the boxed bytes with **zero `C#`/`I#` traffic on
either side** — the box currently still allocated
(`BigNatOps.java:11715`) is consumed once, in-loop, never per element.
Non-eligible steps keep today's fail-closed legs unchanged. This is ordinary
representation specialization (same class as `JvmDirectWorkerLowering`),
parameterized by step shape, and it simultaneously covers `ByteString`/`Text`
folds over any producer that lowers to bytes. Expected: deletes the residual
per-byte row for every strict byte consumer, not just affine ones.

### R-3. Sub-quadratic conversion threshold re-tune + Graal-friendly outlining (closes Gap B engine)

The `10^(19·2^k)` power cache + `decimalBytesDC` already exist
(`POW_1E19_{16,32,64}`, `BigNatOps.java:172-173,11451`); the work is (1)
re-pin the serial↔DC threshold by measurement after `W34AR` (the 65-limb
shape's leg choice was tuned for a slower serial engine — JMH sweep
`decimalBytesBase` 8/65/256 limbs × VMs × arch), and (2) apply the proven
`W34AR` outlining discipline (hot entries under C2's inline budget, cold legs
out-of-line, zero cross-module calls per limb) to whichever leg keeps the
65-limb shape, on both C2 and Graal CE 25. No new algorithm, no semantic
surface; threshold + outlining only.

### R-4. Unboxed `IS` / unboxed-tuple returns + fiber-resident caches (closes Gap C)

- Single-entry `evalPairWide`: one unwrap + one validity + one `effLen` per
  side, dispatch once to small/short/Knuth legs parameterized by
  `NEED_Q/NEED_R` (the `truncShortCon`/`floorShortCon`/`truncKnuthCon` split
  already threads `need` — hoist the shared prologue above it).
- Keep `pack` combined: `quotRemSmall`/`divSameLenCon` already return both
  halves; extend the no-re-division invariant upward (R-1's engine returns
  both into caller scratch; the `IS` fast path re-derives `divMod` from
  `IS` quotRem in nanoseconds — skip `noteQuotRemPair` stores for `IS`
  results since the cache only pays for wide shapes).
- Replace the `LAST_QUOTREM`/`ConvCache` `ThreadLocal.get()` per op with a
  fiber-resident slot (same identity/content validation, zero
  `ThreadLocal` traffic — `INV-HEAP-002`-clean, invisible to semantics).
- Long term: thread the existing `UnboxedRet.RetRR` convention outward so a
  `(# Integer, Integer #)` pair crosses functions in registers, packing heap
  `Con`s only at genuine escape points.

Expected: ~547 ns/op → ~200 ns/op, i.e. `divmod` 2.39x → ~1.3–1.5x, and the
same compression speeds every small-`Integer` program (the `IS` fast path is
the most executed `Integer` code in any workload).

### R-5. Scratch discipline for limb kernels (multiplies R-1/R-4)

`quotRemMag`, `decimalBytesBase`, Stein GCD working copies, and
`deriveFloorFromTrunc` all allocate per call. A bounded per-fiber `long[]`
ring (exact-size discipline, allocating path as general fallback) removes the
per-op churn for the 90% of calls under a small limb cap. Purely an
allocation optimization; zero semantic surface. Size for the named structural
capacity, never for a benchmark's magnitude.

## 8. What is deliberately NOT proposed

- No call-site or literal specialization (`4096`, `2^bits`, `10^18`,
  `1000000000000000000##` as a pattern), no benchmark-module detection, no
  `show`-of-power-of-two shortcut. All proposals quantify over program shapes
  (limb counts, strictness, representation), never over values.
- No `SHOW_MAX_BYTES` bump as a "fix": raising the refusal cap without
  chunked rendering (§7/R-3-adjacent lazy-prefix work, still open) would turn
  the sentinel's lazy prefix consumers from slow into OOM-prone. The cap stays
  until chunked rendering lands.
- No weakening of oracles, thresholds, or compatibility classifications
  (`INV-TEST-001/003`); no change to the pinned GHC frontend contract
  (`INV-COMP-001/002`); no Python in the shipped path (`INV-COMP-006`);
  no VarHandle-per-limb traffic on hot loops (R-1 uses plain `long[]`
  indexing, which C2/Graal already vectorize).

## Appendix A. Source index (all paths relative to worktree root, lines on `07d4ebf8a`)

- Benchmarks: `benchmarks/suite/tier2/bignum-arith-show/Main.hs`,
  `benchmarks/suite/tier2/integer-divmod/Main.hs`.
- Perf: `docs/reports/perf-history.json`, snapshot
  `2026-11-24-post-wave37-darwin4` (latest in both worktrees; predates W34AP).
- RTS: `jvm/rts/src/ghcjvm/rts/BigNatOps.java` — crossovers `:45-140`
  (`MUL :79`, `QUOTREM :90`, `SHOW :109-140`), `BE_LONG_VH :159`,
  conversions `:1526-1643`, add/sub `:2310-2456`, mul/sqr `:2494-2624`,
  `divSameLenCon :8451`, `truncKnuthCon :8482`, `integerQuotRem :9297`,
  `integerDivMod :9359`, `deriveDivModFromQuotRem :9244`,
  `noteQuotRemPair :9217`, Barrett `RECIP_1E19 :11240` /
  `divQuot1e19 :11258` / `divPass2Chunks :11296` / `decimalBytesBase :11374` /
  `decimalBytesDC :11451` / `decimalBytesFromMag :11620` /
  `integerToStringBytesBoxed :11715` / `integerShowLength :11676` /
  `foldShowBytes :11692` / `foldByteArrayLinear :11736` /
  `integerToString :11764-11775` / `cshowsPrec2 :11818-11829`,
  `writeQuarters :11551` (+ tops/slice rewire in `wt-w34b-jd` diff hunk
  `@@ -11557,14 +11654,13 @@`), counted loop `:364` /
  `stepCountedRound` (new, `wt-w34b-jd` hunk `@@ -394,6 +394,29 @@`).
- `IntegerFastOps`: `jvm/rts/src/ghcjvm/rts/IntegerFastOps.java` —
  dispatch `:151`, small leg `:171`, pair cache interplay `:324-338`.
- `BigNatFastArithShow`: `jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java` —
  `quotRemTruncSmall` region `:204-260`, `quotRemKnuth44 :421`,
  `deriveFloorFromTrunc :132-202` (+ `wt-w34b-jd` additions: `divSlice1e19`,
  `mulSmallWideOrNull`, `subSameLenQuot1`, `incMagByOne`/`subMagsInto`
  outlining).
- `ByteArray`: `jvm/rts/src/ghcjvm/rts/ByteArray.java:515`
  (`wordsIfUnpinned`), shape invariants `:58-140`.
- Compiler: `Primops.java:276-302` (spec maps), `:2065-2078` (W34AP spec);
  `ShowBytesFamily.java:16-47`; `opt/StreamFoldFusionPass.java:3527-3528`
  (affine rewrite), `:4189-4347` (affine matcher);
  `FoldShowLowering.java:36-110` (per-byte loop, still present);
  `BigNatIntrinsic.java:366-369` (show externals), `:1563-1574`
  (bytes-box producer recognition), `:1672` (`showProducerArg`);
  `ShowBytesFamily.java:16-47`; `JvmDirectWorkerLowering.java`
  (counted-loop `I#` peel, via `7567f54a0` stat).
- JSTG (read-only boot archive): `GHC.Internal.Show.jstg.json`
  (`$fShowInteger_integerToString'`, `$wjblock'`, `10^19` literal),
  `GHC.Internal.Bignum.Integer.jstg.json` (5× `bigNatQuotRemWord#`).
- Wave 14 (read-only): `wt-w34b-jd` uncommitted diff, 4 files + new test
  `jvm/rts/test/ghcjvm/rts/Wave34ARBignumJitAndDivModCheck.java`.

## Appendix B. Open measurements (to confirm the [H]/[U] items)

1. Fresh Temurin/Graal snapshot of the three cells + sentinel on `07d4ebf8a`
   (decides the `6.361x`/`0.024 ms` [U] items; sentinel driver must state
   which leg — render vs refusal — is timed).
2. `FoldShowLowering.drainStats().fusedLoops()` + affine-rewrite counter on
   both benchmark builds (decides which fusion leg fires per consumer).
3. JFR allocation profile (`Con.R2`, `byte[]`, `BigInteger`, `int[]`) for
   `arith`/`show` on Temurin vs Graal (decides §3 splits and H-show-G1).
4. JMH sweep: `divQuot1e19` chain, `quotRemMag` vs `BigInteger` 8→256 limbs,
   `decimalBytesBase` 8/65/256 limbs, both VMs (re-pins R-1/R-3/R-5).
5. `-Dgraal.PrintInlining` on the fused show path vs C2 (decides H-show-G2);
   post-`W34AR` Graal warm `show` ratio alone bisects engine-vs-consumer
   (§5.3).
6. Sentinel with an explicit-cap driver (`integerShowLength`, `MAX_VALUE`) to
   separate refusal cost from engine cost before building chunked rendering.
