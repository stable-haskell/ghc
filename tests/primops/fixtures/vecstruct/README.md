# SPDX-License-Identifier: Apache-2.0
# VecStruct fixtures (Goal 0024 SIMD-S1 STRUCT slice, 150 primops)

## Files

- `VecStructModel.hs`: hand scalar model of the 5 struct templates over
  the 30 `ALL_VECTOR_TYPES` (pure Haskell, no SIMD primops). Integer and
  word lanes are `Integer` with explicit truncation (low `elemBits`
  kept, then sign/zero-extended); float lanes are `Float` widened
  exactly to `Double`. Exports the 30 kind-indexed observers
  (`obsModel`/`obsModelF`) plus the combined `entryModel`.
- `VecStructSlice.hs`: real-primop observers mirroring the model
  observer-for-observer (30 chained observers, 150 primop sites, plus
  the combined febuild `entry`). Deterministically expanded from the
  pinned `ALL_VECTOR_TYPES` list (kept as a committed file; re-expand
  from the 30 tuples on any pin change). Indices are compile-time
  literals, as native GHC and the coordinator admission require.
- `VecStructNativeMain.hs`: `module Main` printing the 30 slice
  observer rows plus the entry row for inputs 0-7 (248 lines).
  Compilable by the pinned GHC (see platform notes).
- `VecStructModelMain.hs`: `module Main` printing the same rows from
  the hand model (pure Haskell; runs anywhere).
- This README.

## Observer chain (model and slice agree exactly)

For input `n`, lane-value function `s(j) = narrow(n+j)` (ints/words)
or `s(j) = float(n+j)+0.5` (floats):

1. `b = broadcast(s(0))`
2. `i = insert(b, s(1), idx)` with `idx = 3` (`N-1` when `N <= 3`)
3. `p = pack(s(0) .. s(N-1))`
4. `sb/si/sp = sum(unpack(b/i/p))`
5. `h = shuffle(b, p, mask)` with `mask[i] = (2*i+1) mod 2N`
6. `sh = sum(unpack(h))`
7. checksum `sb + 3*si + 5*sp + 7*sh` (`Int#` wrap); `entry` sums the
   30 checksums with `+#`.

Float sums use small exact values only (no NaN/infinities in the
slice; those stay in the JVM lane checks). Lane sums stay far from
conversion range edges, so `float2Int#`/`double2Int#` truncation is
exact and platform-deterministic.

## Differential plan (coordinator heavy runs)

1. `model-vs-native-slice`: `VecStructModelMain` vs
   `VecStructNativeMain` outputs must agree byte-exactly (validates the
   hand model against GHC itself).
2. `slice febuild -O0/-O1`: `VecStructSlice.entry` through ghc-jvm;
   JVM entry checksums must match the native entry row (validates the
   emitters end to end).
3. JVM lane-wise behavior (truncation edges, OOB negatives,
   NaN/-0.0/infinity lanes, 64-wide extremes) is pinned by
   `VecStructCheck` and `VecStructEmitCheck`, not by this corpus.

## Platform notes (pinned rev 2c2ebfa8)

- Native SIMD needs the X86 NCG (SSE2 for the 128-bit rows) or LLVM
  (`-fllvm`) on other architectures and for wide rows
  (`testsuite/tests/simd/should_run/all.T`; `checkVecCompatibility` in
  `compiler/GHC/StgToCmm/Prim.hs`). The 512-bit rows (`Int8X64`,
  `Word8X64`, ...) need AVX512 + LLVM on x86_64 (`T25062_V64`
  precedent); on non-x86_64 they need LLVM codegen for the target.
- The current host is aarch64: the `native-slice` leg needs `-fllvm`
  (or an x86_64 runner). The reg case ships `ghc_extra: []`; the
  coordinator adds the backend flag the oracle toolchain supports.
- The model legs need no SIMD support and run under any backend.
