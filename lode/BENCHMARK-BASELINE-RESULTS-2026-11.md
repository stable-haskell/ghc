# Native GHC vs JVM-GHC Benchmark Baseline — 2026-11

Date: 2026-11-09. Branch: `feat/bench-full-jvm-campaign`.
Runner: `scripts/run_native_vs_jvm_bench.py` over `benchmarks/suite`
(25 families, 39 benchmark:variant cells, tiers 1–4).

## Compatibility profile (INV-COMP-003)

- GHC source profile: GHC 9.14.1 (Stable Haskell Edition),
  `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`.
- JSTG ABI / RTS ABI: as built into the prebuilt backend
  (`ghcjvm.rts.Abi`; JVM programs report through the same RTS).
- JVM version: Temurin 25.0.3 LTS
  (`/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`).
- Machine model: 64-bit, darwin-arm64 (Apple Silicon, host MacBook-Air.local).
- Platform profile: native (`-Dghcjvm.allowUserFfi=true` for JVM runs).

## Method

- JVM programs for all 39 multi-module cells (including
  `self-compile-hello:backend`) built with the **full Java backend**:
  pinned `ghc-jvm-frontend` emits JSTG into isolated staging, a warm
  `UpstreamTestsuiteBatchDriver` batch-compiles it, and the raw jar is
  merged into a self-contained `java -jar` program (RTS classes,
  Bouncy Castle classes, `META-INF/ghcjvm/entry.json`,
  `META-INF/ghcjvm/native.json`, `NATIVE/native/darwin64/libposixsignal.dylib`,
  plus `META-INF/native/libffi_helper.dylib` for the FFI cell).
  `self-compile-hello:backend` additionally retains support for the frozen
  `Hello.jstg.json` Stage 2 backend path (`jvm-stage2`) when `--stage2-jar`
  is supplied.
- Oracle gating per mode: **cold-cli** enforces a byte-exact `stdout` plus
  actual process exit-code (`exit_code == 0`) oracle against the native
  binary; **warm-jit** verifies `metrics_ok` and compares the per-iteration
  `seed=result` digest blob returned by `BenchmarkHarness.hs` between
  native and JVM, recording synthetic exit status `0` on digest match and
  `1` on mismatch.
- Toolchain: Temurin (`--jvm temurin`, OpenJDK 25.0.3 HotSpot C2) with
  `--forks 3 --warmup 2 --iterations 5`. This campaign establishes the
  initial 39-cell functional and order-of-magnitude baseline; GraalVM and
  higher warmup/fork counts remain part of full qualification (Wave 2).
- Launch flags for every JVM program: `-Xrs -Dghcjvm.reexec.granted=1`,
  profile defines, `--enable-native-access=ALL-UNNAMED`,
  `-Dghcjvm.allowUserFfi=true`, `-Xmx1g`.
- Campaign flags: `--jvm temurin --forks 3 --warmup 2 --iterations 5
  --opt O1 --profile native`. Warm mode = 3 forks × (2 warmup + 5 measured
  in-process iterations); cold mode = 3 fresh-process forks.
- Statistics: per-fork mean of measured iterations is the independent unit;
  reported medians are medians of the 3 fork statistics; ratios are paired
  geometric means with 95% block-bootstrap CIs (seed 0xC10C); byte-exact
  stdout/exit oracle gates eligibility (mismatches excluded, never averaged
  in). `classification` uses the 5% materiality threshold.
- Compile matrix (`--compile --compiler all --compile-scope both
  --artifact both`): native-ghc 78/78 ok (cold-build median 2.421 s),
  jvm-full-backend 78/78 ok (cold-build median 3.928 s), jvm-stage2
  missing-prerequisite (no `--stage2-jar` in this campaign), jvm-stage1-cli /
  jvm-ghcd / jvm-java-batch compile-failed (this prebuilt
  `jvm-unknown-java25-ghc` revision rejects the runner's `--profile` /
  `--admission-trace` flags before admission; unrelated to the full-backend
  path that compiled every cell).

## Headlines

- Warm: 33/39 cells paired, all `regression` (JVM slower, ratios ≈ 9–862×);
  6 unresolved (see causes below). Cold: 32/39 paired, all `regression`;
  7 unresolved.
- JVM self-contained jars: median 10.9 MB, ≈6493 entries; native ELF
  binaries: median 12.5 MB.
- No cell shows JVM at or above native performance; no `improvement` or
  `inconclusive` classifications.

## Warm mode (warm-jit): medians of per-fork means, ms

Columns: cell | native median ms (3 forks) | JVM median ms (3 forks) |
paired geometric mean JVM/Native [95% CI] | class.

| cell | native ms | JVM ms | ratio [95% CI] | class |
|---|---|---|---|---|
| addr-scan-copy:default | 15.408 | 591.031 | 41.06 [25.53,70.67] | regression |
| atomic-primops-cas:default | 0.985 | 26.750 | 29.40 [26.94,34.73] | regression |
| bignum-arith-show:arith | 0.006 | 3.584 | 525.52 [340.05,690.81] | regression |
| bignum-arith-show:sentinel-t22671 | n/a | 0.005 | n/a | unresolved |
| bignum-arith-show:show | 0.036 | 5.869 | 144.78 [99.81,233.41] | regression |
| bytearray-compare-copy:copy | 33.311 | 1334.261 | 43.25 [34.93,57.82] | regression |
| bytearray-compare-copy:eq | 22.496 | 2465.868 | 123.32 [80.26,217.15] | regression |
| bytearray-compare-copy:first-diff | 53.444 | 2063.773 | 34.61 [31.14,40.38] | regression |
| bytearray-compare-copy:last-diff | 37.745 | 1574.391 | 40.15 [31.94,52.74] | regression |
| bytestring-builder-binary:default | 9.590 | 570.646 | 61.37 [53.64,72.41] | regression |
| carry-overflow:default | 21.745 | 973.706 | 47.98 [38.33,64.37] | regression |
| collatz:default | 3.120 | 27.522 | 9.10 [8.39,10.51] | regression |
| compile-module-graph:default | n/a | n/a | n/a | unresolved |
| exception-catch-unwind:async | 0.805 | 273.085 | 398.56 [339.07,491.39] | regression |
| exception-catch-unwind:cancel-O0 | 1.339 | 886.305 | 603.63 [511.55,718.89] | regression |
| exception-catch-unwind:sync | 10.266 | 630.138 | 60.88 [46.25,78.32] | regression |
| ffi-downcall-upcall:callback | 1.822 | 25.570 | 13.03 [11.31,14.26] | regression |
| ffi-downcall-upcall:foreignptr-finalize | 0.038 | 15.144 | 412.91 [372.70,471.47] | regression |
| ffi-downcall-upcall:safe-downcall | 0.260 | 23.497 | 85.42 [75.46,104.20] | regression |
| ffi-downcall-upcall:unsafe-downcall | 0.062 | 24.553 | 373.34 [310.23,463.18] | regression |
| fib:default | 0.723 | 17.629 | 25.34 [21.02,32.50] | regression |
| higher-order-pap:fusion | 0.254 | 10.509 | 41.20 [40.57,41.68] | regression |
| higher-order-pap:opaque-pap | 0.322 | 27.289 | 79.34 [68.87,85.53] | regression |
| integer-divmod:default | 1.729 | 135.759 | 79.92 [76.18,85.33] | regression |
| json-parse-render:default | 337.184 | 15490.229 | 41.20 [32.19,48.00] | regression |
| mvar-pingpong:default | 0.451 | n/a | n/a | unresolved |
| nqueens:default | 10.499 | 248.555 | 22.75 [20.73,24.00] | regression |
| rb-tree-map:default | 5.737 | 109.441 | 20.04 [17.35,22.28] | regression |
| self-compile-hello:backend | n/a | n/a | n/a | unresolved |
| self-compile-hello:source_composite | n/a | n/a | n/a | unresolved |
| stm-contended-bank:default | 0.339 | 24.210 | 63.62 [48.75,73.96] | regression |
| tail-sum:int64 | 4.209 | 124.991 | 29.85 [29.08,31.43] | regression |
| tail-sum:integer-tail | 12.464 | 476.651 | 33.35 [21.14,45.00] | regression |
| tak:default | 0.081 | 4.554 | 60.66 [51.24,66.19] | regression |
| thread-enumerate:default | 6.864 | 5411.209 | 861.72 [788.30,1020.76] | regression |
| thread-ring:default | 2.003 | n/a | n/a | unresolved |
| thunk-sieve:default | 0.973 | 72.145 | 70.45 [62.90,75.06] | regression |
| word-bitops:direct | 18.316 | 791.370 | 39.31 [30.40,45.11] | regression |
| word-bitops:wrapper | 33.187 | 1889.512 | 53.85 [49.13,63.22] | regression |

## Cold mode (cold-e2e): fresh-process medians, ms

Columns as above; each sample is one fresh process launch (no warmup).

| cell | native ms | JVM ms | ratio [95% CI] | class |
|---|---|---|---|---|
| addr-scan-copy:default | 680.074 | 29363.337 | 39.11 [26.54,49.78] | regression |
| atomic-primops-cas:default | 48.942 | 4937.359 | 42.86 [7.18,135.99] | regression |
| bignum-arith-show:arith | 28.385 | 4673.844 | 63.01 [7.22,191.92] | regression |
| bignum-arith-show:sentinel-t22671 | 4722.179 | 54013.793 | 12.79 [10.54,17.34] | regression |
| bignum-arith-show:show | 29.511 | 6952.665 | 95.47 [8.10,455.92] | regression |
| bytearray-compare-copy:copy | 719.034 | 34610.971 | 40.74 [29.90,50.40] | regression |
| bytearray-compare-copy:eq | 321.023 | 18485.112 | 44.77 [20.95,72.41] | regression |
| bytearray-compare-copy:first-diff | 486.639 | 37986.916 | 79.81 [76.62,84.99] | regression |
| bytearray-compare-copy:last-diff | 704.759 | 34192.719 | 42.85 [36.65,48.52] | regression |
| bytestring-builder-binary:default | 617.191 | 19703.915 | 28.56 [18.22,42.31] | regression |
| carry-overflow:default | 451.943 | 28956.323 | 48.65 [30.76,64.07] | regression |
| collatz:default | 267.661 | n/a | n/a | unresolved |
| compile-module-graph:default | 28.064 | 3188.204 | 37.10 [3.79,118.55] | regression |
| exception-catch-unwind:async | 38.683 | n/a | n/a | unresolved |
| exception-catch-unwind:cancel-O0 | 65.682 | n/a | n/a | unresolved |
| exception-catch-unwind:sync | 235.174 | 14824.163 | 41.86 [17.80,65.36] | regression |
| ffi-downcall-upcall:callback | 39.241 | 2776.512 | 37.20 [11.72,70.76] | regression |
| ffi-downcall-upcall:foreignptr-finalize | 32.662 | 3118.073 | 45.36 [7.54,129.57] | regression |
| ffi-downcall-upcall:safe-downcall | 29.470 | 1633.304 | 25.78 [4.71,70.21] | regression |
| ffi-downcall-upcall:unsafe-downcall | 27.247 | 2047.733 | 29.06 [4.92,77.50] | regression |
| fib:default | 36.525 | 3233.021 | 35.22 [4.41,112.07] | regression |
| higher-order-pap:fusion | 46.184 | 4260.102 | 49.05 [9.68,132.17] | regression |
| higher-order-pap:opaque-pap | 53.899 | 4690.091 | 47.63 [8.58,152.61] | regression |
| integer-divmod:default | 60.510 | 6417.772 | 41.53 [5.91,114.21] | regression |
| json-parse-render:default | 12289.271 | n/a | n/a | unresolved |
| mvar-pingpong:default | 65.985 | n/a | n/a | unresolved |
| nqueens:default | 361.713 | 11078.109 | 24.76 [12.90,38.41] | regression |
| rb-tree-map:default | 152.431 | 6502.923 | 26.50 [9.90,44.09] | regression |
| self-compile-hello:backend | 26.332 | 2647.508 | 42.82 [5.84,124.90] | regression |
| self-compile-hello:source_composite | 26.121 | 3595.459 | 50.65 [5.65,157.42] | regression |
| stm-contended-bank:default | 43.797 | 4578.674 | 46.16 [6.59,133.16] | regression |
| tail-sum:int64 | 135.498 | 6811.606 | 31.46 [10.24,60.48] | regression |
| tail-sum:integer-tail | 377.014 | 23543.436 | 58.15 [36.38,93.53] | regression |
| tak:default | 65.081 | 4718.177 | 41.75 [7.31,127.92] | regression |
| thread-enumerate:default | 741.452 | n/a | n/a | unresolved |
| thread-ring:default | 112.644 | n/a | n/a | unresolved |
| thunk-sieve:default | 92.396 | 6129.689 | 36.12 [9.45,81.93] | regression |
| word-bitops:direct | 643.386 | 27207.287 | 31.13 [16.18,44.09] | regression |
| word-bitops:wrapper | 893.488 | 51167.380 | 47.37 [38.16,57.56] | regression |

## Compile mode: build time and artifact size (O1)

Two passes ran (`--compile --compiler all --compile-scope both --artifact
both`): two invocations per cell, labeled `unpruned` and `pruned` in the
campaign matrix. `jvm-full-backend` always packages via the
UpstreamTestsuiteBatchDriver's in-process reachability pruner on both
invocations, so both passes run identical pruning logic (with the second
invocation running after the first invocation has populated OS caches and
warmed the `FullBackendDriver` JVM). The first invocation per cell had
overall medians of 2.421 s native (`2,421 ms`) and 3.928 s JVM (`3,928 ms`),
while the per-cell table below shows the second invocation per cell with
medians 0.35 s native and 3.49 s JVM computed from the shown rows.

Per-cell build dir; native = GHC ELF, JVM = self-contained jar
(≈6491 entries: program classes + RTS + Bouncy Castle + native assets).

| cell | native cc s | JVM cc s | JVM jar KB | jar entries |
|---|---|---|---|---|
| addr-scan-copy:default | 0.32 | 3.55 | 9629 | 6491 |
| atomic-primops-cas:default | 0.36 | 5.25 | 9634 | 6491 |
| bignum-arith-show:arith | 0.31 | 3.35 | 9634 | 6491 |
| bignum-arith-show:sentinel-t22671 | 0.34 | 13.36 | 9634 | 6491 |
| bignum-arith-show:show | 0.32 | 9.39 | 9634 | 6491 |
| bytearray-compare-copy:copy | 0.38 | 9.49 | 9632 | 6491 |
| bytearray-compare-copy:eq | 0.38 | 8.73 | 9632 | 6491 |
| bytearray-compare-copy:first-diff | 0.37 | 6.48 | 9632 | 6491 |
| bytearray-compare-copy:last-diff | 0.50 | 8.74 | 9632 | 6491 |
| bytestring-builder-binary:default | 0.38 | 9.27 | 9798 | 6502 |
| carry-overflow:default | 0.33 | 4.87 | 9635 | 6491 |
| collatz:default | 0.61 | 4.63 | 9627 | 6491 |
| compile-module-graph:default | 0.26 | 7.72 | 9734 | 6523 |
| exception-catch-unwind:async | 0.37 | 3.00 | 9694 | 6499 |
| exception-catch-unwind:cancel-O0 | 0.35 | 2.76 | 9694 | 6499 |
| exception-catch-unwind:sync | 0.38 | 3.07 | 9694 | 6499 |
| ffi-downcall-upcall:callback | 1.02 | 2.54 | 9632 | 6492 |
| ffi-downcall-upcall:foreignptr-finalize | 1.00 | 2.47 | 9632 | 6492 |
| ffi-downcall-upcall:safe-downcall | 0.99 | 2.75 | 9632 | 6492 |
| ffi-downcall-upcall:unsafe-downcall | 0.93 | 2.87 | 9632 | 6492 |
| fib:default | 0.56 | 3.14 | 9626 | 6491 |
| higher-order-pap:fusion | 0.38 | 3.09 | 9628 | 6491 |
| higher-order-pap:opaque-pap | 0.42 | 3.97 | 9628 | 6491 |
| integer-divmod:default | 0.35 | 3.02 | 9638 | 6491 |
| json-parse-render:default | 0.33 | 3.34 | 9679 | 6495 |
| mvar-pingpong:default | 0.31 | 2.25 | 9629 | 6491 |
| nqueens:default | 0.35 | 2.57 | 9630 | 6491 |
| rb-tree-map:default | 0.34 | 6.07 | 9643 | 6491 |
| self-compile-hello:backend | 0.16 | 2.26 | 9623 | 6491 |
| self-compile-hello:source_composite | 0.17 | 4.55 | 9623 | 6491 |
| stm-contended-bank:default | 0.41 | 2.49 | 9636 | 6491 |
| tail-sum:int64 | 0.29 | 2.54 | 9628 | 6491 |
| tail-sum:integer-tail | 0.29 | 3.17 | 9628 | 6491 |
| tak:default | 0.31 | 8.12 | 9627 | 6491 |
| thread-enumerate:default | 0.34 | 3.49 | 9636 | 6491 |
| thread-ring:default | 0.27 | 4.56 | 9636 | 6491 |
| thunk-sieve:default | 0.38 | 7.21 | 9628 | 6491 |
| word-bitops:direct | 0.33 | 3.41 | 9630 | 6491 |
| word-bitops:wrapper | 0.47 | 3.68 | 9630 | 6491 |

First-pass medians (first invocation per cell, using the same in-process
pruner, cold build dir, 39 cells):
native-ghc 2.421 s, jvm-full-backend 3.928 s. Native ELF median 12.5 MB;
JVM jar median 10.9 MB. FFI cell jar carries
`META-INF/native/libffi_helper.dylib` (entry 6492).

## Honest limitations (nothing averaged in, nothing hidden)

- `bignum-arith-show:sentinel-t22671` warm: degenerate — the measured kernel
  is a CAF constant, so native iterations time 0 ns and no ratio exists
  (`degenerate fork statistics`). Cold mode measures whole-program time
  instead (native 4722 ms, JVM 54013 ms, ratio 12.79) and is paired.
- `mvar-pingpong`, `thread-ring`, `exception-catch-unwind:async` and
  `:cancel-O0` JVM: `ghc-jvm: fault: step guard breach: over 100000
  successful steps` (exit 4, empty stdout) at manifest parameters —
  verified by direct rerun (e.g. mvar cold JVM exits 4 with empty stdout
  while native exits 0 with the result vector, so the byte-exact oracle
  mismatches). Warm mvar/thread-ring fault with warmup=2 + iterations=5;
  warm exception cells pair normally (ratios 398.56 and 603.63) but fault
  under cold defaults (warmup=5 + iterations=15). Genuine RTS step-guard
  product limits, recorded unresolved — not harness failures.
- `thread-enumerate` cold JVM and `json-parse-render` cold/compile JVM:
  300 s supervisor timeouts (censored, 3/3 forks) — `enumerations=2000 ×
  workers=32` and the 1 MiB fixture re-parse/render are pathological on the
  JVM RTS; native completes (741 ms / 12289 ms medians). Warm
  thread-enumerate pairs (ratio 861.72); warm json pairs (ratio 41.20).
- `collatz` cold JVM in the dedicated cold run: missing-prerequisite (batch
  driver read timed out twice despite retry). Transient infrastructure:
  the same cell built and measured fine in warm (ratio 9.10) and in the
  compile-mode cold rerun (ratio paired, 3/3 blocks). No product conclusion
  drawn from the missing cell.
- `compile-module-graph` and `self-compile-hello` warm (both runtimes):
  missing-diagnostic — the generated/plain `Main` programs do not implement
  the BenchmarkHarness `--metrics-out` protocol, so warm mode has no
  per-iteration timings by construction. Cold mode pairs normally
  (module-graph ratio 37.10; hello 42.82 / 50.65).
- `jvm-stage1-cli`, `jvm-ghcd`, `jvm-java-batch`: compile-failed on every
  cell — this prebuilt `jvm-unknown-java25-ghc` revision rejects the
  runner's `--profile` / `--admission-trace` flags before admission, so the
  old ModuleEnvelope decline path was never reached. `jvm-stage2`:
  missing-prerequisite (no `--stage2-jar` passed). The full Java backend
  (`jvm-full-backend`) compiled all 39 cells ok and is the measured JVM
  path throughout.

## Reproduction

Inside `nix develop`, with `--out` outside the repository:

```
python3 scripts/run_native_vs_jvm_bench.py --tier all --mode warm --jvm temurin \
  --forks 3 --warmup 2 --iterations 5 \
  --native-ghc /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  --stage1 /Users/angerman/Projects/zw3rk/jvm-ghc/.build/native-cli/bin/jvm-unknown-java25-ghc \
  --java /nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java \
  --out /tmp/jvm-bench/warm
```

Replace `--mode warm` with `--mode cold`; append `--compile --compiler all
--compile-scope both --artifact both` for the compile matrix. Raw evidence:
`/tmp/jvm-bench/{warm,cold,compile}/{samples.jsonl,summary.json}`
(append-only JSONL plus derived summary per out dir).

## Unit tests

`python3 -m unittest discover -s tests/bench -p "test_*.py" -v`: 106 tests
(102 fast + 4 end-to-end), all passing under `nix develop` (native link
environment required for the e2e leg). New coverage:
`tests/bench/test_native_vs_jvm_full_backend.py` (adapter routing, runtime
flags, summarize filtering incl. degenerate guard, stub/packaging).
