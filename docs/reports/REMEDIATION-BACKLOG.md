# Remediation Backlog (P3 Idle-Slot Filler Queue)

Deterministic closed-loop queue mined from real testsuite and
performance data. `P2` rows are regression alerts; `P3` rows are
idle-slot fillers for Tier 2 dispatcher consumption via
`--next-filler N`.

## Provenance

- testsuite store: `/Users/angerman/Projects/zw3rk/jvm-ghc/docs/reports/testsuite-pixel-normal.json`
- stock baseline: `runtests:stock-ghc-9.14.1:normal`
- facets: graal-jar/O2, graal-jar/normal, graal-jar/opt, stock-stable-ghc/ghci, stock-stable-ghc/ghci-opt, stock-stable-ghc/normal, stock-stable-ghc/optasm, stock-stable-ghc/threaded1, stock-stable-ghc/threaded2, stock/O2, temurin-jar/normal, temurin-jar/opt
- perf history: `/Users/angerman/Projects/zw3rk/jvm-ghc/docs/reports/perf-history.json`
- prev wave: `2026-11-25-post-wave40-darwin4`
- latest wave: `2026-11-29-post-wave43-darwin3`

## Summary

- total items: 34
- P2 regression alerts: 7
- P3 idle-slot fillers: 27

## Remediation delta (commit-over-commit)

Exact FIXED (non-PASS -> PASS), REGRESSED (PASS -> non-PASS),
UNBLOCKED (BLOCKED -> PASS/FAIL), and TIMEOUT_ELIMINATED
(FAIL:COMPILE_TIMEOUT -> PASS/FAIL) counts between the latest
two runs of every multi-run testsuite facet, with the top
improved/regressed suites. A timeout flipping to
SKIPPED/BLOCKED counts as neither fixed nor eliminated.

| facet | prev -> latest | FIXED | REGRESSED | net | UNBLOCKED | TIMEOUT_ELIMINATED |
| --- | --- | ---: | ---: | ---: | ---: | ---: |

## Queue (ranked)

| rank | id | priority | source | kind | impact | est_min | title |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | `perf-suite-regression-word-bitops-wrapper` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: word-bitops:wrapper (+31.5% vs prev wave) |
| 2 | `perf-suite-regression-tail-sum-integer-tail` | P2 | perf_suite | regression | 92.39 | 35 | Perf wave regression: tail-sum:integer-tail (+12.4% vs prev wave) |
| 3 | `perf-suite-regression-ffi-downcall-upcall-unsafe-downcall` | P2 | perf_suite | regression | 90.17 | 35 | Perf wave regression: ffi-downcall-upcall:unsafe-downcall (+10.2% vs prev wave) |
| 4 | `perf-suite-regression-collatz-default` | P2 | perf_suite | regression | 88.89 | 35 | Perf wave regression: collatz:default (+8.9% vs prev wave) |
| 5 | `perf-suite-regression-thread-enumerate-default` | P2 | perf_suite | regression | 87.53 | 35 | Perf wave regression: thread-enumerate:default (+7.5% vs prev wave) |
| 6 | `perf-suite-regression-integer-divmod-default` | P2 | perf_suite | regression | 87.12 | 35 | Perf wave regression: integer-divmod:default (+7.1% vs prev wave) |
| 7 | `perf-suite-regression-carry-overflow-default` | P2 | perf_suite | regression | 85.33 | 35 | Perf wave regression: carry-overflow:default (+5.3% vs prev wave) |
| 8 | `perf-suite-outlier-bernoulli-default` | P3 | perf_suite | outlier | 79.99 | 35 | Slow warm cell: bernoulli:default (39.33x) |
| 9 | `perf-suite-outlier-wheel-sieve1-default` | P3 | perf_suite | outlier | 79.99 | 35 | Slow warm cell: wheel-sieve1:default (78.51x) |
| 10 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 73.76 | 35 | NoFib outlier: sphere (47.53x) |
| 11 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 73.14 | 35 | NoFib outlier: anna (46.28x) |
| 12 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 73.14 | 35 | NoFib outlier: simple (46.27x) |
| 13 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 72.36 | 35 | NoFib outlier: fluid (44.72x) |
| 14 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 70.21 | 35 | NoFib outlier: cacheprof (40.42x) |
| 15 | `perf-nofib-outlier-hartel-event` | P3 | perf_nofib | outlier | 68.91 | 35 | NoFib outlier: hartel/event (37.82x) |
| 16 | `perf-nofib-outlier-prolog` | P3 | perf_nofib | outlier | 68.66 | 35 | NoFib outlier: prolog (37.33x) |
| 17 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 68.36 | 35 | NoFib outlier: paraffins (36.72x) |
| 18 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 68.34 | 35 | NoFib outlier: mate (36.68x) |
| 19 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 68.3 | 35 | NoFib outlier: hidden (36.59x) |
| 20 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 68.19 | 35 | NoFib outlier: parser (36.38x) |
| 21 | `perf-nofib-outlier-life` | P3 | perf_nofib | outlier | 68.11 | 35 | NoFib outlier: life (36.21x) |
| 22 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.81 | 35 | NoFib outlier: hpg (35.63x) |
| 23 | `perf-nofib-outlier-lift` | P3 | perf_nofib | outlier | 67.68 | 35 | NoFib outlier: lift (35.35x) |
| 24 | `perf-nofib-outlier-scs` | P3 | perf_nofib | outlier | 67.34 | 35 | NoFib outlier: scs (34.67x) |
| 25 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 63.26 | 35 | Slow warm cell: integer-divmod:default (13.26x) |
| 26 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 58.98 | 35 | Slow warm cell: bignum-arith-show:arith (8.98x) |
| 27 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 56.43 | 35 | Slow warm cell: stm-contended-bank:default (6.43x) |
| 28 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 56.3 | 35 | Slow warm cell: mvar-pingpong:default (6.30x) |
| 29 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 55.92 | 35 | Slow warm cell: bignum-arith-show:show (5.92x) |
| 30 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 54.45 | 35 | Slow warm cell: atomic-primops-cas:default (4.45x) |
| 31 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 53.37 | 35 | Slow warm cell: thread-ring:default (3.37x) |
| 32 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.18 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.18x) |
| 33 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.74 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.74x) |
| 34 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 52.33 | 35 | Slow warm cell: primes:default (2.33x) |

## Evidence notes

- `perf-suite-regression-word-bitops-wrapper`: {"cell": "word-bitops:wrapper", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 0.5523210046788678, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 0.41987661106815877, "regression_pct": 31.54}
- `perf-suite-regression-tail-sum-integer-tail`: {"cell": "tail-sum:integer-tail", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 0.10030818287624335, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 0.0892470956697383, "regression_pct": 12.39}
- `perf-suite-regression-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 2.741507252142412, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 2.488402676453753, "regression_pct": 10.17}
- `perf-suite-regression-collatz-default`: {"cell": "collatz:default", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 0.5605316513927526, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 0.5147879093704227, "regression_pct": 8.89}
- `perf-suite-regression-thread-enumerate-default`: {"cell": "thread-enumerate:default", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 0.6576389620285749, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 0.6115591590112675, "regression_pct": 7.53}
- `perf-suite-regression-integer-divmod-default`: {"cell": "integer-divmod:default", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 13.258221489038629, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 12.3766715907417, "regression_pct": 7.12}
- `perf-suite-regression-carry-overflow-default`: {"cell": "carry-overflow:default", "latest_snapshot": "2026-11-29-post-wave43-darwin3", "latest_warm_ratio": 1.9753368986179038, "prev_snapshot": "2026-11-25-post-wave40-darwin4", "prev_warm_ratio": 1.8754136149637255, "regression_pct": 5.33}
- `perf-suite-outlier-bernoulli-default`: {"cell": "bernoulli:default", "jvm_warm_ms": 2.5537196555555557, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.06916666666666667, "warm_ratio": 39.32754893818911}
- `perf-suite-outlier-wheel-sieve1-default`: {"cell": "wheel-sieve1:default", "jvm_warm_ms": 0.19168493333333336, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.002472222222222222, "warm_ratio": 78.50968593578614}
- `perf-nofib-outlier-sphere`: {"benchmark": "sphere", "category": "spectral", "jvm_ms": 4306.492, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 90.61, "ratio": 47.527778390906086}
- `perf-nofib-outlier-anna`: {"benchmark": "anna", "category": "real", "jvm_ms": 8741.586, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 188.892, "ratio": 46.27822247633568}
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 5219.218, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 112.791, "ratio": 46.27335514358415}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 4230.127, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 94.595, "ratio": 44.71829377874095}
- `perf-nofib-outlier-cacheprof`: {"benchmark": "cacheprof", "category": "real", "jvm_ms": 3335.447, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 82.525, "ratio": 40.41741290518025}
- `perf-nofib-outlier-hartel-event`: {"benchmark": "hartel/event", "category": "spectral", "jvm_ms": 3663.473, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 96.874, "ratio": 37.81688585172492}
- `perf-nofib-outlier-prolog`: {"benchmark": "prolog", "category": "real", "jvm_ms": 3100.686, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 83.066, "ratio": 37.327980160354414}
- `perf-nofib-outlier-paraffins`: {"benchmark": "paraffins", "category": "imaginary", "jvm_ms": 2849.845, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 77.604, "ratio": 36.722913767331576}
- `perf-nofib-outlier-mate`: {"benchmark": "mate", "category": "spectral", "jvm_ms": 2296.518, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 62.61, "ratio": 36.67973167225683}
- `perf-nofib-outlier-hidden`: {"benchmark": "hidden", "category": "real", "jvm_ms": 3719.153, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 101.632, "ratio": 36.59431084697733}
- `perf-nofib-outlier-parser`: {"benchmark": "parser", "category": "real", "jvm_ms": 2812.826, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 77.32, "ratio": 36.3790222452147}
- `perf-nofib-outlier-life`: {"benchmark": "life", "category": "spectral", "jvm_ms": 2352.207, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 64.957, "ratio": 36.211755469002576}
- `perf-nofib-outlier-hpg`: {"benchmark": "hpg", "category": "real", "jvm_ms": 3346.14, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 93.924, "ratio": 35.626038073335884}
- `perf-nofib-outlier-lift`: {"benchmark": "lift", "category": "real", "jvm_ms": 2750.475, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 77.802, "ratio": 35.35224030230585}
- `perf-nofib-outlier-scs`: {"benchmark": "scs", "category": "real", "jvm_ms": 3427.868, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_ms": 98.858, "ratio": 34.67466467053754}
- `perf-suite-outlier-integer-divmod-default`: {"cell": "integer-divmod:default", "jvm_warm_ms": 18.346964594444444, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 1.3716444444444444, "warm_ratio": 13.258221489038629}
- `perf-suite-outlier-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "jvm_warm_ms": 0.06276683888888888, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.007416666666666667, "warm_ratio": 8.98497269110292}
- `perf-suite-outlier-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "jvm_warm_ms": 2.8423749444444444, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.46321666666666667, "warm_ratio": 6.427153087320804}
- `perf-suite-outlier-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "jvm_warm_ms": 4.5645009611111105, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.7548722222222222, "warm_ratio": 6.2986839174998295}
- `perf-suite-outlier-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "jvm_warm_ms": 0.096616, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.018283333333333332, "warm_ratio": 5.920132604760444}
- `perf-suite-outlier-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "jvm_warm_ms": 3.244270877777778, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.7440166666666667, "warm_ratio": 4.453481678931444}
- `perf-suite-outlier-thread-ring-default`: {"cell": "thread-ring:default", "jvm_warm_ms": 10.10285301111111, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 2.9840055555555556, "warm_ratio": 3.368937033118568}
- `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "jvm_warm_ms": 0.1451845111111111, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.04881111111111112, "warm_ratio": 3.182487963216809}
- `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "jvm_warm_ms": 0.11839145, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.04356111111111111, "warm_ratio": 2.741507252142412}
- `perf-suite-outlier-primes-default`: {"cell": "primes:default", "jvm_warm_ms": 1.163023627777778, "latest_snapshot": "2026-11-29-post-wave43-darwin3", "native_warm_ms": 0.5223444444444444, "warm_ratio": 2.3340752265362985}
