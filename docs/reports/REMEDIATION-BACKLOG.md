# Remediation Backlog (P3 Idle-Slot Filler Queue)

Deterministic closed-loop queue mined from real testsuite and
performance data. `P2` rows are regression alerts; `P3` rows are
idle-slot fillers for Tier 2 dispatcher consumption via
`--next-filler N`.

## Provenance

- testsuite store: `/Users/angerman/Projects/zw3rk/jvm-ghc/docs/reports/testsuite-pixel-normal.json`
- stock baseline: `runtests:stock-ghc-9.14.1:normal`
- facets: graal-jar/O2, graal-jar/normal, graal-jar/opt, stock-stable-ghc/ghci, stock-stable-ghc/ghci-opt, stock-stable-ghc/normal, stock-stable-ghc/optasm, stock-stable-ghc/threaded1, stock-stable-ghc/threaded2, temurin-jar/normal, temurin-jar/opt
- perf history: `/Users/angerman/Projects/zw3rk/jvm-ghc/docs/reports/perf-history.json`
- prev wave: `2026-11-25-post-wave40-darwin4`
- latest wave: `2026-11-29-post-wave43-darwin3`

## Summary

- total items: 54
- P2 regression alerts: 7
- P3 idle-slot fillers: 47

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
| 10 | `ts-cluster-normal-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/normal) |
| 11 | `ts-cluster-normal-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (215 tests, temurin-jar/normal) |
| 12 | `ts-cluster-normal-dependent-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: dependent FAIL (147 tests, temurin-jar/normal) |
| 13 | `ts-cluster-normal-deriving-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deriving FAIL (260 tests, temurin-jar/normal) |
| 14 | `ts-cluster-normal-desugar-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deSugar FAIL (157 tests, temurin-jar/normal) |
| 15 | `ts-cluster-normal-haddock-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: haddock FAIL (101 tests, temurin-jar/normal) |
| 16 | `ts-cluster-normal-indexed-types-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: indexed-types FAIL (413 tests, temurin-jar/normal) |
| 17 | `ts-cluster-normal-linear-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: linear FAIL (108 tests, temurin-jar/normal) |
| 18 | `ts-cluster-normal-module-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module FAIL (200 tests, temurin-jar/normal) |
| 19 | `ts-cluster-normal-overloadedrecflds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: overloadedrecflds FAIL (96 tests, temurin-jar/normal) |
| 20 | `ts-cluster-normal-parser-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: parser FAIL (414 tests, temurin-jar/normal) |
| 21 | `ts-cluster-normal-partial-sigs-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: partial-sigs FAIL (155 tests, temurin-jar/normal) |
| 22 | `ts-cluster-normal-patsyn-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: patsyn FAIL (146 tests, temurin-jar/normal) |
| 23 | `ts-cluster-normal-pmcheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: pmcheck FAIL (149 tests, temurin-jar/normal) |
| 24 | `ts-cluster-normal-polykinds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: polykinds FAIL (233 tests, temurin-jar/normal) |
| 25 | `ts-cluster-normal-rename-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rename FAIL (427 tests, temurin-jar/normal) |
| 26 | `ts-cluster-normal-rep-poly-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rep-poly FAIL (116 tests, temurin-jar/normal) |
| 27 | `ts-cluster-normal-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (129 tests, temurin-jar/normal) |
| 28 | `ts-cluster-normal-simplcore-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: simplCore FAIL (257 tests, temurin-jar/normal) |
| 29 | `ts-cluster-normal-typecheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL (1692 tests, temurin-jar/normal) |
| 30 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 73.76 | 35 | NoFib outlier: sphere (47.53x) |
| 31 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 73.14 | 35 | NoFib outlier: anna (46.28x) |
| 32 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 73.14 | 35 | NoFib outlier: simple (46.27x) |
| 33 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 72.36 | 35 | NoFib outlier: fluid (44.72x) |
| 34 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 70.21 | 35 | NoFib outlier: cacheprof (40.42x) |
| 35 | `perf-nofib-outlier-hartel-event` | P3 | perf_nofib | outlier | 68.91 | 35 | NoFib outlier: hartel/event (37.82x) |
| 36 | `perf-nofib-outlier-prolog` | P3 | perf_nofib | outlier | 68.66 | 35 | NoFib outlier: prolog (37.33x) |
| 37 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 68.36 | 35 | NoFib outlier: paraffins (36.72x) |
| 38 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 68.34 | 35 | NoFib outlier: mate (36.68x) |
| 39 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 68.3 | 35 | NoFib outlier: hidden (36.59x) |
| 40 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 68.19 | 35 | NoFib outlier: parser (36.38x) |
| 41 | `perf-nofib-outlier-life` | P3 | perf_nofib | outlier | 68.11 | 35 | NoFib outlier: life (36.21x) |
| 42 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.81 | 35 | NoFib outlier: hpg (35.63x) |
| 43 | `perf-nofib-outlier-lift` | P3 | perf_nofib | outlier | 67.68 | 35 | NoFib outlier: lift (35.35x) |
| 44 | `perf-nofib-outlier-scs` | P3 | perf_nofib | outlier | 67.34 | 35 | NoFib outlier: scs (34.67x) |
| 45 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 63.26 | 35 | Slow warm cell: integer-divmod:default (13.26x) |
| 46 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 58.98 | 35 | Slow warm cell: bignum-arith-show:arith (8.98x) |
| 47 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 56.43 | 35 | Slow warm cell: stm-contended-bank:default (6.43x) |
| 48 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 56.3 | 35 | Slow warm cell: mvar-pingpong:default (6.30x) |
| 49 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 55.92 | 35 | Slow warm cell: bignum-arith-show:show (5.92x) |
| 50 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 54.45 | 35 | Slow warm cell: atomic-primops-cas:default (4.45x) |
| 51 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 53.37 | 35 | Slow warm cell: thread-ring:default (3.37x) |
| 52 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.18 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.18x) |
| 53 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.74 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.74x) |
| 54 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 52.33 | 35 | Slow warm cell: primes:default (2.33x) |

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
- `ts-cluster-normal-backpack-fail`: {"affected_count": 135, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-fail", "testsuite_subdir": "backpack"}
- `ts-cluster-normal-codegen-fail`: {"affected_count": 215, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["codeGen/should_compile:T10518", "codeGen/should_compile:T10667", "codeGen/should_compile:T12115", "codeGen/should_compile:T12355", "codeGen/should_compile:T14373"], "suggested_slice_id": "rem-ts-codegen-fail", "testsuite_subdir": "codeGen"}
- `ts-cluster-normal-dependent-fail`: {"affected_count": 147, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["dependent/should_compile:Dep1", "dependent/should_compile:Dep2", "dependent/should_compile:DkNameRes", "dependent/should_compile:GADTSingletons", "dependent/should_compile:InferDependency"], "suggested_slice_id": "rem-ts-dependent-fail", "testsuite_subdir": "dependent"}
- `ts-cluster-normal-deriving-fail`: {"affected_count": 260, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["deriving/should_compile:AutoDeriveTypeable", "deriving/should_compile:T10487", "deriving/should_compile:T10524", "deriving/should_compile:T10561", "deriving/should_compile:T11068_aggressive"], "suggested_slice_id": "rem-ts-deriving-fail", "testsuite_subdir": "deriving"}
- `ts-cluster-normal-desugar-fail`: {"affected_count": 157, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["deSugar/should_compile:DsStrictWarn", "deSugar/should_compile:GadtOverlap", "deSugar/should_compile:T10251", "deSugar/should_compile:T10662", "deSugar/should_compile:T10767"], "suggested_slice_id": "rem-ts-desugar-fail", "testsuite_subdir": "deSugar"}
- `ts-cluster-normal-haddock-fail`: {"affected_count": 101, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["haddock/haddock_examples:haddock.Test", "haddock/should_compile_flag_haddock:T10398", "haddock/should_compile_flag_haddock:T11768", "haddock/should_compile_flag_haddock:T15206", "haddock/should_compile_flag_haddock:T16585"], "suggested_slice_id": "rem-ts-haddock-fail", "testsuite_subdir": "haddock"}
- `ts-cluster-normal-indexed-types-fail`: {"affected_count": 413, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["indexed-types/should_compile:ATLoop", "indexed-types/should_compile:CEqCanOccursCheck", "indexed-types/should_compile:Class1", "indexed-types/should_compile:Class2", "indexed-types/should_compile:Class3"], "suggested_slice_id": "rem-ts-indexed-types-fail", "testsuite_subdir": "indexed-types"}
- `ts-cluster-normal-linear-fail`: {"affected_count": 108, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["linear/should_compile:Arity2", "linear/should_compile:Branches", "linear/should_compile:CSETest", "linear/should_compile:Dollar2", "linear/should_compile:DollarDefault"], "suggested_slice_id": "rem-ts-linear-fail", "testsuite_subdir": "linear"}
- `ts-cluster-normal-module-fail`: {"affected_count": 200, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["module:MultiExport", "module:T10233", "module:T1074", "module:T1074a", "module:T11432"], "suggested_slice_id": "rem-ts-module-fail", "testsuite_subdir": "module"}
- `ts-cluster-normal-overloadedrecflds-fail`: {"affected_count": 96, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["overloadedrecflds/should_compile:BootFldReexport", "overloadedrecflds/should_compile:DupFldFixity1", "overloadedrecflds/should_compile:DupFldFixity2", "overloadedrecflds/should_compile:DupFldFixity3", "overloadedrecflds/should_compile:NFSDRF"], "suggested_slice_id": "rem-ts-overloadedrecflds-fail", "testsuite_subdir": "overloadedrecflds"}
- `ts-cluster-normal-parser-fail`: {"affected_count": 414, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["parser/prog001:parser.prog001", "parser/should_compile:BlockArguments", "parser/should_compile:BlockArgumentsArrowCmds", "parser/should_compile:BlockArgumentsLambdaCase", "parser/should_compile:ColumnPragma"], "suggested_slice_id": "rem-ts-parser-fail", "testsuite_subdir": "parser"}
- `ts-cluster-normal-partial-sigs-fail`: {"affected_count": 155, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["partial-sigs/should_compile:ADT", "partial-sigs/should_compile:AddAndOr1", "partial-sigs/should_compile:AddAndOr2", "partial-sigs/should_compile:AddAndOr3", "partial-sigs/should_compile:AddAndOr4"], "suggested_slice_id": "rem-ts-partial-sigs-fail", "testsuite_subdir": "partial-sigs"}
- `ts-cluster-normal-patsyn-fail`: {"affected_count": 146, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["patsyn/should_compile:ExportSyntaxImport", "patsyn/should_compile:ImpExp_Imp", "patsyn/should_compile:MoreEx", "patsyn/should_compile:T10747", "patsyn/should_compile:T10897"], "suggested_slice_id": "rem-ts-patsyn-fail", "testsuite_subdir": "patsyn"}
- `ts-cluster-normal-pmcheck-fail`: {"affected_count": 149, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["pmcheck/complete_sigs:Completesig03", "pmcheck/complete_sigs:T13021", "pmcheck/complete_sigs:T13363a", "pmcheck/complete_sigs:T13363b", "pmcheck/complete_sigs:T13717"], "suggested_slice_id": "rem-ts-pmcheck-fail", "testsuite_subdir": "pmcheck"}
- `ts-cluster-normal-polykinds-fail`: {"affected_count": 233, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["polykinds:BadKindVar", "polykinds:CuskFam", "polykinds:Freeman", "polykinds:KindVType", "polykinds:MonoidsFD"], "suggested_slice_id": "rem-ts-polykinds-fail", "testsuite_subdir": "polykinds"}
- `ts-cluster-normal-rename-fail`: {"affected_count": 427, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["rename/prog001:rename.prog001", "rename/prog002:rename.prog002", "rename/prog003:rename.prog003", "rename/prog004:rename.prog004", "rename/prog005:rename.prog005"], "suggested_slice_id": "rem-ts-rename-fail", "testsuite_subdir": "rename"}
- `ts-cluster-normal-rep-poly-fail`: {"affected_count": 116, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["rep-poly:EtaExpandDataCon", "rep-poly:EtaExpandStupid1", "rep-poly:EtaExpandStupid2", "rep-poly:LevPolyDataToTag1", "rep-poly:LevPolyDataToTag2"], "suggested_slice_id": "rem-ts-rep-poly-fail", "testsuite_subdir": "rep-poly"}
- `ts-cluster-normal-safehaskell-fail`: {"affected_count": 129, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["safeHaskell/check/pkg01:ImpSafe01", "safeHaskell/check/pkg01:ImpSafe02", "safeHaskell/check/pkg01:ImpSafe03", "safeHaskell/check/pkg01:ImpSafe04", "safeHaskell/check:Check01"], "suggested_slice_id": "rem-ts-safehaskell-fail", "testsuite_subdir": "safeHaskell"}
- `ts-cluster-normal-simplcore-fail`: {"affected_count": 257, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["simplCore/T9646:T9646", "simplCore/prog001:simplCore.prog001", "simplCore/prog002:simplCore.prog002", "simplCore/should_compile:DataToTagFamilyScrut", "simplCore/should_compile:DsSpecPragmas"], "suggested_slice_id": "rem-ts-simplcore-fail", "testsuite_subdir": "simplCore"}
- `ts-cluster-normal-typecheck-fail`: {"affected_count": 1692, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["typecheck/T11342:T11342a", "typecheck/T11342:T11342c", "typecheck/T11342:T11342d", "typecheck/T11342:T11342e", "typecheck/T11342:T11342f"], "suggested_slice_id": "rem-ts-typecheck-fail", "testsuite_subdir": "typecheck"}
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
