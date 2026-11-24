# Performance Dashboard Audit (every 100 commits)

_Periodic anomaly & parity pass over `docs/reports/perf-history.json`: flags anything that sticks out or is off. Advisory: counts never fail ingestion; `--enforce-cadence` and `--fail-on-critical` opt into hard gates._

Audited at 2026-11-24T23:35:56Z (HEAD `63f4eeae002c1c0393624ec10f1f6f9c956ed053`). Snapshots: `52` (latest `2026-11-24-canonical-multibackend-darwin4`).

## Cadence

| Probe | Commits | Status |
| --- | --- | --- |
| Since snapshot `2026-11-24-canonical-multibackend-darwin4` (`737ce173a`) | 7 | `FRESH` |
| Since last audit (`737ce173a3aaba64280e7b67f460bd26db4ff400`) | 7 | `FRESH` |

Cadence gate: `100` commits (`FRESH` = `< 100` commits since last audit/snapshot, `DUE` = `>= 100`). `--enforce-cadence` exits non-zero when the audit is `DUE`.

## Anomaly counts

| Detector | Findings |
| --- | --- |
| `A1` | 54 |
| `A2` | 0 |
| `A3` | 14 |
| `A4` | 1 |
| `A5` | 78 |
| `A6` | 22 |
| Total | 169 |

| Severity | Findings |
| --- | --- |
| `CRITICAL` | 54 |
| `WARNING` | 64 |
| `INFO` | 51 |

## Findings


### A1

- [`CRITICAL`] addr-scan-copy:default llvm_phaseb cold ratio 0.012714x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] addr-scan-copy:default llvm_phaseb warm ratio 0.007817x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 cold ratio 0.009812x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 warm ratio 0.000336x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] atomic-primops-cas:default wasmgc_wasmtime47 warm ratio 0.032499x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb cold ratio 0.010174x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb warm ratio 0.005048x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 cold ratio 0.007800x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm ratio 0.000215x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb cold ratio 0.009525x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb warm ratio 0.006747x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 cold ratio 0.007902x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm ratio 0.000294x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb cold ratio 0.011353x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb warm ratio 0.006329x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 cold ratio 0.008224x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm ratio 0.000302x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb cold ratio 0.010140x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb warm ratio 0.005152x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 cold ratio 0.008141x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm ratio 0.000294x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default llvm_phaseb cold ratio 0.022087x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default llvm_phaseb warm ratio 0.042164x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 cold ratio 0.027045x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 warm ratio 0.025067x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default clr_net10 warm ratio 0.032279x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] exception-catch-unwind:async wasmgc_wasmtime47 warm ratio 0.001277x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm ratio 0.028566x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] exception-catch-unwind:sync llvm_phaseb cold ratio 0.029202x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] exception-catch-unwind:sync llvm_phaseb warm ratio 0.000447x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] ffi-downcall-upcall:callback llvm_phaseb warm ratio 0.038676x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] ffi-downcall-upcall:callback wasmgc_wasmtime47 cold ratio 0.046168x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm ratio 0.007936x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall clr_net10 warm ratio 0.028518x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm ratio 0.027617x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default clr_net10 cold ratio 0.023505x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default clr_net10 warm ratio 0.031007x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default llvm_phaseb cold ratio 0.000841x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default llvm_phaseb warm ratio 0.000151x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 cold ratio 0.000845x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 warm ratio 0.000288x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] mvar-pingpong:default wasmgc_wasmtime47 warm ratio 0.006603x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] nqueens:default llvm_phaseb cold ratio 0.030638x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] stm-contended-bank:default wasmgc_wasmtime47 warm ratio 0.009370x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default llvm_phaseb cold ratio 0.013378x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default llvm_phaseb warm ratio 0.011927x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 cold ratio 0.010068x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm ratio 0.001662x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-ring:default wasmgc_wasmtime47 cold ratio 0.032909x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-ring:default wasmgc_wasmtime47 warm ratio 0.007382x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 cold ratio 0.029215x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 warm ratio 0.036209x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 cold ratio 0.028427x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 warm ratio 0.033789x < 0.05x: possible handicapped-oracle or DCE artifact

### A3

- [`WARNING`] bignum-arith-show:arith llvm_phaseb warm laggard 838.15x (backend warm geomean 0.46x over 34 cells; -> 0.38x at 2.0x, 0.37x at 1.0x)
- [`WARNING`] bignum-arith-show:arith wasmgc_wasmtime47 warm laggard 22.68x (backend warm geomean 0.04x over 35 cells; -> 0.03x at 2.0x, 0.03x at 1.0x)
- [`WARNING`] bignum-arith-show:show graalvm warm laggard 11.70x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] bignum-arith-show:show llvm_phaseb warm laggard 185.60x (backend warm geomean 0.46x over 34 cells; -> 0.40x at 2.0x, 0.39x at 1.0x)
- [`WARNING`] bignum-arith-show:show wasmgc_wasmtime47 warm laggard 31.46x (backend warm geomean 0.04x over 35 cells; -> 0.03x at 2.0x, 0.03x at 1.0x)
- [`WARNING`] exception-catch-unwind:async clr_net10 warm laggard 120.73x (backend warm geomean 0.72x over 35 cells; -> 0.64x at 2.0x, 0.63x at 1.0x)
- [`WARNING`] exception-catch-unwind:async graalvm warm laggard 12.24x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] exception-catch-unwind:async llvm_phaseb warm laggard 26.33x (backend warm geomean 0.46x over 34 cells; -> 0.42x at 2.0x, 0.42x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 warm laggard 83.41x (backend warm geomean 0.72x over 35 cells; -> 0.65x at 2.0x, 0.64x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync graalvm warm laggard 13.20x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync temurin warm laggard 13.34x (backend warm geomean 1.18x over 35 cells; -> 1.12x at 2.0x, 1.09x at 1.0x)
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm laggard 85.03x (backend warm geomean 0.46x over 34 cells; -> 0.41x at 2.0x, 0.40x at 1.0x)
- [`WARNING`] mvar-pingpong:default clr_net10 warm laggard 54.08x (backend warm geomean 0.72x over 35 cells; -> 0.66x at 2.0x, 0.65x at 1.0x)
- [`WARNING`] thread-ring:default clr_net10 warm laggard 18.38x (backend warm geomean 0.72x over 35 cells; -> 0.68x at 2.0x, 0.67x at 1.0x)

### A4

- [`WARNING`] bignum-arith-show:show GraalVM 11.70x vs Temurin 4.12x (divergence 2.84x)

### A5

- [`WARNING`] addr-scan-copy:default clr_net10 warm regressed 0.34x -> 0.63x (+87.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] atomic-primops-cas:default clr_net10 warm regressed 0.32x -> 1.18x (+266.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] atomic-primops-cas:default llvm_phaseb warm regressed 0.50x -> 0.96x (+91.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:arith llvm_phaseb warm regressed 0.99x -> 838.15x (+84893.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:arith wasmgc_wasmtime47 warm regressed 0.65x -> 22.68x (+3389.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:show clr_net10 warm regressed 0.76x -> 1.82x (+139.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:show llvm_phaseb warm regressed 0.54x -> 185.60x (+34576.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:show wasmgc_wasmtime47 warm regressed 3.98x -> 31.46x (+690.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:async llvm_phaseb warm regressed 18.03x -> 26.33x (+46.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize clr_net10 warm regressed 0.39x -> 1.52x (+293.5%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall llvm_phaseb warm regressed 1.95x -> 6.45x (+230.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm regressed 1.99x -> 85.03x (+4166.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] fib:default llvm_phaseb warm regressed 0.46x -> 0.99x (+116.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:fusion llvm_phaseb warm regressed 0.26x -> 7.39x (+2794.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:opaque-pap llvm_phaseb warm regressed 0.36x -> 2.81x (+686.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] integer-divmod:default llvm_phaseb warm regressed 0.21x -> 2.10x (+906.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] nqueens:default llvm_phaseb warm regressed 0.03x -> 0.10x (+196.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] rb-tree-map:default clr_net10 warm regressed 0.72x -> 1.02x (+41.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] rb-tree-map:default llvm_phaseb warm regressed 0.26x -> 1.17x (+355.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tail-sum:int64 llvm_phaseb warm regressed 0.19x -> 6.96x (+3488.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tail-sum:integer-tail llvm_phaseb warm regressed 0.14x -> 0.76x (+455.5%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tak:default llvm_phaseb warm regressed 0.60x -> 8.64x (+1344.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tak:default wasmgc_wasmtime47 warm regressed 0.62x -> 1.23x (+97.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] thunk-sieve:default llvm_phaseb warm regressed 0.02x -> 0.34x (+1378.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] thunk-sieve:default wasmgc_wasmtime47 warm regressed 0.06x -> 1.16x (+1825.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] word-bitops:direct llvm_phaseb warm regressed 0.57x -> 2.01x (+253.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] word-bitops:wrapper llvm_phaseb warm regressed 0.49x -> 1.11x (+128.8%) vs 2026-11-24-post-wave39-darwin4

### A6

- [`WARNING`] bignum-arith-show:sentinel-t22671 has no clr_net10 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no graalvm warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no temurin warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] compile-module-graph:default has no clr_net10 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] compile-module-graph:default has no graalvm warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] compile-module-graph:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] compile-module-graph:default has no temurin warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] compile-module-graph:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] graal_nofib_slow_summary is null on latest snapshot 2026-11-24-canonical-multibackend-darwin4; last: 7.873x @ 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:backend has no clr_net10 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:backend has no graalvm warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:backend has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:backend has no temurin warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:backend has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:source_composite has no clr_net10 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:source_composite has no graalvm warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:source_composite has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:source_composite has no temurin warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4
- [`WARNING`] self-compile-hello:source_composite has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-24-canonical-multibackend-darwin4

### A5

- [`INFO`] addr-scan-copy:default llvm_phaseb warm dropped 0.69x -> 0.01x (-98.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] addr-scan-copy:default wasmgc_wasmtime47 warm dropped 0.13x -> 0.00x (-99.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] atomic-primops-cas:default wasmgc_wasmtime47 warm dropped 0.33x -> 0.03x (-90.3%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:copy llvm_phaseb warm dropped 1.30x -> 0.01x (-99.6%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm dropped 0.20x -> 0.00x (-99.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:eq llvm_phaseb warm dropped 0.69x -> 0.01x (-99.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm dropped 0.45x -> 0.00x (-99.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:first-diff llvm_phaseb warm dropped 0.29x -> 0.01x (-97.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm dropped 0.10x -> 0.00x (-99.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:last-diff llvm_phaseb warm dropped 0.94x -> 0.01x (-99.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm dropped 0.10x -> 0.00x (-99.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytestring-builder-binary:default wasmgc_wasmtime47 warm dropped 0.25x -> 0.03x (-89.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] carry-overflow:default clr_net10 warm dropped 0.29x -> 0.03x (-89.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] carry-overflow:default wasmgc_wasmtime47 warm dropped 1.34x -> 0.16x (-88.2%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] collatz:default clr_net10 warm dropped 2.99x -> 0.89x (-70.4%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] collatz:default wasmgc_wasmtime47 warm dropped 0.52x -> 0.22x (-56.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:async wasmgc_wasmtime47 warm dropped 0.27x -> 0.00x (-99.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm dropped 2.44x -> 0.03x (-98.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:sync clr_net10 warm dropped 1.53x -> 0.11x (-92.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:sync llvm_phaseb warm dropped 0.09x -> 0.00x (-99.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:sync wasmgc_wasmtime47 warm dropped 1.96x -> 0.13x (-93.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:callback llvm_phaseb warm dropped 4.26x -> 0.04x (-99.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm dropped 0.71x -> 0.01x (-98.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm dropped 1037.50x -> 1.35x (-99.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:foreignptr-finalize wasmgc_wasmtime47 warm dropped 0.29x -> 0.11x (-61.4%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:safe-downcall clr_net10 warm dropped 0.11x -> 0.03x (-73.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm dropped 0.92x -> 0.03x (-97.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:unsafe-downcall clr_net10 warm dropped 1.03x -> 0.36x (-65.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:unsafe-downcall wasmgc_wasmtime47 warm dropped 0.38x -> 0.19x (-50.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:fusion clr_net10 warm dropped 1.50x -> 0.11x (-92.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:fusion wasmgc_wasmtime47 warm dropped 0.26x -> 0.09x (-63.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:opaque-pap clr_net10 warm dropped 6.27x -> 0.49x (-92.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:opaque-pap wasmgc_wasmtime47 warm dropped 0.60x -> 0.14x (-76.3%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] integer-divmod:default wasmgc_wasmtime47 warm dropped 0.83x -> 0.27x (-67.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] json-parse-render:default clr_net10 warm dropped 0.36x -> 0.03x (-91.3%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] json-parse-render:default llvm_phaseb warm dropped 3.06x -> 0.00x (-100.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] json-parse-render:default wasmgc_wasmtime47 warm dropped 0.15x -> 0.00x (-99.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] mvar-pingpong:default llvm_phaseb warm dropped 7.88x -> 3.48x (-55.8%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] mvar-pingpong:default wasmgc_wasmtime47 warm dropped 0.34x -> 0.01x (-98.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] rb-tree-map:default wasmgc_wasmtime47 warm dropped 4.16x -> 1.18x (-71.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] stm-contended-bank:default llvm_phaseb warm dropped 1.01x -> 0.16x (-84.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] stm-contended-bank:default wasmgc_wasmtime47 warm dropped 0.05x -> 0.01x (-82.6%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tail-sum:int64 clr_net10 warm dropped 0.71x -> 0.13x (-82.0%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tail-sum:int64 wasmgc_wasmtime47 warm dropped 1.31x -> 0.24x (-82.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tail-sum:integer-tail wasmgc_wasmtime47 warm dropped 0.86x -> 0.11x (-87.6%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-enumerate:default llvm_phaseb warm dropped 0.85x -> 0.01x (-98.6%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-enumerate:default wasmgc_wasmtime47 warm dropped 0.05x -> 0.00x (-96.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-ring:default llvm_phaseb warm dropped 51.90x -> 4.20x (-91.9%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-ring:default wasmgc_wasmtime47 warm dropped 0.09x -> 0.01x (-92.1%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] word-bitops:direct wasmgc_wasmtime47 warm dropped 0.65x -> 0.04x (-94.5%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] word-bitops:wrapper wasmgc_wasmtime47 warm dropped 1.03x -> 0.03x (-96.7%) vs 2026-11-24-post-wave39-darwin4: confirm a real improvement, not an accidental simplification

## Method

- `A1` flags any warm/cold ratio `< 0.05x` on any backend (handicapped-oracle / DCE suspect).
- `A2` compares each backend's paired `*_warm_native_ms` / `*_cold_native_ms` against Temurin's canonical `native_warm_ms` / `native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; `CRITICAL` at `>= 10x` / `<= 0.1x`).
- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend with exact geomean leverage at `2.0x` / `1.0x`.
- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / `< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).
- `A5` flags wave-over-wave jumps vs the previous snapshot (`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).
- `A6` flags missing warm ratios on active backends and NoFib speed slots that are `null` on the latest snapshot but populated on an earlier one (with the last-seen value).
