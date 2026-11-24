# Performance Dashboard Audit (every 100 commits)

_Periodic anomaly & parity pass over `docs/reports/perf-history.json`: flags anything that sticks out or is off. Advisory: counts never fail ingestion; `--enforce-cadence` and `--fail-on-critical` opt into hard gates._

Audited at 2026-11-24T01:27:19Z (HEAD `07d4ebf8a89bc75a6102fc2eebaf88ac6a35c7f8`). Snapshots: `49` (latest `2026-11-24-post-wave37-darwin4`).

## Cadence

| Probe | Commits | Status |
| --- | --- | --- |
| Since snapshot `2026-11-24-post-wave37-darwin4` (`23258282e`) | 21 | `FRESH` |
| Since last audit (`None`) | None | `DUE` |

Cadence gate: `100` commits (`FRESH` = `< 100` commits since last audit/snapshot, `DUE` = `>= 100`). `--enforce-cadence` exits non-zero when the audit is `DUE`.

## Anomaly counts

| Detector | Findings |
| --- | --- |
| `A1` | 19 |
| `A2` | 102 |
| `A3` | 14 |
| `A4` | 1 |
| `A5` | 13 |
| `A6` | 15 |
| Total | 164 |

| Severity | Findings |
| --- | --- |
| `CRITICAL` | 89 |
| `WARNING` | 72 |
| `INFO` | 3 |

## Findings


### A1

- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb cold ratio 0.015547x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb warm ratio 0.010929x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb cold ratio 0.014285x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb warm ratio 0.007067x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 cold ratio 0.001175x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 warm ratio 0.000074x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default clr_net10 warm ratio 0.014647x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default llvm_phaseb cold ratio 0.013680x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default llvm_phaseb warm ratio 0.005731x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default wasmgc_wasmtime47 cold ratio 0.016312x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default wasmgc_wasmtime47 warm ratio 0.005755x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] integer-divmod:default llvm_phaseb cold ratio 0.013031x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] integer-divmod:default llvm_phaseb warm ratio 0.005005x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:int64 llvm_phaseb cold ratio 0.018144x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:int64 llvm_phaseb warm ratio 0.016925x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:integer-tail llvm_phaseb cold ratio 0.035763x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:integer-tail llvm_phaseb warm ratio 0.049241x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thunk-sieve:default wasmgc_wasmtime47 cold ratio 0.027501x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thunk-sieve:default wasmgc_wasmtime47 warm ratio 0.002158x < 0.05x: possible handicapped-oracle or DCE artifact

### A2

- [`CRITICAL`] addr-scan-copy:default llvm_phaseb cold paired native 29.1718 ms vs canonical 441.0591 ms (drift 0.066x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 cold paired native 26.0278 ms vs canonical 441.0591 ms (drift 0.059x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 warm paired native 0.0624 ms vs canonical 14.8235 ms (drift 0.004x)
- [`CRITICAL`] atomic-primops-cas:default llvm_phaseb warm paired native 20.4570 ms vs canonical 0.8552 ms (drift 23.922x)
- [`CRITICAL`] atomic-primops-cas:default wasmgc_wasmtime47 warm paired native 0.0482 ms vs canonical 0.8552 ms (drift 0.056x)
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb cold paired native 1780.8613 ms vs canonical 64.4091 ms (drift 27.649x)
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb warm paired native 1766.5961 ms vs canonical 0.0093 ms (drift 188960.698x)
- [`CRITICAL`] bignum-arith-show:arith wasmgc_wasmtime47 warm paired native 0.3646 ms vs canonical 0.0093 ms (drift 38.999x)
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb cold paired native 1452.3707 ms vs canonical 55.8486 ms (drift 26.006x)
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb warm paired native 1432.8526 ms vs canonical 0.0219 ms (drift 65279.743x)
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb cold paired native 27.5539 ms vs canonical 550.8594 ms (drift 0.050x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 cold paired native 24.5706 ms vs canonical 550.8594 ms (drift 0.045x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm paired native 0.0834 ms vs canonical 21.8706 ms (drift 0.004x)
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb cold paired native 29.7953 ms vs canonical 590.0578 ms (drift 0.050x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 cold paired native 24.9920 ms vs canonical 590.0578 ms (drift 0.042x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm paired native 0.0920 ms vs canonical 21.9044 ms (drift 0.004x)
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb cold paired native 26.5735 ms vs canonical 551.0275 ms (drift 0.048x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 cold paired native 26.3434 ms vs canonical 551.0275 ms (drift 0.048x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm paired native 0.0852 ms vs canonical 21.7868 ms (drift 0.004x)
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb cold paired native 24.4323 ms vs canonical 558.3867 ms (drift 0.044x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 cold paired native 26.7752 ms vs canonical 558.3867 ms (drift 0.048x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm paired native 0.0890 ms vs canonical 21.9113 ms (drift 0.004x)
- [`CRITICAL`] bytestring-builder-binary:default llvm_phaseb cold paired native 27.4485 ms vs canonical 279.7226 ms (drift 0.098x)
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 cold paired native 8571.4568 ms vs canonical 279.7226 ms (drift 30.643x)
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 warm paired native 1032.6598 ms vs canonical 7.6984 ms (drift 134.139x)
- [`CRITICAL`] carry-overflow:default llvm_phaseb warm paired native 1134.1736 ms vs canonical 10.2805 ms (drift 110.322x)
- [`CRITICAL`] carry-overflow:default wasmgc_wasmtime47 warm paired native 313.7214 ms vs canonical 10.2805 ms (drift 30.516x)
- [`CRITICAL`] exception-catch-unwind:async llvm_phaseb warm paired native 20.4692 ms vs canonical 0.7505 ms (drift 27.275x)
- [`CRITICAL`] exception-catch-unwind:async wasmgc_wasmtime47 warm paired native 0.0014 ms vs canonical 0.7505 ms (drift 0.002x)
- [`CRITICAL`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm paired native 0.0060 ms vs canonical 1.4152 ms (drift 0.004x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 cold paired native 18.6185 ms vs canonical 216.7504 ms (drift 0.086x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 warm paired native 0.4284 ms vs canonical 5.6368 ms (drift 0.076x)
- [`CRITICAL`] exception-catch-unwind:sync wasmgc_wasmtime47 warm paired native 0.0014 ms vs canonical 5.6368 ms (drift 0.000x)
- [`CRITICAL`] ffi-downcall-upcall:callback llvm_phaseb warm paired native 23.5635 ms vs canonical 1.7178 ms (drift 13.717x)
- [`CRITICAL`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm paired native 0.0072 ms vs canonical 1.7178 ms (drift 0.004x)
- [`CRITICAL`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm paired native 21.9923 ms vs canonical 0.0617 ms (drift 356.592x)
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall llvm_phaseb warm paired native 20.3149 ms vs canonical 0.7821 ms (drift 25.974x)
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm paired native 0.0082 ms vs canonical 0.7821 ms (drift 0.010x)
- [`CRITICAL`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm paired native 20.2350 ms vs canonical 0.0614 ms (drift 329.543x)
- [`CRITICAL`] fib:default llvm_phaseb warm paired native 20.1747 ms vs canonical 1.2494 ms (drift 16.148x)
- [`CRITICAL`] higher-order-pap:fusion clr_net10 warm paired native 0.0336 ms vs canonical 0.4472 ms (drift 0.075x)
- [`CRITICAL`] higher-order-pap:fusion llvm_phaseb warm paired native 35.4187 ms vs canonical 0.4472 ms (drift 79.197x)
- [`CRITICAL`] higher-order-pap:opaque-pap clr_net10 warm paired native 0.0334 ms vs canonical 0.4109 ms (drift 0.081x)
- [`CRITICAL`] higher-order-pap:opaque-pap llvm_phaseb warm paired native 20.1543 ms vs canonical 0.4109 ms (drift 49.046x)
- [`CRITICAL`] integer-divmod:default llvm_phaseb cold paired native 1710.3630 ms vs canonical 115.6122 ms (drift 14.794x)
- [`CRITICAL`] integer-divmod:default llvm_phaseb warm paired native 1705.6306 ms vs canonical 1.5752 ms (drift 1082.822x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb cold paired native 27.3500 ms vs canonical 6762.5982 ms (drift 0.004x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb warm paired native 23.3744 ms vs canonical 322.8305 ms (drift 0.072x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 cold paired native 24.5624 ms vs canonical 6762.5982 ms (drift 0.004x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 warm paired native 1.6392 ms vs canonical 322.8305 ms (drift 0.005x)
- [`CRITICAL`] mvar-pingpong:default llvm_phaseb warm paired native 23.3030 ms vs canonical 0.9225 ms (drift 25.261x)
- [`CRITICAL`] mvar-pingpong:default wasmgc_wasmtime47 warm paired native 0.0072 ms vs canonical 0.9225 ms (drift 0.008x)
- [`CRITICAL`] nqueens:default llvm_phaseb warm paired native 87.2992 ms vs canonical 7.5098 ms (drift 11.625x)
- [`CRITICAL`] rb-tree-map:default llvm_phaseb warm paired native 35.2711 ms vs canonical 3.3271 ms (drift 10.601x)
- [`CRITICAL`] stm-contended-bank:default llvm_phaseb warm paired native 20.8129 ms vs canonical 0.5665 ms (drift 36.739x)
- [`CRITICAL`] tail-sum:int64 llvm_phaseb warm paired native 280.7588 ms vs canonical 3.6073 ms (drift 77.830x)
- [`CRITICAL`] tail-sum:integer-tail llvm_phaseb warm paired native 110.2922 ms vs canonical 8.7292 ms (drift 12.635x)
- [`CRITICAL`] tail-sum:integer-tail wasmgc_wasmtime47 cold paired native 24.3418 ms vs canonical 284.9297 ms (drift 0.085x)
- [`CRITICAL`] tail-sum:integer-tail wasmgc_wasmtime47 warm paired native 0.7216 ms vs canonical 8.7292 ms (drift 0.083x)
- [`CRITICAL`] tak:default llvm_phaseb warm paired native 20.1638 ms vs canonical 0.1402 ms (drift 143.815x)
- [`CRITICAL`] thread-enumerate:default llvm_phaseb cold paired native 26.7458 ms vs canonical 468.3188 ms (drift 0.057x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 cold paired native 25.0632 ms vs canonical 468.3188 ms (drift 0.054x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm paired native 0.6924 ms vs canonical 17.3887 ms (drift 0.040x)
- [`CRITICAL`] thread-ring:default wasmgc_wasmtime47 warm paired native 0.1320 ms vs canonical 2.9361 ms (drift 0.045x)
- [`CRITICAL`] thunk-sieve:default llvm_phaseb warm paired native 35.3511 ms vs canonical 1.5528 ms (drift 22.766x)
- [`CRITICAL`] thunk-sieve:default wasmgc_wasmtime47 warm paired native 37.8972 ms vs canonical 1.5528 ms (drift 24.405x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 cold paired native 28.1602 ms vs canonical 500.4962 ms (drift 0.056x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 warm paired native 1.0956 ms vs canonical 17.8692 ms (drift 0.061x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 cold paired native 30.6310 ms vs canonical 721.3002 ms (drift 0.042x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 warm paired native 1.0952 ms vs canonical 29.9232 ms (drift 0.037x)
- [`WARNING`] bignum-arith-show:sentinel-t22671 clr_net10 cold paired native 19.9470 ms vs canonical 81.2113 ms (drift 0.246x)
- [`WARNING`] bytearray-compare-copy:eq clr_net10 warm paired native 105.7926 ms vs canonical 21.9044 ms (drift 4.830x)
- [`WARNING`] bytearray-compare-copy:first-diff clr_net10 warm paired native 89.2752 ms vs canonical 21.7868 ms (drift 4.098x)
- [`WARNING`] bytearray-compare-copy:last-diff clr_net10 warm paired native 101.7717 ms vs canonical 21.9113 ms (drift 4.645x)
- [`WARNING`] bytestring-builder-binary:default clr_net10 cold paired native 61.0500 ms vs canonical 279.7226 ms (drift 0.218x)
- [`WARNING`] carry-overflow:default wasmgc_wasmtime47 cold paired native 2581.9866 ms vs canonical 343.6612 ms (drift 7.513x)
- [`WARNING`] collatz:default clr_net10 cold paired native 35.8370 ms vs canonical 221.5076 ms (drift 0.162x)
- [`WARNING`] collatz:default llvm_phaseb cold paired native 34.6189 ms vs canonical 221.5076 ms (drift 0.156x)
- [`WARNING`] collatz:default wasmgc_wasmtime47 cold paired native 39.7352 ms vs canonical 221.5076 ms (drift 0.179x)
- [`WARNING`] exception-catch-unwind:sync llvm_phaseb cold paired native 26.7391 ms vs canonical 216.7504 ms (drift 0.123x)
- [`WARNING`] exception-catch-unwind:sync wasmgc_wasmtime47 cold paired native 26.0992 ms vs canonical 216.7504 ms (drift 0.120x)
- [`WARNING`] ffi-downcall-upcall:callback wasmgc_wasmtime47 cold paired native 25.7430 ms vs canonical 104.6299 ms (drift 0.246x)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize clr_net10 warm paired native 0.2508 ms vs canonical 0.0617 ms (drift 4.067x)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize wasmgc_wasmtime47 warm paired native 0.0074 ms vs canonical 0.0617 ms (drift 0.120x)
- [`WARNING`] ffi-downcall-upcall:safe-downcall clr_net10 cold paired native 19.2860 ms vs canonical 82.1617 ms (drift 0.235x)
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall wasmgc_wasmtime47 warm paired native 0.0078 ms vs canonical 0.0614 ms (drift 0.127x)
- [`WARNING`] higher-order-pap:fusion wasmgc_wasmtime47 warm paired native 0.0632 ms vs canonical 0.4472 ms (drift 0.141x)
- [`WARNING`] higher-order-pap:opaque-pap wasmgc_wasmtime47 warm paired native 0.0632 ms vs canonical 0.4109 ms (drift 0.154x)
- [`WARNING`] integer-divmod:default wasmgc_wasmtime47 cold paired native 26.1732 ms vs canonical 115.6122 ms (drift 0.226x)
- [`WARNING`] rb-tree-map:default wasmgc_wasmtime47 cold paired native 25.8096 ms vs canonical 160.5713 ms (drift 0.161x)
- [`WARNING`] rb-tree-map:default wasmgc_wasmtime47 warm paired native 0.4422 ms vs canonical 3.3271 ms (drift 0.133x)
- [`WARNING`] stm-contended-bank:default wasmgc_wasmtime47 warm paired native 0.0988 ms vs canonical 0.5665 ms (drift 0.174x)
- [`WARNING`] tail-sum:int64 clr_net10 cold paired native 20.6705 ms vs canonical 179.0827 ms (drift 0.115x)
- [`WARNING`] tail-sum:int64 clr_net10 warm paired native 0.6725 ms vs canonical 3.6073 ms (drift 0.186x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 cold paired native 24.9300 ms vs canonical 179.0827 ms (drift 0.139x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 warm paired native 0.7216 ms vs canonical 3.6073 ms (drift 0.200x)
- [`WARNING`] thread-ring:default llvm_phaseb cold paired native 28.0863 ms vs canonical 139.3469 ms (drift 0.202x)
- [`WARNING`] thread-ring:default llvm_phaseb warm paired native 23.5605 ms vs canonical 2.9361 ms (drift 8.024x)
- [`WARNING`] thread-ring:default wasmgc_wasmtime47 cold paired native 26.1018 ms vs canonical 139.3469 ms (drift 0.187x)
- [`WARNING`] word-bitops:direct llvm_phaseb warm paired native 140.6231 ms vs canonical 17.8692 ms (drift 7.870x)
- [`WARNING`] word-bitops:wrapper llvm_phaseb cold paired native 152.0976 ms vs canonical 721.3002 ms (drift 0.211x)
- [`WARNING`] word-bitops:wrapper llvm_phaseb warm paired native 140.4211 ms vs canonical 29.9232 ms (drift 4.693x)

### A3

- [`WARNING`] bignum-arith-show:sentinel-t22671 wasmgc_wasmtime47 warm laggard 14.64x (backend warm geomean 0.53x over 39 cells; -> 0.50x at 2.0x, 0.49x at 1.0x)
- [`WARNING`] bignum-arith-show:show graalvm warm laggard 19.36x (backend warm geomean 1.36x over 35 cells; -> 1.27x at 2.0x, 1.25x at 1.0x)
- [`WARNING`] bignum-arith-show:show wasmgc_wasmtime47 warm laggard 12.94x (backend warm geomean 0.53x over 39 cells; -> 0.50x at 2.0x, 0.49x at 1.0x)
- [`WARNING`] exception-catch-unwind:async clr_net10 warm laggard 177.24x (backend warm geomean 0.79x over 39 cells; -> 0.71x at 2.0x, 0.69x at 1.0x)
- [`WARNING`] exception-catch-unwind:async graalvm warm laggard 12.71x (backend warm geomean 1.36x over 35 cells; -> 1.29x at 2.0x, 1.26x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 warm laggard 73.16x (backend warm geomean 0.79x over 39 cells; -> 0.72x at 2.0x, 0.71x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 graalvm warm laggard 10.48x (backend warm geomean 1.36x over 35 cells; -> 1.30x at 2.0x, 1.27x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 temurin warm laggard 11.76x (backend warm geomean 1.28x over 35 cells; -> 1.22x at 2.0x, 1.19x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync graalvm warm laggard 13.06x (backend warm geomean 1.36x over 35 cells; -> 1.29x at 2.0x, 1.26x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync temurin warm laggard 13.27x (backend warm geomean 1.28x over 35 cells; -> 1.21x at 2.0x, 1.19x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync wasmgc_wasmtime47 warm laggard 525.39x (backend warm geomean 0.53x over 39 cells; -> 0.46x at 2.0x, 0.45x at 1.0x)
- [`WARNING`] mvar-pingpong:default clr_net10 warm laggard 48.43x (backend warm geomean 0.79x over 39 cells; -> 0.73x at 2.0x, 0.72x at 1.0x)
- [`WARNING`] thread-ring:default clr_net10 warm laggard 21.25x (backend warm geomean 0.79x over 39 cells; -> 0.74x at 2.0x, 0.73x at 1.0x)
- [`WARNING`] thread-ring:default llvm_phaseb warm laggard 203.84x (backend warm geomean 0.21x over 35 cells; -> 0.18x at 2.0x, 0.18x at 1.0x)

### A4

- [`WARNING`] bignum-arith-show:show GraalVM 19.36x vs Temurin 8.48x (divergence 2.28x)

### A5

- [`WARNING`] addr-scan-copy:default wasmgc_wasmtime47 warm regressed 0.02x -> 0.19x (+767.5%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bignum-arith-show:sentinel-t22671 llvm_phaseb warm regressed 0.75x -> 1.09x (+46.4%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bignum-arith-show:show temurin warm regressed 5.66x -> 8.48x (+50.0%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:copy llvm_phaseb warm regressed 0.18x -> 0.25x (+35.2%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm regressed 0.02x -> 0.06x (+181.2%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:eq llvm_phaseb warm regressed 0.16x -> 0.20x (+26.9%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm regressed 0.02x -> 0.08x (+287.8%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:last-diff llvm_phaseb warm regressed 0.18x -> 0.25x (+40.0%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm regressed 0.02x -> 0.08x (+296.4%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] integer-divmod:default temurin warm regressed 1.77x -> 2.39x (+34.6%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] rb-tree-map:default llvm_phaseb warm regressed 0.24x -> 0.30x (+25.2%) vs 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] thunk-sieve:default wasmgc_wasmtime47 warm regressed 0.00x -> 0.00x (+89.3%) vs 2026-11-23-post-wave36-w29ag-darwin3

### A6

- [`WARNING`] bignum-arith-show:sentinel-t22671 has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no temurin warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] compile-module-graph:default has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] compile-module-graph:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] compile-module-graph:default has no temurin warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave37-darwin4; last: 7.204x @ 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] self-compile-hello:backend has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] self-compile-hello:backend has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] self-compile-hello:backend has no temurin warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] self-compile-hello:source_composite has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] self-compile-hello:source_composite has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4
- [`WARNING`] self-compile-hello:source_composite has no temurin warm ratio on latest snapshot 2026-11-24-post-wave37-darwin4

### A5

- [`INFO`] tail-sum:int64 llvm_phaseb warm dropped 0.04x -> 0.02x (-58.5%) vs 2026-11-23-post-wave36-w29ag-darwin3: confirm a real improvement, not an accidental simplification

### A6

- [`INFO`] graal_nofib_norm_summary is null on latest snapshot 2026-11-24-post-wave37-darwin4 and was never populated
- [`INFO`] graal_nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave37-darwin4 and was never populated

## Method

- `A1` flags any warm/cold ratio `< 0.05x` on any backend (handicapped-oracle / DCE suspect).
- `A2` compares each backend's paired `*_warm_native_ms` / `*_cold_native_ms` against Temurin's canonical `native_warm_ms` / `native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; `CRITICAL` at `>= 10x` / `<= 0.1x`).
- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend with exact geomean leverage at `2.0x` / `1.0x`.
- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / `< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).
- `A5` flags wave-over-wave jumps vs the previous snapshot (`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).
- `A6` flags missing warm ratios on active backends and NoFib speed slots that are `null` on the latest snapshot but populated on an earlier one (with the last-seen value).
