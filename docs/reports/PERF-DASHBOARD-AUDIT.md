# Performance Dashboard Audit (every 100 commits)

_Periodic anomaly & parity pass over `docs/reports/perf-history.json`: flags anything that sticks out or is off. Advisory: counts never fail ingestion; `--enforce-cadence` and `--fail-on-critical` opt into hard gates._

Audited at 2026-11-24T04:32:26Z (HEAD `b5b20d3802ee3ec1ededd9ed675cff181c135989`). Snapshots: `50` (latest `2026-11-24-post-wave38-darwin4`).

## Cadence

| Probe | Commits | Status |
| --- | --- | --- |
| Since snapshot `2026-11-24-post-wave38-darwin4` (`6f008b5b8`) | 10 | `FRESH` |
| Since last audit (`07d4ebf8a89bc75a6102fc2eebaf88ac6a35c7f8`) | 13 | `FRESH` |

Cadence gate: `100` commits (`FRESH` = `< 100` commits since last audit/snapshot, `DUE` = `>= 100`). `--enforce-cadence` exits non-zero when the audit is `DUE`.

## Anomaly counts

| Detector | Findings |
| --- | --- |
| `A1` | 19 |
| `A2` | 106 |
| `A3` | 15 |
| `A4` | 1 |
| `A5` | 61 |
| `A6` | 15 |
| Total | 217 |

| Severity | Findings |
| --- | --- |
| `CRITICAL` | 88 |
| `WARNING` | 97 |
| `INFO` | 32 |

## Findings


### A1

- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb cold ratio 0.018412x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb warm ratio 0.004899x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb cold ratio 0.018006x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb warm ratio 0.001283x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default llvm_phaseb cold ratio 0.018892x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] carry-overflow:default llvm_phaseb warm ratio 0.000000x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] exception-catch-unwind:sync llvm_phaseb warm ratio 0.001387x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] fib:default llvm_phaseb warm ratio 0.000016x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] higher-order-pap:fusion llvm_phaseb warm ratio 0.000006x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] higher-order-pap:opaque-pap llvm_phaseb warm ratio 0.000025x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] integer-divmod:default llvm_phaseb cold ratio 0.016277x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] integer-divmod:default llvm_phaseb warm ratio 0.002265x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] nqueens:default llvm_phaseb warm ratio 0.000001x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:int64 llvm_phaseb cold ratio 0.019027x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:int64 llvm_phaseb warm ratio 0.000001x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tail-sum:integer-tail llvm_phaseb cold ratio 0.043244x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] tak:default llvm_phaseb warm ratio 0.000022x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm ratio 0.046856x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thunk-sieve:default llvm_phaseb warm ratio 0.019952x < 0.05x: possible handicapped-oracle or DCE artifact

### A2

- [`CRITICAL`] addr-scan-copy:default llvm_phaseb cold paired native 28.5224 ms vs canonical 441.0591 ms (drift 0.065x)
- [`CRITICAL`] addr-scan-copy:default llvm_phaseb warm paired native 0.1686 ms vs canonical 14.8235 ms (drift 0.011x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 cold paired native 22.1684 ms vs canonical 441.0591 ms (drift 0.050x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 warm paired native 0.0394 ms vs canonical 14.8235 ms (drift 0.003x)
- [`CRITICAL`] atomic-primops-cas:default wasmgc_wasmtime47 warm paired native 0.0830 ms vs canonical 0.8552 ms (drift 0.097x)
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb cold paired native 1703.2361 ms vs canonical 64.4091 ms (drift 26.444x)
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb warm paired native 1602.6159 ms vs canonical 0.0093 ms (drift 171420.855x)
- [`CRITICAL`] bignum-arith-show:arith wasmgc_wasmtime47 warm paired native 0.3262 ms vs canonical 0.0093 ms (drift 34.891x)
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb cold paired native 1385.8813 ms vs canonical 55.8486 ms (drift 24.815x)
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb warm paired native 1390.8531 ms vs canonical 0.0219 ms (drift 63366.276x)
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb cold paired native 31.8394 ms vs canonical 550.8594 ms (drift 0.058x)
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb warm paired native 0.0027 ms vs canonical 21.8706 ms (drift 0.000x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 cold paired native 23.1604 ms vs canonical 550.8594 ms (drift 0.042x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm paired native 0.0234 ms vs canonical 21.8706 ms (drift 0.001x)
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb cold paired native 30.4846 ms vs canonical 590.0578 ms (drift 0.052x)
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb warm paired native 0.0190 ms vs canonical 21.9044 ms (drift 0.001x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 cold paired native 23.2368 ms vs canonical 590.0578 ms (drift 0.039x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm paired native 0.0142 ms vs canonical 21.9044 ms (drift 0.001x)
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb cold paired native 29.9330 ms vs canonical 551.0275 ms (drift 0.054x)
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb warm paired native 0.0471 ms vs canonical 21.7868 ms (drift 0.002x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 cold paired native 23.5952 ms vs canonical 551.0275 ms (drift 0.043x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm paired native 0.0660 ms vs canonical 21.7868 ms (drift 0.003x)
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb cold paired native 28.0550 ms vs canonical 558.3867 ms (drift 0.050x)
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb warm paired native 0.1202 ms vs canonical 21.9113 ms (drift 0.005x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 cold paired native 24.1868 ms vs canonical 558.3867 ms (drift 0.043x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm paired native 0.0660 ms vs canonical 21.9113 ms (drift 0.003x)
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 cold paired native 20.9850 ms vs canonical 279.7226 ms (drift 0.075x)
- [`CRITICAL`] carry-overflow:default clr_net10 cold paired native 34.1600 ms vs canonical 343.6612 ms (drift 0.099x)
- [`CRITICAL`] carry-overflow:default llvm_phaseb warm paired native 1712.5683 ms vs canonical 10.2805 ms (drift 166.584x)
- [`CRITICAL`] carry-overflow:default wasmgc_wasmtime47 cold paired native 21.8176 ms vs canonical 343.6612 ms (drift 0.063x)
- [`CRITICAL`] exception-catch-unwind:async wasmgc_wasmtime47 warm paired native 0.0036 ms vs canonical 0.7505 ms (drift 0.005x)
- [`CRITICAL`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm paired native 0.0166 ms vs canonical 1.4152 ms (drift 0.012x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 cold paired native 20.1740 ms vs canonical 216.7504 ms (drift 0.093x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 warm paired native 0.4091 ms vs canonical 5.6368 ms (drift 0.073x)
- [`CRITICAL`] exception-catch-unwind:sync llvm_phaseb warm paired native 0.0288 ms vs canonical 5.6368 ms (drift 0.005x)
- [`CRITICAL`] exception-catch-unwind:sync wasmgc_wasmtime47 cold paired native 21.3408 ms vs canonical 216.7504 ms (drift 0.098x)
- [`CRITICAL`] exception-catch-unwind:sync wasmgc_wasmtime47 warm paired native 0.3662 ms vs canonical 5.6368 ms (drift 0.065x)
- [`CRITICAL`] ffi-downcall-upcall:callback llvm_phaseb warm paired native 0.0156 ms vs canonical 1.7178 ms (drift 0.009x)
- [`CRITICAL`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm paired native 0.0192 ms vs canonical 1.7178 ms (drift 0.011x)
- [`CRITICAL`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm paired native 0.0001 ms vs canonical 0.0617 ms (drift 0.002x)
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm paired native 0.0234 ms vs canonical 0.7821 ms (drift 0.030x)
- [`CRITICAL`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm paired native 2.5868 ms vs canonical 0.0614 ms (drift 42.127x)
- [`CRITICAL`] higher-order-pap:fusion clr_net10 warm paired native 0.0323 ms vs canonical 0.4472 ms (drift 0.072x)
- [`CRITICAL`] higher-order-pap:fusion llvm_phaseb warm paired native 12.9404 ms vs canonical 0.4472 ms (drift 28.935x)
- [`CRITICAL`] higher-order-pap:opaque-pap clr_net10 warm paired native 0.0323 ms vs canonical 0.4109 ms (drift 0.079x)
- [`CRITICAL`] integer-divmod:default llvm_phaseb cold paired native 1643.8979 ms vs canonical 115.6122 ms (drift 14.219x)
- [`CRITICAL`] integer-divmod:default llvm_phaseb warm paired native 1449.6533 ms vs canonical 1.5752 ms (drift 920.315x)
- [`CRITICAL`] json-parse-render:default clr_net10 cold paired native 336.3535 ms vs canonical 6762.5982 ms (drift 0.050x)
- [`CRITICAL`] json-parse-render:default clr_net10 warm paired native 28.0908 ms vs canonical 322.8305 ms (drift 0.087x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb cold paired native 31.5305 ms vs canonical 6762.5982 ms (drift 0.005x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb warm paired native 0.0162 ms vs canonical 322.8305 ms (drift 0.000x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 cold paired native 20.3400 ms vs canonical 6762.5982 ms (drift 0.003x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 warm paired native 0.6162 ms vs canonical 322.8305 ms (drift 0.002x)
- [`CRITICAL`] mvar-pingpong:default wasmgc_wasmtime47 warm paired native 0.0178 ms vs canonical 0.9225 ms (drift 0.019x)
- [`CRITICAL`] tail-sum:int64 llvm_phaseb warm paired native 129.2902 ms vs canonical 3.6073 ms (drift 35.841x)
- [`CRITICAL`] tail-sum:integer-tail wasmgc_wasmtime47 cold paired native 19.6744 ms vs canonical 284.9297 ms (drift 0.069x)
- [`CRITICAL`] tak:default llvm_phaseb warm paired native 3.6790 ms vs canonical 0.1402 ms (drift 26.240x)
- [`CRITICAL`] thread-enumerate:default llvm_phaseb cold paired native 29.6242 ms vs canonical 468.3188 ms (drift 0.063x)
- [`CRITICAL`] thread-enumerate:default llvm_phaseb warm paired native 0.2365 ms vs canonical 17.3887 ms (drift 0.014x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 cold paired native 18.5396 ms vs canonical 468.3188 ms (drift 0.040x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm paired native 0.6166 ms vs canonical 17.3887 ms (drift 0.035x)
- [`CRITICAL`] thread-ring:default llvm_phaseb warm paired native 0.2380 ms vs canonical 2.9361 ms (drift 0.081x)
- [`CRITICAL`] thread-ring:default wasmgc_wasmtime47 warm paired native 0.2314 ms vs canonical 2.9361 ms (drift 0.079x)
- [`CRITICAL`] thunk-sieve:default llvm_phaseb warm paired native 23.0032 ms vs canonical 1.5528 ms (drift 14.814x)
- [`CRITICAL`] thunk-sieve:default wasmgc_wasmtime47 warm paired native 29.8958 ms vs canonical 1.5528 ms (drift 19.253x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 cold paired native 19.7484 ms vs canonical 500.4962 ms (drift 0.039x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 warm paired native 0.9880 ms vs canonical 17.8692 ms (drift 0.055x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 cold paired native 18.4472 ms vs canonical 721.3002 ms (drift 0.026x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 warm paired native 0.9824 ms vs canonical 29.9232 ms (drift 0.033x)
- [`WARNING`] atomic-primops-cas:default wasmgc_wasmtime47 cold paired native 20.4712 ms vs canonical 90.6453 ms (drift 0.226x)
- [`WARNING`] bignum-arith-show:sentinel-t22671 clr_net10 cold paired native 20.1350 ms vs canonical 81.2113 ms (drift 0.248x)
- [`WARNING`] bignum-arith-show:sentinel-t22671 wasmgc_wasmtime47 cold paired native 18.8840 ms vs canonical 81.2113 ms (drift 0.233x)
- [`WARNING`] bignum-arith-show:show wasmgc_wasmtime47 warm paired native 0.1734 ms vs canonical 0.0219 ms (drift 7.900x)
- [`WARNING`] bytestring-builder-binary:default clr_net10 cold paired native 60.6130 ms vs canonical 279.7226 ms (drift 0.217x)
- [`WARNING`] bytestring-builder-binary:default llvm_phaseb cold paired native 29.9605 ms vs canonical 279.7226 ms (drift 0.107x)
- [`WARNING`] bytestring-builder-binary:default wasmgc_wasmtime47 warm paired native 0.7872 ms vs canonical 7.6984 ms (drift 0.102x)
- [`WARNING`] carry-overflow:default clr_net10 warm paired native 1.1356 ms vs canonical 10.2805 ms (drift 0.110x)
- [`WARNING`] carry-overflow:default wasmgc_wasmtime47 warm paired native 1.2140 ms vs canonical 10.2805 ms (drift 0.118x)
- [`WARNING`] collatz:default clr_net10 cold paired native 35.1075 ms vs canonical 221.5076 ms (drift 0.158x)
- [`WARNING`] collatz:default llvm_phaseb cold paired native 33.7083 ms vs canonical 221.5076 ms (drift 0.152x)
- [`WARNING`] collatz:default wasmgc_wasmtime47 cold paired native 34.7652 ms vs canonical 221.5076 ms (drift 0.157x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 cold paired native 19.1795 ms vs canonical 81.1648 ms (drift 0.236x)
- [`WARNING`] exception-catch-unwind:sync llvm_phaseb cold paired native 31.8340 ms vs canonical 216.7504 ms (drift 0.147x)
- [`WARNING`] ffi-downcall-upcall:callback wasmgc_wasmtime47 cold paired native 23.6344 ms vs canonical 104.6299 ms (drift 0.226x)
- [`WARNING`] ffi-downcall-upcall:safe-downcall clr_net10 cold paired native 20.2120 ms vs canonical 82.1617 ms (drift 0.246x)
- [`WARNING`] fib:default llvm_phaseb warm paired native 5.0140 ms vs canonical 1.2494 ms (drift 4.013x)
- [`WARNING`] fib:default wasmgc_wasmtime47 cold paired native 20.4942 ms vs canonical 101.9627 ms (drift 0.201x)
- [`WARNING`] higher-order-pap:opaque-pap llvm_phaseb warm paired native 3.2364 ms vs canonical 0.4109 ms (drift 7.876x)
- [`WARNING`] higher-order-pap:opaque-pap wasmgc_wasmtime47 warm paired native 0.0972 ms vs canonical 0.4109 ms (drift 0.237x)
- [`WARNING`] integer-divmod:default wasmgc_wasmtime47 cold paired native 19.7408 ms vs canonical 115.6122 ms (drift 0.171x)
- [`WARNING`] mvar-pingpong:default clr_net10 cold paired native 17.4130 ms vs canonical 91.5132 ms (drift 0.190x)
- [`WARNING`] nqueens:default llvm_phaseb warm paired native 33.0683 ms vs canonical 7.5098 ms (drift 4.403x)
- [`WARNING`] nqueens:default wasmgc_wasmtime47 cold paired native 64.9654 ms vs canonical 279.8454 ms (drift 0.232x)
- [`WARNING`] rb-tree-map:default llvm_phaseb warm paired native 15.1190 ms vs canonical 3.3271 ms (drift 4.544x)
- [`WARNING`] rb-tree-map:default wasmgc_wasmtime47 cold paired native 20.5764 ms vs canonical 160.5713 ms (drift 0.128x)
- [`WARNING`] stm-contended-bank:default llvm_phaseb warm paired native 0.0882 ms vs canonical 0.5665 ms (drift 0.156x)
- [`WARNING`] stm-contended-bank:default wasmgc_wasmtime47 warm paired native 0.0988 ms vs canonical 0.5665 ms (drift 0.174x)
- [`WARNING`] tail-sum:int64 clr_net10 cold paired native 20.0540 ms vs canonical 179.0827 ms (drift 0.112x)
- [`WARNING`] tail-sum:int64 clr_net10 warm paired native 0.6494 ms vs canonical 3.6073 ms (drift 0.180x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 cold paired native 18.8148 ms vs canonical 179.0827 ms (drift 0.105x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 warm paired native 0.6460 ms vs canonical 3.6073 ms (drift 0.179x)
- [`WARNING`] tail-sum:integer-tail llvm_phaseb warm paired native 48.4904 ms vs canonical 8.7292 ms (drift 5.555x)
- [`WARNING`] tail-sum:integer-tail wasmgc_wasmtime47 warm paired native 1.0784 ms vs canonical 8.7292 ms (drift 0.124x)
- [`WARNING`] thread-ring:default llvm_phaseb cold paired native 28.8466 ms vs canonical 139.3469 ms (drift 0.207x)
- [`WARNING`] thread-ring:default wasmgc_wasmtime47 cold paired native 21.1538 ms vs canonical 139.3469 ms (drift 0.152x)
- [`WARNING`] word-bitops:wrapper llvm_phaseb cold paired native 153.8544 ms vs canonical 721.3002 ms (drift 0.213x)

### A3

- [`WARNING`] bignum-arith-show:sentinel-t22671 wasmgc_wasmtime47 warm laggard 11.82x (backend warm geomean 0.46x over 39 cells; -> 0.44x at 2.0x, 0.44x at 1.0x)
- [`WARNING`] bignum-arith-show:show graalvm warm laggard 15.66x (backend warm geomean 1.34x over 35 cells; -> 1.26x at 2.0x, 1.23x at 1.0x)
- [`WARNING`] bytearray-compare-copy:copy llvm_phaseb warm laggard 16.26x (backend warm geomean 0.06x over 35 cells; -> 0.05x at 2.0x, 0.05x at 1.0x)
- [`WARNING`] exception-catch-unwind:async clr_net10 warm laggard 164.92x (backend warm geomean 1.12x over 39 cells; -> 1.00x at 2.0x, 0.98x at 1.0x)
- [`WARNING`] exception-catch-unwind:async graalvm warm laggard 13.81x (backend warm geomean 1.34x over 35 cells; -> 1.26x at 2.0x, 1.24x at 1.0x)
- [`WARNING`] exception-catch-unwind:async llvm_phaseb warm laggard 17.65x (backend warm geomean 0.06x over 35 cells; -> 0.05x at 2.0x, 0.05x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 warm laggard 107.08x (backend warm geomean 1.12x over 39 cells; -> 1.01x at 2.0x, 1.00x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 graalvm warm laggard 12.13x (backend warm geomean 1.34x over 35 cells; -> 1.27x at 2.0x, 1.24x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 temurin warm laggard 11.47x (backend warm geomean 1.27x over 35 cells; -> 1.21x at 2.0x, 1.19x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync graalvm warm laggard 13.82x (backend warm geomean 1.34x over 35 cells; -> 1.26x at 2.0x, 1.24x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync temurin warm laggard 13.80x (backend warm geomean 1.27x over 35 cells; -> 1.21x at 2.0x, 1.18x at 1.0x)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm laggard 804.67x (backend warm geomean 0.06x over 35 cells; -> 0.05x at 2.0x, 0.05x at 1.0x)
- [`WARNING`] mvar-pingpong:default clr_net10 warm laggard 49.80x (backend warm geomean 1.12x over 39 cells; -> 1.03x at 2.0x, 1.02x at 1.0x)
- [`WARNING`] thread-ring:default clr_net10 warm laggard 21.44x (backend warm geomean 1.12x over 39 cells; -> 1.06x at 2.0x, 1.04x at 1.0x)
- [`WARNING`] thread-ring:default llvm_phaseb warm laggard 48.28x (backend warm geomean 0.06x over 35 cells; -> 0.05x at 2.0x, 0.05x at 1.0x)

### A5

- [`WARNING`] addr-scan-copy:default llvm_phaseb warm regressed 0.23x -> 0.69x (+196.0%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] atomic-primops-cas:default llvm_phaseb warm regressed 0.33x -> 0.51x (+58.0%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:copy clr_net10 warm regressed 0.34x -> 0.83x (+143.5%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:copy llvm_phaseb warm regressed 0.25x -> 16.26x (+6534.8%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm regressed 0.06x -> 0.20x (+233.4%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:eq clr_net10 warm regressed 0.14x -> 0.72x (+416.7%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:eq llvm_phaseb warm regressed 0.20x -> 7.43x (+3542.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm regressed 0.08x -> 0.45x (+481.8%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:first-diff clr_net10 warm regressed 0.13x -> 0.58x (+342.2%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:first-diff llvm_phaseb warm regressed 0.22x -> 2.64x (+1099.9%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff clr_net10 warm regressed 0.14x -> 0.72x (+401.2%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff llvm_phaseb warm regressed 0.25x -> 1.03x (+303.1%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] bytestring-builder-binary:default wasmgc_wasmtime47 warm regressed 0.00x -> 0.25x (+331751.4%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] carry-overflow:default clr_net10 warm regressed 0.01x -> 0.29x (+1895.0%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] carry-overflow:default wasmgc_wasmtime47 warm regressed 0.01x -> 1.34x (+23139.7%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] collatz:default llvm_phaseb warm regressed 0.37x -> 0.60x (+61.1%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] exception-catch-unwind:async llvm_phaseb warm regressed 0.82x -> 17.65x (+2043.9%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 warm regressed 73.16x -> 107.08x (+46.4%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] ffi-downcall-upcall:callback llvm_phaseb warm regressed 0.23x -> 4.46x (+1857.1%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm regressed 0.24x -> 804.67x (+336747.2%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall graalvm warm regressed 0.24x -> 0.31x (+31.6%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall llvm_phaseb warm regressed 0.57x -> 1.95x (+243.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm regressed 0.56x -> 1.95x (+245.0%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] json-parse-render:default clr_net10 warm regressed 0.05x -> 0.36x (+576.6%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] json-parse-render:default llvm_phaseb warm regressed 0.20x -> 4.04x (+1891.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] json-parse-render:default wasmgc_wasmtime47 warm regressed 0.06x -> 0.15x (+159.9%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] mvar-pingpong:default llvm_phaseb warm regressed 0.24x -> 6.85x (+2750.5%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] stm-contended-bank:default llvm_phaseb warm regressed 0.25x -> 1.09x (+339.9%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] tail-sum:int64 clr_net10 warm regressed 0.54x -> 0.71x (+32.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] tail-sum:integer-tail clr_net10 warm regressed 0.06x -> 1.46x (+2476.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] tail-sum:integer-tail llvm_phaseb warm regressed 0.05x -> 0.13x (+164.3%) vs 2026-11-24-post-wave37-darwin4
- [`WARNING`] thunk-sieve:default wasmgc_wasmtime47 warm regressed 0.00x -> 0.06x (+2701.0%) vs 2026-11-24-post-wave37-darwin4

### A6

- [`WARNING`] bignum-arith-show:sentinel-t22671 has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no temurin warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] compile-module-graph:default has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] compile-module-graph:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] compile-module-graph:default has no temurin warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave38-darwin4; last: 7.204x @ 2026-11-23-post-wave36-w29ag-darwin3
- [`WARNING`] self-compile-hello:backend has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:backend has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:backend has no temurin warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:source_composite has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:source_composite has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:source_composite has no temurin warm ratio on latest snapshot 2026-11-24-post-wave38-darwin4

### A4

- [`INFO`] bignum-arith-show:show GraalVM 15.66x vs Temurin 8.78x (divergence 1.78x)

### A5

- [`INFO`] atomic-primops-cas:default wasmgc_wasmtime47 warm dropped 1.18x -> 0.33x (-71.7%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bignum-arith-show:arith llvm_phaseb warm dropped 0.01x -> 0.00x (-55.2%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bignum-arith-show:show llvm_phaseb warm dropped 0.01x -> 0.00x (-81.8%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bignum-arith-show:show wasmgc_wasmtime47 warm dropped 12.94x -> 3.98x (-69.2%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytestring-builder-binary:default llvm_phaseb warm dropped 0.26x -> 0.05x (-79.4%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] carry-overflow:default llvm_phaseb warm dropped 0.01x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] compile-module-graph:default wasmgc_wasmtime47 warm dropped 1.74x -> 0.64x (-63.3%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:async wasmgc_wasmtime47 warm dropped 1.81x -> 0.27x (-85.3%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm dropped 7.38x -> 2.44x (-67.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:sync llvm_phaseb warm dropped 0.23x -> 0.00x (-99.4%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:sync wasmgc_wasmtime47 warm dropped 525.39x -> 1.96x (-99.6%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm dropped 1.91x -> 0.71x (-62.7%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:foreignptr-finalize wasmgc_wasmtime47 warm dropped 0.95x -> 0.29x (-69.3%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm dropped 7.31x -> 0.92x (-87.4%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] ffi-downcall-upcall:unsafe-downcall wasmgc_wasmtime47 warm dropped 1.49x -> 0.38x (-74.5%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] fib:default llvm_phaseb warm dropped 0.34x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:fusion llvm_phaseb warm dropped 0.17x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:fusion wasmgc_wasmtime47 warm dropped 0.72x -> 0.26x (-64.5%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] higher-order-pap:opaque-pap llvm_phaseb warm dropped 0.21x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] integer-divmod:default llvm_phaseb warm dropped 0.01x -> 0.00x (-54.8%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] mvar-pingpong:default wasmgc_wasmtime47 warm dropped 2.44x -> 0.34x (-86.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] nqueens:default llvm_phaseb warm dropped 0.09x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] rb-tree-map:default wasmgc_wasmtime47 warm dropped 9.88x -> 4.16x (-57.8%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tail-sum:int64 llvm_phaseb warm dropped 0.02x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tak:default llvm_phaseb warm dropped 0.29x -> 0.00x (-100.0%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] tak:default wasmgc_wasmtime47 warm dropped 1.83x -> 0.62x (-65.8%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-enumerate:default wasmgc_wasmtime47 warm dropped 0.11x -> 0.05x (-58.7%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thread-ring:default llvm_phaseb warm dropped 203.84x -> 48.28x (-76.3%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] thunk-sieve:default llvm_phaseb warm dropped 0.17x -> 0.02x (-88.2%) vs 2026-11-24-post-wave37-darwin4: confirm a real improvement, not an accidental simplification

### A6

- [`INFO`] graal_nofib_norm_summary is null on latest snapshot 2026-11-24-post-wave38-darwin4 and was never populated
- [`INFO`] graal_nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave38-darwin4 and was never populated

## Method

- `A1` flags any warm/cold ratio `< 0.05x` on any backend (handicapped-oracle / DCE suspect).
- `A2` compares each backend's paired `*_warm_native_ms` / `*_cold_native_ms` against Temurin's canonical `native_warm_ms` / `native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; `CRITICAL` at `>= 10x` / `<= 0.1x`).
- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend with exact geomean leverage at `2.0x` / `1.0x`.
- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / `< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).
- `A5` flags wave-over-wave jumps vs the previous snapshot (`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).
- `A6` flags missing warm ratios on active backends and NoFib speed slots that are `null` on the latest snapshot but populated on an earlier one (with the last-seen value).
