# JVM/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(JVM/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

## Snapshots

| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | Warm geomean | log10 | Cold geomean |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | 2026-11-09T00:00:00Z | `d860ad7db` | Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign) | 33 | 67.9x | 1.832 | 40.1x |
| `2026-11-10-post-wave2` | 2026-11-10T00:46:07Z | `000ccf3c7` | Post-Wave-1+2 master (WT-1A/1B/1C/2/LOCAL-LOOPS/6) | 33 | 56.8x | 1.754 | 26.8x |
| `2026-11-10-post-wave3` | 2026-11-11T03:39:35Z | `a8f18c6ca` | Post-Wave-3 master (W3-1..W3-7) | 33 | 48.3x | 1.684 | 37.4x |
| `2026-11-11-post-wave4` | 2026-11-11T07:40:14Z | `7d2f20860` | Post-Wave-4 (W4-1 direct call + W4-2b BigNat + W4-3 ByteArray + W4-6 MVar/Scheduler + nofib 112/118) | 33 | 50.3x | 1.702 | 33.2x |
| `2026-11-11-post-wave5` | 2026-11-11T15:29:01Z | `9ab3a14d0` | Post-Wave-5 (W5-1 -O2 closures + W5-2 44 BigNat intrinsics + W5-3 census/unwind + W5-4 nofib 114/118) | 33 | 51.0x | 1.708 | 35.4x |

## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708]
    line [1.603, 1.428, 1.572, 1.521, 1.548]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 51.0x (1.33x ratio improvement, log10 Δ -0.124). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-11-post-wave5` @ `9ab3a14d0`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||--------------------------------------------○---●------|     526x →     836x (ratio gain 0.63x, JVM time 0.84x)
thread-enumerate:default           ||---------------------------------------------●--○------|     862x →     546x (ratio gain 1.58x, JVM time 1.19x)
exception-catch-unwind:cancel-O0   ||------------------------------------------●--○---------|     604x →     375x (ratio gain 1.61x, JVM time 2.60x)
bignum-arith-show:show             ||-----------------------------------○-----●-------------|     145x →     330x (ratio gain 0.44x, JVM time 1.34x)
exception-catch-unwind:async       ||-----------------------------------------●○------------|     399x →     317x (ratio gain 1.26x, JVM time 1.60x)
exception-catch-unwind:sync        ||-----------------------------○----●--------------------|    60.9x →     120x (ratio gain 0.51x, JVM time 1.30x)
ffi-downcall-upcall:foreignptr-finalize ||---------------------------------●---------○-----------|     413x →     111x (ratio gain 3.73x, JVM time 3.79x)
ffi-downcall-upcall:unsafe-downcall ||--------------------------------●---------○------------|     373x →    92.8x (ratio gain 4.02x, JVM time 7.30x)
stm-contended-bank:default         ||-----------------------------○●------------------------|    63.6x →    72.1x (ratio gain 0.88x, JVM time 1.13x)
integer-divmod:default             ||----------------------------●--○-----------------------|    79.9x →    56.7x (ratio gain 1.41x, JVM time 2.40x)
thunk-sieve:default                ||----------------------------●-○------------------------|    70.5x →    54.5x (ratio gain 1.29x, JVM time 1.24x)
tail-sum:integer-tail              ||------------------------○--●---------------------------|    33.4x →    49.2x (ratio gain 0.68x, JVM time 1.67x)
bytearray-compare-copy:copy        ||--------------------------◉----------------------------|    43.2x →    43.0x (ratio gain 1.01x, JVM time 1.85x)
bytearray-compare-copy:last-diff   ||--------------------------◉----------------------------|    40.1x →    41.9x (ratio gain 0.96x, JVM time 2.30x)
word-bitops:wrapper                ||--------------------------●-○--------------------------|    53.9x →    40.7x (ratio gain 1.32x, JVM time 1.77x)
bytearray-compare-copy:first-diff  ||-------------------------○●----------------------------|    34.6x →    40.6x (ratio gain 0.85x, JVM time 2.98x)
bytearray-compare-copy:eq          ||--------------------------●-------○--------------------|     123x →    39.9x (ratio gain 3.09x, JVM time 3.57x)
carry-overflow:default             ||-------------------------●-○---------------------------|    48.0x →    37.2x (ratio gain 1.29x, JVM time 3.15x)
tak:default                        ||-------------------------●---○-------------------------|    60.7x →    36.8x (ratio gain 1.65x, JVM time 2.14x)
bytestring-builder-binary:default  ||-------------------------●---○-------------------------|    61.4x →    35.7x (ratio gain 1.72x, JVM time 2.20x)
word-bitops:direct                 ||------------------------●-○----------------------------|    39.3x →    33.8x (ratio gain 1.16x, JVM time 1.31x)
higher-order-pap:opaque-pap        ||------------------------●------○-----------------------|    79.3x →    31.6x (ratio gain 2.51x, JVM time 1.63x)
json-parse-render:default          ||-----------------------●--○----------------------------|    41.2x →    27.2x (ratio gain 1.51x, JVM time 2.11x)
addr-scan-copy:default             ||-----------------------●--○----------------------------|    41.1x →    26.1x (ratio gain 1.57x, JVM time 1.69x)
rb-tree-map:default                ||---------------------○-●-------------------------------|    20.0x →    26.0x (ratio gain 0.77x, JVM time 1.74x)
higher-order-pap:fusion            ||----------------------●---○----------------------------|    41.2x →    25.1x (ratio gain 1.64x, JVM time 1.69x)
tail-sum:int64                     ||----------------------●-○------------------------------|    29.9x →    25.0x (ratio gain 1.20x, JVM time 2.06x)
atomic-primops-cas:default         ||----------------------●○-------------------------------|    29.4x →    22.4x (ratio gain 1.31x, JVM time 1.06x)
ffi-downcall-upcall:safe-downcall  ||---------------------●---------○-----------------------|    85.4x →    19.6x (ratio gain 4.37x, JVM time 6.63x)
fib:default                        ||-------------------●--○--------------------------------|    25.3x →    15.9x (ratio gain 1.60x, JVM time 1.94x)
nqueens:default                    ||-------------------●--○--------------------------------|    22.8x →    15.2x (ratio gain 1.50x, JVM time 3.10x)
ffi-downcall-upcall:callback       ||------------------◉------------------------------------|    13.0x →    14.2x (ratio gain 0.92x, JVM time 1.70x)
collatz:default                    ||---------------◉---------------------------------------|    9.10x →    8.77x (ratio gain 1.04x, JVM time 1.00x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-11-post-wave5"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" 0 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.416, 1.351, 2.922, 2.518, 1.634, 1.601, 1.608, 1.622, 1.552, 1.570, 0.943, 2.500, 2.574, 2.080, 1.152, 2.044, 1.291, 1.967, 1.200, 1.399, 1.500, 1.753, 1.435, 1.182, 1.415, 1.858, 1.397, 1.692, 1.566, 2.737, 1.736, 1.529, 1.610]
```

_Unpaired/unresolved cells excluded from the chart (4): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.181 | 3.55 | 19.6x | 4.37x | 6.63x | -0.640 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.036 | 3.36 | 92.8x | 4.02x | 7.30x | -0.605 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.036 | 3.99 | 111x | 3.73x | 3.79x | -0.572 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 17.33 | 691.3 | 39.9x | 3.09x | 3.57x | -0.490 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.540 | 16.78 | 31.6x | 2.51x | 1.63x | -0.400 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.28 | 259.7 | 35.7x | 1.72x | 2.20x | -0.236 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.058 | 2.13 | 36.8x | 1.65x | 2.14x | -0.217 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.248 | 6.21 | 25.1x | 1.64x | 1.69x | -0.216 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 0.910 | 341.4 | 375x | 1.61x | 2.60x | -0.207 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 0.575 | 9.10 | 15.9x | 1.60x | 1.94x | -0.203 |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 8.36 | 4,561.1 | 546x | 1.58x | 1.19x | -0.198 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 13.45 | 350.7 | 26.1x | 1.57x | 1.69x | -0.197 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 270.1 | 7,354.3 | 27.2x | 1.51x | 2.11x | -0.180 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 5.26 | 80.08 | 15.2x | 1.50x | 3.10x | -0.175 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.00 | 56.68 | 56.7x | 1.41x | 2.40x | -0.149 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 26.16 | 1,065.0 | 40.7x | 1.32x | 1.77x | -0.121 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 1.13 | 25.27 | 22.4x | 1.31x | 1.06x | -0.117 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.06 | 57.96 | 54.5x | 1.29x | 1.24x | -0.111 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 8.31 | 309.4 | 37.2x | 1.29x | 3.15x | -0.111 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.546 | 170.4 | 317x | 1.26x | 1.60x | -0.100 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 2.42 | 60.71 | 25.0x | 1.20x | 2.06x | -0.078 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.90 | 604.7 | 33.8x | 1.16x | 1.31x | -0.066 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 3.15 | 27.59 | 8.77x | 1.04x | 1.00x | -0.016 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 16.74 | 722.7 | 43.0x | 1.01x | 1.85x | -0.002 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 16.31 | 683.3 | 41.9x | 0.96x | 2.30x | +0.019 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.06 | 15.00 | 14.2x | 0.92x | 1.70x | +0.037 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.295 | 21.47 | 72.1x | 0.88x | 1.13x | +0.054 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 17.05 | 692.0 | 40.6x | 0.85x | 2.98x | +0.069 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 2.42 | 62.96 | 26.0x | 0.77x | 1.74x | +0.113 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 5.78 | 284.7 | 49.2x | 0.68x | 1.67x | +0.169 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.005 | 4.26 | 836x | 0.63x | 0.84x | +0.201 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 4.04 | 486.3 | 120x | 0.51x | 1.30x | +0.296 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.013 | 4.38 | 330x | 0.44x | 1.34x | +0.358 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |

## nofib log-scale summary (`2026-11-09-pre-wave1`)

101/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **12.7x** (log10 1.105); p10 7.85x, p50 13.4x, p90 19.4x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 13.5x |
| shootout | 12.3x |
| spectral | 12.9x |

Slowest: `eff/VS` (real) at 42.3x; fastest: `eff/S` (real) at 4.25x.

## nofib log-scale summary (`2026-11-10-post-wave3`)

106/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **13.1x** (log10 1.119); p10 7.86x, p50 13.5x, p90 20.6x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 14.4x |
| shootout | 14.2x |
| spectral | 13.0x |

Slowest: `eff/VS` (real) at 42.3x; fastest: `eff/S` (real) at 4.25x.

## nofib log-scale summary (`2026-11-11-post-wave4`)

112/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **14.3x** (log10 1.154); p10 7.88x, p50 13.6x, p90 27.6x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 17.2x |
| shootout | 21.6x |
| spectral | 13.0x |

Slowest: `fasta` (shootout) at 273x; fastest: `eff/S` (real) at 4.25x.

## nofib log-scale summary (`2026-11-11-post-wave5`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **13.7x** (log10 1.137); p10 7.86x, p50 13.6x, p90 27.5x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 15.9x |
| shootout | 14.1x |
| spectral | 13.3x |

Slowest: `symalg` (real) at 80.4x; fastest: `maillist` (real) at 1.22x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
