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
| `2026-11-12-post-wave5-darwin3` | 2026-11-12T06:00:00Z | `9ab3a14d0` | Post-Wave-5 silent host (darwin-3: baseline re-measure @ 9ab3a14d0) | 35 | 24.7x | 1.393 | 19.2x |
| `2026-11-12-post-wave6-darwin3` | 2026-11-12T06:30:00Z | `a92d4580f` | Post-Wave-6 silent host (darwin-3: flat thunks + BigNat/Show + FFI/STM) | 35 | 24.7x | 1.393 | 20.0x |
| `2026-11-12-post-wave7-darwin3` | 2026-11-12T07:00:00Z | `54a43b33a` | Post-Wave-7 silent host (darwin-3: boot refresh + Con1/Con2 + STM/MVar + ByteArray/Addr) | 35 | 18.6x | 1.269 | 17.7x |
| `2026-11-12-post-wave8-darwin3` | 2026-11-12T08:00:00Z | `123316378` | Post-Wave-8 silent host (darwin-3: O(1) ThrowToWaitIndex + unboxed IS/NS + proven-WHNF/Thunk + FFI DowncallPlan) | 35 | 16.5x | 1.217 | 18.0x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5", "2026-11-12-post-wave5-darwin3", "2026-11-12-post-wave6-darwin3", "2026-11-12-post-wave7-darwin3", "2026-11-12-post-wave8-darwin3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 16.5x (4.12x ratio improvement, log10 Δ -0.615). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-12-post-wave8-darwin3` @ `123316378`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||----------------------------------●---------○----------|     526x →     122x (ratio gain 4.30x, JVM time 2.62x)
thread-enumerate:default           ||----------------------------------●-------------○------|     862x →     122x (ratio gain 7.06x, JVM time 1.94x)
higher-order-pap:opaque-pap        ||------------------------●------○-----------------------|    79.3x →    33.4x (ratio gain 2.37x, JVM time 2.51x)
bytearray-compare-copy:last-diff   ||------------------------●-○----------------------------|    40.1x →    33.4x (ratio gain 1.20x, JVM time 1.95x)
bytearray-compare-copy:first-diff  ||------------------------●○-----------------------------|    34.6x →    32.1x (ratio gain 1.08x, JVM time 2.83x)
bignum-arith-show:show             ||------------------------●----------○-------------------|     145x →    31.2x (ratio gain 4.64x, JVM time 7.26x)
bytearray-compare-copy:eq          ||------------------------●---------○--------------------|     123x →    31.2x (ratio gain 3.95x, JVM time 3.40x)
bytearray-compare-copy:copy        ||------------------------●-○----------------------------|    43.2x →    30.3x (ratio gain 1.43x, JVM time 1.86x)
exception-catch-unwind:async       ||-----------------------●------------------○------------|     399x →    29.4x (ratio gain 13.53x, JVM time 14.02x)
addr-scan-copy:default             ||-----------------------●--○----------------------------|    41.1x →    25.8x (ratio gain 1.59x, JVM time 1.34x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    25.4x (ratio gain 2.39x, JVM time 4.08x)
exception-catch-unwind:cancel-O0   ||----------------------●----------------------○---------|     604x →    24.4x (ratio gain 24.71x, JVM time 31.07x)
tak:default                        ||---------------------●-------○-------------------------|    60.7x →    21.8x (ratio gain 2.78x, JVM time 1.32x)
mvar-pingpong:default              ||---------------------●---------------------------------|      n/a →    19.9x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:foreignptr-finalize ||--------------------●----------------------○-----------|     413x →    19.0x (ratio gain 21.78x, JVM time 11.05x)
thunk-sieve:default                ||--------------------●---------○------------------------|    70.5x →    18.3x (ratio gain 3.86x, JVM time 3.08x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    18.3x (ratio gain 3.36x, JVM time 3.64x)
ffi-downcall-upcall:unsafe-downcall ||-------------------●----------------------○------------|     373x →    16.9x (ratio gain 22.07x, JVM time 18.81x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    15.9x (ratio gain 3.38x, JVM time 3.69x)
integer-divmod:default             ||-------------------●-----------○-----------------------|    79.9x →    15.9x (ratio gain 5.03x, JVM time 6.26x)
tail-sum:integer-tail              ||-------------------●----○------------------------------|    33.4x →    15.0x (ratio gain 2.23x, JVM time 3.37x)
higher-order-pap:fusion            ||------------------●-------○----------------------------|    41.2x →    14.2x (ratio gain 2.90x, JVM time 2.01x)
word-bitops:direct                 ||------------------●-------○----------------------------|    39.3x →    13.5x (ratio gain 2.92x, JVM time 3.01x)
tail-sum:int64                     ||-----------------●------○------------------------------|    29.9x →    12.6x (ratio gain 2.37x, JVM time 2.65x)
carry-overflow:default             ||-----------------●---------○---------------------------|    48.0x →    11.7x (ratio gain 4.11x, JVM time 7.34x)
rb-tree-map:default                ||-----------------●---○---------------------------------|    20.0x →    11.5x (ratio gain 1.74x, JVM time 2.59x)
atomic-primops-cas:default         ||-----------------●-----○-------------------------------|    29.4x →    11.2x (ratio gain 2.62x, JVM time 3.02x)
json-parse-render:default          ||----------------●---------○----------------------------|    41.2x →    9.99x (ratio gain 4.12x, JVM time 3.33x)
nqueens:default                    ||---------------●------○--------------------------------|    22.8x →    8.97x (ratio gain 2.54x, JVM time 3.44x)
thread-ring:default                ||--------------●----------------------------------------|      n/a →    7.89x (ratio gain n/a, JVM time n/a)
stm-contended-bank:default         ||------------●----------------○-------------------------|    63.6x →    6.06x (ratio gain 10.50x, JVM time 8.44x)
ffi-downcall-upcall:callback       ||------------●-----○------------------------------------|    13.0x →    5.94x (ratio gain 2.19x, JVM time 2.47x)
fib:default                        ||-----------●----------○--------------------------------|    25.3x →    5.62x (ratio gain 4.51x, JVM time 2.77x)
collatz:default                    ||------●--------○---------------------------------------|    9.10x →    2.74x (ratio gain 3.32x, JVM time 1.78x)
ffi-downcall-upcall:safe-downcall  ||----●--------------------------○-----------------------|    85.4x →    2.03x (ratio gain 42.07x, JVM time 16.20x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-12-post-wave8-darwin3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" 0 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.412, 1.050, 2.087, 1.494, 1.482, 1.494, 1.507, 1.523, 1.261, 1.067, 0.437, 1.469, 1.388, 1.405, 0.774, 1.278, 0.308, 1.228, 0.750, 1.153, 1.524, 1.201, 1.000, 0.953, 1.062, 0.782, 1.100, 1.175, 1.339, 2.087, 1.262, 1.129, 1.202]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.717 | 1.45 | 2.03x | 42.07x | 16.20x | -1.624 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.17 | 28.53 | 24.4x | 24.71x | 31.07x | -1.393 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.092 | 1.31 | 16.9x | 22.07x | 18.81x | -1.344 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.079 | 1.37 | 19.0x | 21.78x | 11.05x | -1.338 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.671 | 19.48 | 29.4x | 13.53x | 14.02x | -1.131 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.480 | 2.87 | 6.06x | 10.50x | 8.44x | -1.021 |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 23.35 | 2,790.2 | 122x | 7.06x | 1.94x | -0.849 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.37 | 21.70 | 15.9x | 5.03x | 6.26x | -0.702 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.030 | 0.809 | 31.2x | 4.64x | 7.26x | -0.667 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.15 | 6.36 | 5.62x | 4.51x | 2.77x | -0.654 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.012 | 1.37 | 122x | 4.30x | 2.62x | -0.633 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 470.4 | 4,651.3 | 9.99x | 4.12x | 3.33x | -0.615 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 11.37 | 132.7 | 11.7x | 4.11x | 7.34x | -0.614 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 23.25 | 724.6 | 31.2x | 3.95x | 3.40x | -0.597 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.28 | 23.44 | 18.3x | 3.86x | 3.08x | -0.586 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 32.16 | 511.9 | 15.9x | 3.38x | 3.69x | -0.529 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.58 | 156.6 | 18.3x | 3.36x | 3.64x | -0.527 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.65 | 15.46 | 2.74x | 3.32x | 1.78x | -0.522 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 19.49 | 262.6 | 13.5x | 2.92x | 3.01x | -0.465 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.368 | 5.23 | 14.2x | 2.90x | 2.01x | -0.462 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.169 | 3.45 | 21.8x | 2.78x | 1.32x | -0.444 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.788 | 8.85 | 11.2x | 2.62x | 3.02x | -0.418 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 8.07 | 72.33 | 8.97x | 2.54x | 3.44x | -0.404 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 6.07 | 154.3 | 25.4x | 2.39x | 4.08x | -0.379 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.326 | 10.89 | 33.4x | 2.37x | 2.51x | -0.375 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.74 | 47.08 | 12.6x | 2.37x | 2.65x | -0.375 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 9.45 | 141.4 | 15.0x | 2.23x | 3.37x | -0.348 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.74 | 10.35 | 5.94x | 2.19x | 2.47x | -0.341 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.66 | 42.29 | 11.5x | 1.74x | 2.59x | -0.239 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 17.08 | 441.6 | 25.8x | 1.59x | 1.34x | -0.201 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 23.66 | 717.8 | 30.3x | 1.43x | 1.86x | -0.154 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 24.14 | 807.5 | 33.4x | 1.20x | 1.95x | -0.080 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 22.68 | 728.3 | 32.1x | 1.08x | 2.83x | -0.033 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.801 | 15.79 | 19.9x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 3.04 | 23.98 | 7.89x | n/a | n/a | n/a |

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

## nofib log-scale summary (`2026-11-12-post-wave5-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.56x** (log10 0.878); p10 5.41x, p50 7.50x, p90 10.2x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.95x |
| real | 8.23x |
| shootout | 9.36x |
| spectral | 7.47x |

Slowest: `k-nucleotide` (shootout) at 35.1x; fastest: `eff/S` (real) at 2.96x.

## nofib log-scale summary (`2026-11-12-post-wave6-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.15x** (log10 0.855); p10 5.02x, p50 6.92x, p90 10.5x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.72x |
| real | 8.16x |
| shootout | 9.22x |
| spectral | 6.82x |

Slowest: `k-nucleotide` (shootout) at 34.4x; fastest: `eff/S` (real) at 2.57x.

## nofib log-scale summary (`2026-11-12-post-wave7-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **5.84x** (log10 0.766); p10 4.22x, p50 5.75x, p90 8.08x.

| Category | Geomean |
| --- | --- |
| imaginary | 4.36x |
| real | 6.35x |
| shootout | 7.52x |
| spectral | 5.82x |

Slowest: `k-nucleotide` (shootout) at 26.1x; fastest: `eff/S` (real) at 2.50x.

## nofib log-scale summary (`2026-11-12-post-wave8-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **5.83x** (log10 0.766); p10 4.24x, p50 5.74x, p90 7.98x.

| Category | Geomean |
| --- | --- |
| imaginary | 4.69x |
| real | 6.20x |
| shootout | 8.00x |
| spectral | 5.73x |

Slowest: `k-nucleotide` (shootout) at 27.5x; fastest: `eff/VSD` (real) at 2.52x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
