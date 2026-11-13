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
| `2026-11-12-post-wave9-darwin3` | 2026-11-12T16:14:44Z | `b096ae270` | Post-Wave-9 (darwin-3 contended load ~9: limb BigNat + List/ThreadId intrinsics + join/case regions + PAP/Stack fast paths + packaged fastRuntime) | 35 | 17.5x | 1.243 | 19.8x |
| `2026-11-13-post-wave10-darwin3` | 2026-11-13T04:01:37Z | `fd8a256c0` | Post-Wave-10 silent host (darwin-3: owner-inbox ingress + 511-rep PAP/Apply + BigNat Knuth-D/10^19 show + hoisted PAP/Addr scalarization + 1-downcall FFI + inline MVar) | 35 | 12.5x | 1.097 | 14.6x |
| `2026-11-13-post-wave11-darwin3` | 2026-11-13T08:56:32Z | `33d78098a` | Post-Wave-11 silent host (darwin-3: scalar $direct + tableswitch/lookupswitch + single-cast readFields + Base Int intrinsics + zero-box BigNat/Stein GCD/D&C show + FFM critical(false) + flat ContinuationCapture + flat 1-2 Pap/Apply + CompactObjectHeaders) | 35 | 11.7x | 1.067 | 15.2x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**
- `2026-11-13-post-wave10-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.90
- `2026-11-13-post-wave11-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=6.38


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5", "2026-11-12-post-wave5-darwin3", "2026-11-12-post-wave6-darwin3", "2026-11-12-post-wave7-darwin3", "2026-11-12-post-wave8-darwin3", "2026-11-12-post-wave9-darwin3", "2026-11-13-post-wave10-darwin3", "2026-11-13-post-wave11-darwin3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 11.7x (5.82x ratio improvement, log10 Δ -0.765). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-13-post-wave11-darwin3` @ `33d78098a`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||------------------------------●-------------○----------|     526x →    74.7x (ratio gain 7.03x, JVM time 4.30x)
bytearray-compare-copy:first-diff  ||------------------------●○-----------------------------|    34.6x →    31.4x (ratio gain 1.10x, JVM time 3.01x)
bytearray-compare-copy:last-diff   ||------------------------●-○----------------------------|    40.1x →    31.0x (ratio gain 1.29x, JVM time 2.32x)
bytearray-compare-copy:copy        ||------------------------●-○----------------------------|    43.2x →    30.8x (ratio gain 1.41x, JVM time 1.98x)
bytearray-compare-copy:eq          ||------------------------●---------○--------------------|     123x →    30.6x (ratio gain 4.03x, JVM time 3.68x)
addr-scan-copy:default             ||----------------------●---○----------------------------|    41.1x →    23.8x (ratio gain 1.73x, JVM time 1.68x)
bignum-arith-show:show             ||----------------------●------------○-------------------|     145x →    23.2x (ratio gain 6.23x, JVM time 9.13x)
ffi-downcall-upcall:unsafe-downcall ||----------------------●-------------------○------------|     373x →    22.9x (ratio gain 16.27x, JVM time 14.27x)
ffi-downcall-upcall:foreignptr-finalize ||---------------------●---------------------○-----------|     413x →    21.8x (ratio gain 18.95x, JVM time 9.70x)
higher-order-pap:opaque-pap        ||---------------------●---------○-----------------------|    79.3x →    21.0x (ratio gain 3.77x, JVM time 2.65x)
exception-catch-unwind:sync        ||--------------------●--------○-------------------------|    60.9x →    19.5x (ratio gain 3.12x, JVM time 5.69x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    18.2x (ratio gain 3.38x, JVM time 4.10x)
tail-sum:integer-tail              ||--------------------●---○------------------------------|    33.4x →    17.3x (ratio gain 1.93x, JVM time 3.14x)
exception-catch-unwind:async       ||--------------------●---------------------○------------|     399x →    17.1x (ratio gain 23.35x, JVM time 18.29x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    15.8x (ratio gain 3.41x, JVM time 3.99x)
exception-catch-unwind:cancel-O0   ||------------------●--------------------------○---------|     604x →    14.8x (ratio gain 40.81x, JVM time 38.68x)
thunk-sieve:default                ||-----------------●------------○------------------------|    70.5x →    12.9x (ratio gain 5.47x, JVM time 3.33x)
word-bitops:direct                 ||-----------------●--------○----------------------------|    39.3x →    12.8x (ratio gain 3.06x, JVM time 3.44x)
carry-overflow:default             ||-----------------●---------○---------------------------|    48.0x →    12.6x (ratio gain 3.81x, JVM time 7.51x)
tak:default                        ||-----------------●-----------○-------------------------|    60.7x →    11.9x (ratio gain 5.11x, JVM time 2.13x)
rb-tree-map:default                ||-----------------●---○---------------------------------|    20.0x →    11.8x (ratio gain 1.69x, JVM time 2.68x)
tail-sum:int64                     ||-----------------●------○------------------------------|    29.9x →    11.5x (ratio gain 2.59x, JVM time 2.87x)
json-parse-render:default          ||-----------------●--------○----------------------------|    41.2x →    11.4x (ratio gain 3.62x, JVM time 4.23x)
integer-divmod:default             ||----------------●--------------○-----------------------|    79.9x →    10.1x (ratio gain 7.90x, JVM time 7.89x)
nqueens:default                    ||---------------●------○--------------------------------|    22.8x →    9.16x (ratio gain 2.48x, JVM time 3.58x)
higher-order-pap:fusion            ||---------------●----------○----------------------------|    41.2x →    9.11x (ratio gain 4.52x, JVM time 2.07x)
thread-enumerate:default           ||-------------●----------------------------------○------|     862x →    6.93x (ratio gain 124.40x, JVM time 44.27x)
mvar-pingpong:default              ||-------------●-----------------------------------------|      n/a →    6.63x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:callback       ||-----------●------○------------------------------------|    13.0x →    5.18x (ratio gain 2.52x, JVM time 2.76x)
atomic-primops-cas:default         ||----------●------------○-------------------------------|    29.4x →    4.35x (ratio gain 6.76x, JVM time 5.77x)
thread-ring:default                ||---------●---------------------------------------------|      n/a →    3.95x (ratio gain n/a, JVM time n/a)
fib:default                        ||---------●------------○--------------------------------|    25.3x →    3.88x (ratio gain 6.53x, JVM time 3.32x)
stm-contended-bank:default         ||--------●--------------------○-------------------------|    63.6x →    3.71x (ratio gain 17.13x, JVM time 9.57x)
ffi-downcall-upcall:safe-downcall  ||----●--------------------------○-----------------------|    85.4x →    1.94x (ratio gain 43.95x, JVM time 13.04x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.61x (ratio gain 14.81x, JVM time 8.10x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-13-post-wave11-darwin3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.376, 0.639, 1.873, 1.366, 1.488, 1.486, 1.497, 1.491, 1.259, 1.100, -0.211, 1.232, 1.170, 1.290, 0.714, 1.338, 0.289, 1.361, 0.589, 0.960, 1.323, 1.005, 1.056, 0.962, 1.074, 0.570, 1.061, 1.237, 1.074, 0.841, 1.110, 1.109, 1.199]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.65 | 122.2 | 6.93x | 124.40x | 44.27x | -2.095 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 1.03 | 1.80 | 1.94x | 43.95x | 13.04x | -1.643 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.63 | 22.91 | 14.8x | 40.81x | 38.68x | -1.611 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.967 | 14.93 | 17.1x | 23.35x | 18.29x | -1.368 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.081 | 1.56 | 21.8x | 18.95x | 9.70x | -1.278 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.749 | 2.53 | 3.71x | 17.13x | 9.57x | -1.234 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.089 | 1.72 | 22.9x | 16.27x | 14.27x | -1.211 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.53 | 3.40 | 0.61x | 14.81x | 8.10x | -1.170 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.78 | 17.21 | 10.1x | 7.90x | 7.89x | -0.897 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.013 | 0.833 | 74.7x | 7.03x | 4.30x | -0.847 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 1.15 | 4.63 | 4.35x | 6.76x | 5.77x | -0.830 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.47 | 5.32 | 3.88x | 6.53x | 3.32x | -0.815 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.034 | 0.643 | 23.2x | 6.23x | 9.13x | -0.794 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.76 | 21.69 | 12.9x | 5.47x | 3.33x | -0.738 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.221 | 2.14 | 11.9x | 5.11x | 2.13x | -0.709 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.660 | 5.08 | 9.11x | 4.52x | 2.07x | -0.655 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 21.91 | 670.2 | 30.6x | 4.03x | 3.68x | -0.605 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.31 | 129.6 | 12.6x | 3.81x | 7.51x | -0.581 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.547 | 10.29 | 21.0x | 3.77x | 2.65x | -0.577 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 321.7 | 3,658.1 | 11.4x | 3.62x | 4.23x | -0.559 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 29.97 | 473.6 | 15.8x | 3.41x | 3.99x | -0.532 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.67 | 139.3 | 18.2x | 3.38x | 4.10x | -0.529 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.68 | 110.8 | 19.5x | 3.12x | 5.69x | -0.494 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.89 | 229.7 | 12.8x | 3.06x | 3.44x | -0.486 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.79 | 43.53 | 11.5x | 2.59x | 2.87x | -0.414 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.79 | 9.27 | 5.18x | 2.52x | 2.76x | -0.401 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 7.58 | 69.43 | 9.16x | 2.48x | 3.58x | -0.395 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 8.80 | 151.9 | 17.3x | 1.93x | 3.14x | -0.286 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 14.82 | 352.2 | 23.8x | 1.73x | 1.68x | -0.237 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.46 | 40.87 | 11.8x | 1.69x | 2.68x | -0.228 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 21.87 | 673.2 | 30.8x | 1.41x | 1.98x | -0.148 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 21.90 | 679.1 | 31.0x | 1.29x | 2.32x | -0.112 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 21.79 | 684.9 | 31.4x | 1.10x | 3.01x | -0.042 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 1.18 | 7.06 | 6.63x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 3.08 | 12.05 | 3.95x | n/a | n/a | n/a |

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

## nofib log-scale summary (`2026-11-12-post-wave9-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **8.71x** (log10 0.940); p10 5.96x, p50 8.75x, p90 11.9x.

| Category | Geomean |
| --- | --- |
| imaginary | 7.83x |
| real | 9.51x |
| shootout | 11.7x |
| spectral | 8.22x |

Slowest: `k-nucleotide` (shootout) at 42.5x; fastest: `eff/S` (real) at 3.29x.

## nofib log-scale summary (`2026-11-13-post-wave10-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.03x** (log10 0.847); p10 5.03x, p50 6.87x, p90 9.68x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.47x |
| real | 7.06x |
| shootout | 10.0x |
| spectral | 7.17x |

Slowest: `k-nucleotide` (shootout) at 31.4x; fastest: `eff/S` (real) at 2.68x.

## nofib log-scale summary (`2026-11-13-post-wave11-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **6.81x** (log10 0.833); p10 4.89x, p50 6.80x, p90 9.12x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.68x |
| real | 7.16x |
| shootout | 9.13x |
| spectral | 6.69x |

Slowest: `k-nucleotide` (shootout) at 33.2x; fastest: `eff/S` (real) at 2.80x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
