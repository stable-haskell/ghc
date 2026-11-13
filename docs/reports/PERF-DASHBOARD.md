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
| `2026-11-13-post-wave12-darwin3` | 2026-11-13T11:57:55Z | `549703040` | Post-Wave-12 (darwin-3: ParallelGC/ZGC/Graal25 matrix + FFM critical(true) heap ByteArray + alloc-charge coalescing/nursery + local fuel/cold outlining/multi-join/Info directEntry + slim Con/CHARLIKE/INTLIKE + BigNat Montgomery powMod + thin native launcher) | 35 | 15.0x | 1.175 | 11.9x |
| `2026-11-13-post-wave13-darwin3` | 2026-11-13T15:18:30Z | `609f39083` | Post Wave 13 (RtsSwitchPoints, ADR 0022 lock-free ByteArray, ADR 0012 invokedynamic PIC + slim/2-lane Addr#) | 35 | 16.1x | 1.208 | 18.1x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**
- `2026-11-13-post-wave10-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.90
- `2026-11-13-post-wave11-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=6.38
- `2026-11-13-post-wave12-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=5.77
- `2026-11-13-post-wave13-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.26, **[NOISY-HOST]**


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["baseline", "wave-2", "wave-3", "wave-4", "wave-5", "wave-5b", "wave-6", "wave-7", "wave-8", "wave-9", "wave-10", "wave-11", "wave-12", "wave-13"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175, 1.208]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077, 1.257]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Per-wave optimizations

_High-level compiler & RTS optimizations per wave, with that wave's ingested warm/cold/NoFib geomeans._

| Wave | Commit | Warm geomean | Cold geomean | NoFib geomean | Optimizations |
| --- | --- | --- | --- | --- | --- |
| `baseline` | `d860ad7db` | 67.9x | 40.1x | 12.7x | Initial full-backend JVM baseline before optimization waves (boxing closures, reflective/table dispatch, `BigInteger` conversions, G1GC 12B headers). |
| `wave-2` | `000ccf3c7` | 56.8x | 26.8x | n/a | Wave 1 + Wave 2 — direct tail-call loops, basic constructor/thunk fast paths, initial RTS dispatch cleanup. |
| `wave-3` | `a8f18c6ca` | 48.3x | 37.4x | 13.1x | `-XX:-DontCompileHugeMethods` C2 cliff fix, initial primop & RTS dispatch specialization, first NoFib baseline (`111/118`). |
| `wave-4` | `7d2f20860` | 50.3x | 33.2x | 14.3x | Direct intra-module calls, `BigNat` fast paths, `ByteArray` bulk copy/compare intrinsics, `MVar`/`Scheduler` contention reduction (`112/118` NoFib). |
| `wave-5` | `9ab3a14d0` | 51.0x | 35.4x | 13.7x | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-5b` | `9ab3a14d0` | 24.7x | 19.2x | 7.56x | `-O2` closure optimization, 44 `BigNat` intrinsics, thread census & exception unwind fast paths (`114/118` NoFib). |
| `wave-6` | `a92d4580f` | 24.7x | 20.0x | 7.15x | Flat-capture `Thunk` factories, `BigNat`/`Show` fast paths, FFI & `STM` contention improvements on silent host `darwin-3`. |
| `wave-7` | `54a43b33a` | 18.6x | 17.7x | 5.84x | Boot-archive refresh, specialized `Con1`/`Con2` constructors, `STM`/`MVar` wakeup fast paths, `ByteArray`/`Addr` bulk primitives. |
| `wave-8` | `123316378` | 16.5x | 18.0x | 5.83x | O(1) `ThrowToWaitIndex`, unboxed `Integer` (`IS`/`NS`) fast paths, proven-WHNF skip analysis, FFI `DowncallPlan` caching. |
| `wave-9` | `b096ae270` | 17.5x | 19.8x | 8.71x | Pure-limb `BigNat` arithmetic, `List`/`ThreadId` intrinsics, inline join/case regions, `PAP`/stack drain fast paths, packaged `fastRuntime` default. |
| `wave-10` | `fd8a256c0` | 12.5x | 14.6x | 7.03x | Capability owner-inbox ingress, 511-rep canonical `PAP`/`Apply`, Knuth-D `BigNat` division & 10¹⁹ `Show`, hoisted `PAP`/`Addr` scalarization, single-downcall FFI, inline `MVar`. |
| `wave-11` | `33d78098a` | 11.7x | 15.2x | 6.81x | Scalar `b<N>$direct` entrypoints, `tableswitch`/`lookupswitch` `case`, single-cast `readFields`, `Base` `Int` intrinsics, zero-box `BigNatOps` + Stein binary GCD + D&C `show`, FFM `critical(false)` + arity 0..6 unboxed downcalls, flat-slice `ContinuationCapture`, flat 1-2 capture `Pap`/`Apply`, JDK 25 `-XX:+UseCompactObjectHeaders`. |
| `wave-12` | `549703040` | 15.0x | 11.9x | 6.81x | JDK 25 GC/JIT matrix (`ParallelGC NewRatio=1`, `ZGC`, GraalVM 25 PEA), FFM `critical(true)` zero-pin heap `ByteArray` downcalls, basic-block allocation-charge coalescing & nursery buffering, hoisted local `fuel` + cold `reserveFailed` outlining + multi-join state machines + cross-module `Info` direct entries, 16-24B slim `Con` + `CHARLIKE`/`INTLIKE` tables, Montgomery `BigNat` `powMod`, thin native C launcher bypassing `Reexec`. |
| `wave-13` | `609f39083` | 16.1x | 18.1x | 5.91x | `RtsSwitchPoints` whole-world speculation, `ADR 0022` D2a lock-free unpinned `ByteArray` (striped-epoch + exact-width `MemorySegment` lanes), `ADR 0012` §1a/§3a `Loader` `BootstrapMethods` sandboxing + `invokedynamic` `ApplyBootstrap` PIC with bound `$direct` handles + 16-24B slim `Addr` & 2-lane `(owner, offset)` `Addr#` ABI, zero-alloc `Apply` saturation. |

_Waves: baseline, wave-2, wave-3, wave-4, wave-5, wave-5b, wave-6, wave-7, wave-8, wave-9, wave-10, wave-11, wave-12, wave-13._


## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 16.1x (4.21x ratio improvement, log10 Δ -0.624). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-13-post-wave13-darwin3` @ `609f39083`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||----------------------------------●---------○----------|     526x →     118x (ratio gain 4.44x, JVM time 3.18x)
bignum-arith-show:show             ||-----------------------------●-----○-------------------|     145x →    63.4x (ratio gain 2.28x, JVM time 3.96x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------------●----------------○-----------|     413x →    39.1x (ratio gain 10.56x, JVM time 6.34x)
bytearray-compare-copy:copy        ||-------------------------●○----------------------------|    43.2x →    37.7x (ratio gain 1.15x, JVM time 1.47x)
ffi-downcall-upcall:unsafe-downcall ||-------------------------●----------------○------------|     373x →    35.6x (ratio gain 10.47x, JVM time 10.84x)
bytearray-compare-copy:first-diff  ||-------------------------◉-----------------------------|    34.6x →    35.6x (ratio gain 0.97x, JVM time 2.43x)
exception-catch-unwind:async       ||-------------------------●----------------○------------|     399x →    35.3x (ratio gain 11.28x, JVM time 11.85x)
bytearray-compare-copy:last-diff   ||-------------------------●○----------------------------|    40.1x →    34.2x (ratio gain 1.17x, JVM time 1.86x)
bytearray-compare-copy:eq          ||------------------------●---------○--------------------|     123x →    33.5x (ratio gain 3.68x, JVM time 2.97x)
exception-catch-unwind:cancel-O0   ||------------------------●--------------------○---------|     604x →    30.5x (ratio gain 19.77x, JVM time 23.22x)
higher-order-pap:opaque-pap        ||-----------------------●-------○-----------------------|    79.3x →    28.3x (ratio gain 2.81x, JVM time 2.44x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    24.9x (ratio gain 2.44x, JVM time 4.14x)
addr-scan-copy:default             ||----------------------●---○----------------------------|    41.1x →    24.4x (ratio gain 1.68x, JVM time 1.48x)
tak:default                        ||---------------------●-------○-------------------------|    60.7x →    21.5x (ratio gain 2.82x, JVM time 1.53x)
thunk-sieve:default                ||---------------------●--------○------------------------|    70.5x →    21.5x (ratio gain 3.28x, JVM time 2.40x)
integer-divmod:default             ||---------------------●---------○-----------------------|    79.9x →    19.8x (ratio gain 4.04x, JVM time 4.98x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    18.7x (ratio gain 3.28x, JVM time 3.45x)
tail-sum:integer-tail              ||--------------------●---○------------------------------|    33.4x →    18.0x (ratio gain 1.85x, JVM time 2.78x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    15.9x (ratio gain 3.38x, JVM time 3.45x)
carry-overflow:default             ||-------------------●-------○---------------------------|    48.0x →    15.5x (ratio gain 3.09x, JVM time 5.52x)
higher-order-pap:fusion            ||-------------------●------○----------------------------|    41.2x →    14.9x (ratio gain 2.76x, JVM time 1.51x)
word-bitops:direct                 ||------------------●-------○----------------------------|    39.3x →    14.1x (ratio gain 2.79x, JVM time 2.76x)
rb-tree-map:default                ||------------------●--○---------------------------------|    20.0x →    13.3x (ratio gain 1.51x, JVM time 2.24x)
tail-sum:int64                     ||------------------●-----○------------------------------|    29.9x →    13.2x (ratio gain 2.26x, JVM time 2.40x)
json-parse-render:default          ||-----------------●--------○----------------------------|    41.2x →    11.4x (ratio gain 3.62x, JVM time 3.44x)
mvar-pingpong:default              ||-----------------●-------------------------------------|      n/a →    11.3x (ratio gain n/a, JVM time n/a)
nqueens:default                    ||---------------●------○--------------------------------|    22.8x →    9.62x (ratio gain 2.37x, JVM time 3.10x)
atomic-primops-cas:default         ||--------------●--------○-------------------------------|    29.4x →    8.25x (ratio gain 3.56x, JVM time 4.26x)
fib:default                        ||--------------●-------○--------------------------------|    25.3x →    7.72x (ratio gain 3.28x, JVM time 2.24x)
stm-contended-bank:default         ||-------------●---------------○-------------------------|    63.6x →    7.37x (ratio gain 8.63x, JVM time 5.54x)
ffi-downcall-upcall:callback       ||-------------●----○------------------------------------|    13.0x →    7.25x (ratio gain 1.80x, JVM time 1.79x)
thread-enumerate:default           ||-------------●----------------------------------○------|     862x →    6.68x (ratio gain 128.95x, JVM time 37.25x)
thread-ring:default                ||-----------●-------------------------------------------|      n/a →    5.13x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:safe-downcall  ||-----●-------------------------○-----------------------|    85.4x →    2.22x (ratio gain 38.50x, JVM time 13.87x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.69x (ratio gain 13.27x, JVM time 6.86x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: baseline vs wave-13"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.387, 0.916, 2.074, 1.802, 1.576, 1.525, 1.551, 1.534, 1.272, 1.191, -0.164, 1.548, 1.485, 1.397, 0.860, 1.592, 0.346, 1.552, 0.888, 1.174, 1.451, 1.296, 1.056, 0.983, 1.123, 0.867, 1.121, 1.255, 1.333, 0.825, 1.332, 1.149, 1.202]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 21.75 | 145.3 | 6.68x | 128.95x | 37.25x | -2.110 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.769 | 1.69 | 2.22x | 38.50x | 13.87x | -1.586 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.25 | 38.17 | 30.5x | 19.77x | 23.22x | -1.296 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.84 | 4.01 | 0.69x | 13.27x | 6.86x | -1.123 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.656 | 23.05 | 35.3x | 11.28x | 11.85x | -1.052 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.068 | 2.39 | 39.1x | 10.56x | 6.34x | -1.024 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.068 | 2.27 | 35.6x | 10.47x | 10.84x | -1.020 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.619 | 4.37 | 7.37x | 8.63x | 5.54x | -0.936 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.010 | 1.13 | 118x | 4.44x | 3.18x | -0.647 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.35 | 27.26 | 19.8x | 4.04x | 4.98x | -0.607 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 24.79 | 831.5 | 33.5x | 3.68x | 2.97x | -0.566 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 395.9 | 4,504.2 | 11.4x | 3.62x | 3.44x | -0.559 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.761 | 6.28 | 8.25x | 3.56x | 4.26x | -0.552 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 34.43 | 548.3 | 15.9x | 3.38x | 3.45x | -0.529 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.40 | 30.07 | 21.5x | 3.28x | 2.40x | -0.516 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.02 | 7.85 | 7.72x | 3.28x | 2.24x | -0.516 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.85 | 165.3 | 18.7x | 3.28x | 3.45x | -0.516 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 11.36 | 176.4 | 15.5x | 3.09x | 5.52x | -0.490 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.153 | 2.98 | 21.5x | 2.82x | 1.53x | -0.450 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.409 | 11.16 | 28.3x | 2.81x | 2.44x | -0.448 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 20.37 | 286.8 | 14.1x | 2.79x | 2.76x | -0.446 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.495 | 6.95 | 14.9x | 2.76x | 1.51x | -0.441 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 6.10 | 152.3 | 24.9x | 2.44x | 4.14x | -0.387 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 8.33 | 80.13 | 9.62x | 2.37x | 3.10x | -0.374 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.026 | 1.48 | 63.4x | 2.28x | 3.96x | -0.359 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.95 | 52.01 | 13.2x | 2.26x | 2.40x | -0.354 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 9.52 | 171.3 | 18.0x | 1.85x | 2.78x | -0.268 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.95 | 14.31 | 7.25x | 1.80x | 1.79x | -0.255 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 16.34 | 398.6 | 24.4x | 1.68x | 1.48x | -0.226 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.67 | 48.80 | 13.3x | 1.51x | 2.24x | -0.178 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 24.70 | 844.5 | 34.2x | 1.17x | 1.86x | -0.070 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 24.04 | 906.0 | 37.7x | 1.15x | 1.47x | -0.060 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 23.82 | 847.8 | 35.6x | 0.97x | 2.43x | +0.012 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.815 | 9.08 | 11.3x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 3.08 | 15.80 | 5.13x | n/a | n/a | n/a |

## 4 · nofib distribution across waves

_Unified color-coded NoFib distribution: one sub-lane per wave in each category row (see HTML chart). Full snapshot ids stay in the Snapshots table._

| Wave | Passed/Total | Overall geomean | p10 | p50 | p90 | imaginary | spectral | shootout | real |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `baseline` | 101/118 | 12.7x | 7.85x | 13.4x | 19.4x | 11.1x | 12.9x | 12.3x | 13.5x |
| `wave-3` | 106/118 | 13.1x | 7.86x | 13.5x | 20.6x | 11.1x | 13.0x | 14.2x | 14.4x |
| `wave-4` | 112/118 | 14.3x | 7.88x | 13.6x | 27.6x | 11.1x | 13.0x | 21.6x | 17.2x |
| `wave-5` | 114/118 | 13.7x | 7.86x | 13.6x | 27.5x | 11.1x | 13.3x | 14.1x | 15.9x |
| `wave-5b` | 114/118 | 7.56x | 5.41x | 7.50x | 10.2x | 5.95x | 7.47x | 9.36x | 8.23x |
| `wave-6` | 114/118 | 7.15x | 5.02x | 6.92x | 10.5x | 5.72x | 6.82x | 9.22x | 8.16x |
| `wave-7` | 114/118 | 5.84x | 4.22x | 5.75x | 8.08x | 4.36x | 5.82x | 7.52x | 6.35x |
| `wave-8` | 114/118 | 5.83x | 4.24x | 5.74x | 7.98x | 4.69x | 5.73x | 8.00x | 6.20x |
| `wave-9` | 114/118 | 8.71x | 5.96x | 8.75x | 11.9x | 7.83x | 8.22x | 11.7x | 9.51x |
| `wave-10` | 114/118 | 7.03x | 5.03x | 6.87x | 9.68x | 5.47x | 7.17x | 10.0x | 7.06x |
| `wave-11` | 114/118 | 6.81x | 4.89x | 6.80x | 9.12x | 5.68x | 6.69x | 9.13x | 7.16x |
| `wave-12` | 114/118 | 6.81x | 4.38x | 6.86x | 9.70x | 5.61x | 6.40x | 9.07x | 7.81x |
| `wave-13` | 114/118 | 5.91x | 4.30x | 5.71x | 8.16x | 4.63x | 5.80x | 8.37x | 6.32x |


## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
