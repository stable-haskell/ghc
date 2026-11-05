# Native GHC vs. JVM-GHC Benchmark Suite

**Status:** Implementation specification; no new performance measurements claimed.

**Repository inspected:** `d68415f188dc3b7189e9f62bdb770f0da77b9854`, with existing working-tree changes preserved.

**Target:** Native GHC 9.14 versus JVM-GHC, covering compilation, artifact size, process startup, runtime linking, and sustained execution on both **Temurin HotSpot C2** and **GraalVM**.

The suite must produce three separate runtime comparisons and a separate compiler matrix. A single “JVM versus native” ratio cannot distinguish startup cost, linking cost, JIT compilation, allocation, and sustained Haskell execution.

## 1. Repository findings and design boundaries

The following findings determine the implementation.

| Existing component | Verified behavior | Design consequence |
|---|---|---|
| `bench/`, `tests/bench/`, `scripts/bench_run.py` | Measurement-only JVM startup/metaspace probes, optional Python phase timers, schema and smoke checks | Preserve this suite. Add a separate versioned native/JVM result contract. |
| `StartupTimings.java` | Default-off `-Dghcjvm.startup.trace=ABS_PATH`; records named phases, inclusive/exclusive time, and process-image boundaries | Reuse these observations instead of introducing a competing startup timer system. |
| `JarMain.java`, `Reexec.java` | Packaged executables ordinarily perform a genuine Java re-exec to obtain `-Xrs` | Cold execution can contain **two JVM images**. Account for both. |
| `Main.runPackaged`, `Main.runIo` | Real packaged linking, scheduler execution, flushing, finalization, and shutdown paths | Instrument these paths. Do not replace them with a simplified evaluator. |
| `Scheduler.java` | Packaged IO currently constructs `new Scheduler(1)` | Baseline concurrency means many Haskell fibers on one capability. Do not claim multicore Haskell scaling. |
| `Linker.java`, `Loader.java` | Metadata parsing, reachability, ABI checks, verification, class definition, instance construction, and CAF/static initialization | Preserve all checks in timed executable runs. |
| `Dispatcher.java` | Multiple dispatch paths, including a tight native-profile path | Count generated block invocations in every path; scheduler steps are not equivalent to block invocations. |
| `StockTestsuiteLauncher.writeRtsStats` | Emits GHC-shaped compatibility statistics containing approximations | Do **not** use its CPU, residency, or fallback allocation fields as benchmark measurements. |
| Native `PureCompilerDaemon.hs` | Haskell/C product daemon with a warm boot archive cache | Measure separately from the Java testsuite compiler server. |
| `UpstreamTestsuiteBatchDriver.java` | Separate Java compiler implementation with cached boot inputs and admission work | Expose as an additional backend variant, not an alias for native `ghcd`. |
| `SelfHostedCompilerMain.hs` | Stage 2 accepts JSTG; `.hs` input is refused. `-O*` flags provide CLI parity | Separate backend-only Stage 2 compilation from a composite native-frontend-plus-Stage-2 pipeline. |
| `test_self_hosted_jvm_ghc.py` | Checks Stage 1/Stage 2 JAR identity for a Hello JSTG fixture, pruned and unpruned | Preserve this identity requirement; do not extrapolate it to unsupported programs. |
| `Jstg/Json.hs` | Exports `JVal(..)` and `parseJson`; no JSON renderer | Supply an explicitly defined benchmark renderer. |

The stock report identifies timeout failures under a 35-second timeout and an eight-thread testsuite campaign. Those are compatibility observations under that environment, not isolated performance measurements.

Several requested workload associations need correction:

- `T5920` performs nested tail recursion using **Integer**, roughly fifty million increments. A machine-integer loop is a related isolation workload, not its equivalent.
- `T22671` evaluates the decimal length of `2^(2^20)`, expecting `315653`.
- `CarryOverflow` checks fixed-width carry and overflow primops.
- `T8726` exercises signed `Integer` division and remainder properties.
- `foundation` compares primitive operations and wrappers over many generated cases.
- `T23071` repeatedly executes `listThreads >>= print`; it is **not** a bit-operation benchmark.
- `T367_letnoescape` tests cancellation of a non-allocating loop at `-O0`.

Keep these original upstream tests as an unchanged diagnostic watchlist. The smaller benchmark kernels below neither replace them nor change their compatibility classifications.

The requested approximate startup figures—60 ms JVM boot and 500–2500 ms linking—are **planning hypotheses**. Existing Hello observations were exploratory, with unmatched environments and cache states. The suite must measure the actual split before attributing a bottleneck.

## 2. Experimental matrix

Every result is keyed by:

```text
workload/source hash
input/seed schedule hash
compiler implementation and build hash
GHC source profile and package closure
frontend optimization level
JSTG ABI / RTS ABI
artifact packaging variant
runtime mode
JDK distribution/build / effective JIT / collector
platform profile and capability count
resource policy
instrumentation configuration
```

The inspected stock profile names GHC `9.14.1`, JSTG `jstg-2.2-draft`, RTS `ghc-jvm-rts-0.4-draft`, JVM 25, and a 64-bit native platform profile. Resolve these from the selected artifacts at execution time; refuse inconsistent combinations.

### Runtime axes

| Axis | Required values |
|---|---|
| Runtime | Native GHC; Temurin HotSpot C2; GraalVM JVM with Graal JIT |
| Mode | `cold-e2e`; `phase-split`; `warm-jit` |
| Optimization | `O0`, `O1`, `O2`; default `O1` |
| Packaging | Native executable; standalone pruned JAR; standalone unpruned JAR |
| Profile | Explicit `native` baseline; `pure` only as a separate supported configuration |
| Capabilities | One baseline capability |
| Cache policy | Fresh process with explicitly recorded filesystem cache policy |

Run the **same generated JAR** on Temurin and GraalVM when the runtime comparison is the subject. Do not mix a compiler change into a JDK comparison.

Verify Graal is actually the active optimizing compiler. A GraalVM distribution silently running C2 is not a Graal result. Graal Native Image is outside this matrix.

The stock default launch and a controlled resource/collector configuration are separate experiments. Record actual post-re-exec settings; flags specified only on the discarded JVM image do not define the running configuration.

## 3. Mode 1: `cold-e2e`

### Measurement boundary

Measure from immediately before process creation until the direct child has terminated and been reaped:

```text
native:
  /absolute/path/program [benchmark arguments]

JVM:
  /absolute/path/java [declared resource flags] -jar program.jar [arguments]
```

Include:

- Process creation and dynamic-loader work.
- Every JVM image and re-exec.
- Runtime initialization.
- Archive reads, metadata parsing, linking, verification, and loading.
- Haskell execution, including JIT and GC activity.
- Output flushing, finalizers, teardown, and exit.

This is the primary **user-visible invocation latency**.

### Required measurements

```text
wall_ns
user_cpu_ns
system_cpu_ns
peak_rss_bytes
exit_kind: exit | signal
exit_code or signal
stdout_bytes
stderr_bytes
```

Use a supervisor that owns process creation and reaping:

- `clock_gettime(CLOCK_MONOTONIC)` for elapsed time.
- `wait4` for child resource usage.
- Dedicated process groups for bounded cleanup.
- File-backed stdout/stderr capture with explicit size limits.

Do not use the difference between two cumulative `RUSAGE_CHILDREN.ru_maxrss` values: maximum RSS is not an additive counter. Normalize platform units explicitly; Darwin and Linux report RSS differently.

A genuine re-exec retains the PID, so retain whole-process resource accounting and every image’s diagnostic record.

For compiler pipelines and daemons, also collect process-tree accounting as described later. Direct-child RSS is not simultaneous process-tree peak RSS.

Use `/usr/bin/time -l` on macOS and `/usr/bin/time -v` on Linux as validation tools for the collector, not locale-sensitive primary parsers.

### Meaning of “cold”

`cold-e2e` means **fresh process and fresh JIT state**, not necessarily cold filesystem pages.

Default policy:

1. Perform one declared untimed artifact-read preparation pass.
2. Run fresh processes in randomized paired blocks.
3. Record `filesystem_cache_policy=pre-read`.
4. Keep the first-use launch as a separate observation.

Do not drop host caches, reboot the host, or change global system settings. An optional dedicated-host cold-filesystem experiment must use a separate result label.

Native executables also incur loader and initialization costs. Do not subtract an empty executable or Java Hello baseline from headline latency.

## 4. Mode 2: `phase-split`

### Production-path instrumentation

Use the existing startup tracing facility:

```text
java -Dghcjvm.startup.trace=/absolute/output/startup.jsonl \
     -jar program.jar [arguments]
```

Its existing phases are:

```text
jar_read
metadata_parse
reachability_linking
generated_class_load_init
rts_init
haskell_run_main_io
shutdown
```

`generated_class_load_init` is nested inside linking work. Use exclusive intervals when adding categories.

Define the requested aggregate:

```text
t_jar_read_and_link =
    jar_read.exclusive
  + metadata_parse.exclusive
  + reachability_linking.exclusive
  + generated_class_load_init.exclusive
```

Retain the components as well as the aggregate.

### Phase definitions

| Reported field | JVM boundary | Native counterpart |
|---|---|---|
| `t_vm_boot` | Spawn to first Java application entry; account separately for later re-exec startup | Spawn to native C entry |
| `t_rts_init` | Native asset preparation, runtime setup, scheduler/root/event setup | `hs_init` and application runtime preparation |
| `t_jar_read_and_link` | Archive read through checked linking and generated class initialization | `not_applicable`; native dynamic loading is mostly before C entry |
| `t_haskell_main` | Existing `Main.runIo` main-driving interval | Execution of the corresponding Haskell entry |
| `t_flush_shutdown` | Compiled flush root, finalizers, scheduler/event shutdown, outer flushes | Haskell flushing and `hs_exit` teardown |
| `t_other` | Remaining attributable launcher work | Remaining wrapper work |
| `t_exit_residual` | Last internal boundary to observed process termination | Same |

The codebase has no `Scheduler.evaluate(main)` API. The actual seam is `Main.runIo` driving `Scheduler.stepCapability`, including the foreign/event wait path.

`t_haskell_main` includes Haskell allocation, GC pauses, JIT interference, scheduling, and IO occurring within main. It must not be described as pure mutator CPU time.

### Clock correctness

A child’s `System.nanoTime()` cannot be directly subtracted from the parent’s Python or C monotonic timestamp. Java specifies an arbitrary origin, comparable within a JVM instance. Preserve a clock domain and image identifier on every timestamp. [Java `System.nanoTime` specification](https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/System.html#nanoTime())

Implement startup attribution in two levels:

1. **Required portable level:** capture Java-local durations, JVM uptime at entry, and a supervisor-timestamped entry notification. Report spawn-to-entry as an interval or upper bound that includes notification latency.
2. **Optional precise platform level:** use a reviewed public-FFM call to `clock_gettime(CLOCK_MONOTONIC)` to map the Java-local clock onto the supervisor clock. Bracket each native-clock read with Java timestamps, retain the resulting offset interval, and verify consistency at the end of the image.

Take the initial Java timestamp before initializing management or FFM helpers. Charge clock-calibration work to instrumentation overhead.

Never emit a falsely exact boot duration. When synchronization is unavailable:

```json
{
  "t_vm_boot_ns": null,
  "t_vm_boot_upper_bound_ns": 81000000,
  "clock_mapping": "entry-notification-bound"
}
```

Treat `RuntimeMXBean` uptime as a distinct millisecond-resolution observation, not an interchangeable timestamp.

For re-exec, retain the existing `before_exec` and final-image records. Sum durations, not raw timestamps from different images. An unresolved inter-image gap remains explicit.

### `BenchLauncher.java`

Add:

```text
benchmarks/harness/BenchLauncher.java
package ghcjvm.rts;
```

Responsibilities:

- Capture the earliest practical Java-entry timestamp.
- Initialize optional diagnostic collectors.
- Delegate to the production packaged-launch path.
- Collect process/image identity and collector capabilities.
- Emit diagnostics outside application stdout.

Do not copy the linker/scheduler loop from `StockTestsuiteLauncher`.

For detailed diagnostic runs, the companion launcher may call the real `JarMain` with the program JAR on the classpath. Keep `JarMain` loaded from that JAR so self-location remains correct. This is a separately labelled diagnostic launch.

Ordinary packaged phase measurements continue to use `java -jar` and existing production hooks, including normal re-exec behavior.

### Native wrapper

Add a diagnostic-only C launcher using public `HsFFI.h` interfaces and generated foreign-export headers:

```text
C main entry
  timestamp
  hs_init
  timestamp
  exported Haskell benchEntry
  timestamp
  hs_exit
  timestamp
  return
```

The Haskell export must preserve the pinned top-handler behavior. Validate normal output, exit status, exceptions, and flushing against the ordinarily linked executable.

Use ordinary GHC-linked executables for `cold-e2e`. The custom C launcher belongs to phase diagnostics, where its overhead and behavior are explicit.

### Phase accounting checks

For each process:

```text
outer wall ≈ mapped startup intervals
           + non-overlapping internal phases
           + instrumentation overhead
           + exit/exec residuals
```

Require nonnegative durations and valid nesting. Preserve residuals; do not distribute them proportionally across phases.

Startup tracing currently writes and forces its output file. That cost belongs to diagnostic overhead, not to the uninstrumented headline runtime.

## 5. Allocation, GC, and dispatch measurements

### Native measurements

Compile with RTS options enabled. Diagnostic runs use:

```text
+RTS -t/absolute/output/native-rts.txt --machine-readable -RTS
```

Preserve the raw report and parse named fields without assuming ordering. Report allocation, collection count, mutator CPU/wall time, GC CPU/wall time, and maximum residency using their native definitions. GHC supports machine-readable RTS statistics through this interface. [GHC 9.14.1 RTS options](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/runtime_control.html)

For iteration-specific allocation, use `GHC.Stats` snapshots in a separate diagnostic configuration when supported. Whole-process RTS statistics must not be relabelled as measured-iteration statistics.

### JVM measurements

| Metric | Mechanism | Limitation |
|---|---|---|
| Carrier allocation | `com.sun.management.ThreadMXBean.getThreadAllocatedBytes` deltas | Approximate heap allocation; does not include every worker or native allocation |
| Total thread allocation | Supported total-allocation extension, where available | Capability-dependent; record scope |
| Collection count/time | Per-collector `GarbageCollectorMXBean` deltas | Approximate cumulative counters |
| Heap used/committed | `MemoryMXBean` snapshots | Neither is equivalent to native maximum residency |
| Metaspace/code cache | `MemoryPoolMXBean` | Separate from heap and RSS |
| Process CPU/RSS | Supervisor | Includes JVM runtime work |

Check support and enablement explicitly. Unsupported values are `null`, never zero. The allocation interface is the supported `com.sun.management` extension, not a method on the standard `java.lang.management.ThreadMXBean`. [JDK allocation-management API](https://docs.oracle.com/en/java/javase/25/docs/api/jdk.management/com/sun/management/ThreadMXBean.html)

Take counter differences over the measured interval. Collection-time counters are not GC CPU time or a universal stop-the-world pause total; do not subtract their sum from wall time to manufacture “mutator time.” [GC management API](https://docs.oracle.com/en/java/javase/25/docs/api/java.management/java/lang/management/GarbageCollectorMXBean.html)

For concurrent workloads, record allocation coverage:

```text
root carrier only
all registered carriers
process-wide supported estimate
incomplete
```

Do not compare root-only allocation against native whole-process allocation without showing that distinction.

### Dispatch counters

Add default-off diagnostics with defined units:

```text
generated_block_calls
dispatcher_entries
scheduler_dispatches
yield_returns
block_returns
raise_transitions
frames_pushed
maximum_explicit_stack_slots
```

Define a “bounce” as a recorded transfer back to the dispatcher from generated code. Do not use that term interchangeably with a scheduler yield.

Instrument every generated-code invocation path in `Dispatcher`, including its fast loop. Aggregate per carrier or fiber without adding global hot-path locking. Preserve the park-window ownership rules.

Existing `f.yields`, `f.framesPushed`, root allocation counters, and scheduler drive steps can be reported under their existing scopes; they are not automatically whole-program totals.

Counter-enabled runs are diagnostic. Measure their overhead against flag-off execution before using them for quantitative attribution.

## 6. Mode 3: `warm-jit`

### Shared Haskell driver

Use a Haskell iteration driver compiled for both targets. Java launches the program once; it does not repeatedly invoke `Main.run`, relink the JAR, recreate a classloader, or reset the runtime.

Each benchmark provides:

```haskell
prepare :: Params -> IO (Int -> IO Int)
```

The returned function is the requested kernel:

```haskell
runBench :: Int -> IO Int
```

`prepare` handles declared immutable setup. Each kernel invocation creates or resets its owned mutable state and completes all required work before returning.

The common driver performs:

```haskell
{-# NOINLINE blackbox #-}
blackbox :: Int -> Int
blackbox x = x

-- Structural pseudocode; all result and timestamp storage is strict.
runIteration runBench seed = do
  t0 <- getMonotonicTimeNSec
  !result <- runBench (blackbox seed) >>= evaluate
  t1 <- getMonotonicTimeNSec
  pure (result, t1 - t0)
```

Protocol:

1. Parse parameters and prepare immutable inputs.
2. Run `W` warmup iterations.
3. Run `N` measured iterations.
4. Retain every result and timing.
5. Print deterministic result records after the timed region.
6. Write timings to a separate metrics file.
7. Exit through normal product shutdown.

No IO printing, JSON formatting, or sidecar writes occur inside timed kernel intervals.

### Preventing accidental memoization

`NOINLINE` alone does not prevent CAF sharing or loop-invariant elimination.

Require:

- A runtime-supplied seed schedule.
- Genuine seed dependence in the expensive computation.
- Fresh mutable arrays, queues, maps, and thread state where appropriate.
- Full forcing of results before the stop timestamp.
- No top-level lazy benchmark result.
- No retained list of workload outputs beyond the small result vector.
- Joining all spawned workers before returning.
- No benchmark-specific RTS shortcut.

Use the same seed sequence across native, Temurin, and GraalVM:

```text
seed(i) = 1 + ((seed_base + 104729*i) mod 2147483646)
```

Inspect representative optimized Core/JSTG to establish that the intended workload survives optimization. Preserve normal optimization within the kernel.

Do not divide the time of an optimizer-collapsible synthetic loop into fictitious individual operation costs. Report complete kernel invocation latency and declared work units. OpenJDK’s JMH samples illustrate both loop distortion and cross-workload JIT profile contamination. [Loop example](https://raw.githubusercontent.com/openjdk/jmh/master/jmh-samples/src/main/java/org/openjdk/jmh/samples/JMHSample_11_Loops.java), [forking example](https://raw.githubusercontent.com/openjdk/jmh/master/jmh-samples/src/main/java/org/openjdk/jmh/samples/JMHSample_12_Forking.java)

### CAF and resource lifecycle

Do not forcibly clear runtime CAFs between iterations. Keep the normal linked application session alive.

Immutable library CAFs may remain evaluated: that is part of sustained execution. Benchmark work must still depend on the changing seed.

Resources created by the kernel must be released or joined in the kernel. Immutable fixture loading is excluded only when explicitly declared. No `System.gc()` or `performGC` between ordinary timed iterations.

### Warmup policy

Use a separate pilot, excluded from reported comparisons.

For each workload/configuration:

- Minimum five warmup iterations and ten seconds of warmup.
- Maximum thirty warmup iterations or ninety seconds.
- Examine ordered windows for drift and instability.
- Inspect JIT activity for representative hot methods.
- Freeze `W`, input size, and seed schedule before measurement.

A proposed operational stability rule is:

```text
last three non-overlapping windows:
  adjacent median differences <= 5%
  within-window MAD / median <= 10%
```

This is a diagnostic rule, not proof of stationarity. Store the complete time series and compilation evidence.

Use the largest required warmup count across the compared runtimes for the paired experiment, subject to the fork budget. Native runs the same warmup schedule.

Default measurement:

```text
independent paired blocks: 12
measured iterations per fork: 15
one workload per process
```

If warmup does not stabilize within the frozen budget, report:

```text
status = warmup_unresolved
```

Do not select the fastest tail retrospectively or describe the result as steady state.

Cold execution remains useful even when warm-JIT qualification fails.

## 7. Statistical protocol

### Experimental unit and ordering

The independent unit is a fresh process fork, or an independently restarted daemon session.

In-process iterations are correlated subsamples. Do not flatten all iterations into an artificially large independent sample.

For each runtime block:

1. Choose a balanced randomized order of native, Temurin, and GraalVM.
2. Run them sequentially with identical workload parameters.
3. Use the same seed schedule.
4. Preserve the ordering and randomization seed.
5. Record host-load and resource incidents.

Do not run competing benchmark processes concurrently.

### Estimands

For cold execution, use per-process latency.

For warm execution, define the fork statistic as:

```text
mean latency of the N fixed measured kernel iterations
```

Include iterations containing GC pauses. Also report median, MAD, observed quantiles, and the complete series for interpretation.

For paired block `b`:

```text
r_b = JVM fork statistic / native fork statistic
```

Report:

```text
ratio = exp(mean(log(r_b)))
```

Use a paired block bootstrap with 10,000 resamples and a recorded analysis seed to obtain a 95% confidence interval. Resample entire blocks, preserving their runtime pairing.

Report absolute latency and CPU/RSS alongside ratios. Small denominators can produce large ratios with little user-visible impact.

### Regression comparison

`--compare baseline.json` first checks configuration compatibility.

A proposed default materiality threshold is 5%, frozen before candidate measurement:

```text
regression:
  lower confidence bound of candidate/baseline > 1.05

improvement:
  upper confidence bound < 0.95

otherwise:
  inconclusive or below material threshold
```

These are new benchmark-policy defaults, not edits to existing protected thresholds.

If a suite-wide claim depends on many hypothesis tests, apply a declared multiple-comparison correction, such as Holm correction. Clearly distinguish descriptive confidence intervals from family-wise decision rules.

Use fixed sample counts. A wider-than-target interval produces an inconclusive result, not an automatic “pass.” Additional sampling is a separately recorded campaign extension.

### Failures and censored observations

Preserve every:

- Timeout.
- Signal.
- Resource-limit termination.
- Oracle mismatch.
- Compile refusal.
- Missing diagnostic record.
- Warmup failure.
- Host incident.

A timeout is a right-censored observation, not a completed run at the timeout duration. Do not calculate a successful-runtime mean from only the surviving runs.

Any required failed sample prevents an unconditional performance claim for that cell.

Do not remove statistical outliers merely because they are slow. An externally verified host incident may invalidate a complete paired block under a preregistered rule; retain the block and the reason.

Suite aggregates use a fixed workload set. Report its coverage denominator. Never let missing slow benchmarks improve an aggregate.

## 8. Input calibration

The requested ranges are calibration targets:

```text
native kernel: approximately 50–500 ms
JVM kernel: approximately 0.2–10 s
```

They are not established measurements or guaranteed simultaneous constraints.

Procedure:

1. Start from the corpus parameter below.
2. Use at most eight bounded pilot size adjustments.
3. Prefer a native `O1` kernel duration near 100 ms.
4. Check the same input on both JVMs.
5. Freeze one input for all compared implementations and revisions.
6. Record input generation, size, seed, and pilot evidence.

Scale repetitions geometrically for linear kernels. Adjust depth or problem size cautiously for exponential kernels.

If no shared input satisfies both ranges, keep:

- A primary native-calibrated workload with explicit JVM timeout/censoring.
- An optional separately named small diagnostic workload.

Never use smaller JVM inputs and divide by operation counts to imply equivalent performance.

Fixed macro workloads, such as parsing 1 MiB or compiling Hello, retain their declared task size even when outside the target duration range.

## 9. Curated corpus: 25 benchmark families

All programs are repository-owned, deterministic, and offline. Each directory contains source, dependency declarations, parameter bounds, and a manifest.

Unless stated otherwise:

- Arithmetic uses explicit `Int64` or `Word64`.
- `Int` is verified to be 64 bits.
- Seeds are provided at runtime.
- Results are strict.
- Kernels print nothing.
- The driver prints decimal results with LF endings.
- Package versions and source modules are identical across targets.
- Checksums use a documented noncryptographic modular fold, not an unspecified `hash`.

Define the fold:

```text
mix(c, x) = (1664525*c + x + 1013904223) mod 2^64
result(c) = c bitwise-and 0x7fffffff
```

Every family must additionally check its structural invariants. A checksum is an output oracle, not a substitute for those assertions.

### Tier 1: Core evaluation, recursion, closures, and ADTs

| # | ID and initial parameters | Exact workload and result |
|---|---|---|
| 1 | `tail-sum`, `n=1,000,000` | Strict tail recursion over `Int64`: add `i xor seed` for `i=1..n`, returning the masked accumulated sum. Include a separately named `integer-tail` variant using the same recurrence over `Integer`. The latter connects more directly to `T5920`. |
| 2 | `collatz`, `starts=10,000` | For starts `1 + ((seed+i) mod 1,000,000)`, perform ordinary Collatz transitions to 1 using `Int64`. Sum transition counts and terminal values. Reject arithmetic overflow or a per-start safety-bound breach; do not silently truncate sequences. |
| 3 | `fib`, `n=26` | Naive non-tail `fib 0=0; fib 1=1; fib n=fib(n-1)+fib(n-2)`. Evaluate at `n + seed mod 2`; force the result. No memo table or iterative replacement in the source. |
| 4 | `tak`, `(x,y,z)=(18,12,6)` | Standard Takeuchi function: if `x<=y`, return `z`; otherwise recursively evaluate `tak (tak (x-1) y z) (tak (y-1) z x) (tak (z-1) x y)`. Add the same `seed mod 2` offset to all inputs. |
| 5 | `higher-order-pap`, `items=50,000` | Build a seed-dependent list of partially applied three-argument functions. Select them cyclically and apply through a separately compiled `NOINLINE` application boundary. Strictly fold their outputs. Include a distinct fusion-friendly `map`/`foldl'` variant; do not combine its timing with the opaque-PAP variant. |
| 6 | `thunk-sieve`, `primes=600` | Local lazy sieve: repeatedly emit the head and filter its multiples from the tail. Build the source stream from a seed-dependent lower bound of 2 or 3. Force the first `primes` outputs and fold them. No global prime-list CAF. |
| 7 | `nqueens`, `board=10` | Row-by-row list backtracking. A candidate column is valid iff it differs from every earlier column and diagonal. Enumerate columns in a seed-selected cyclic order; count all solutions. No bitboard substitution. |
| 8 | `rb-tree-map`, `keys=10,000` | Local strict red-black tree with standard four insertion-balancing cases, overwrite-on-duplicate semantics, and blackened root. Insert keys `nextLCG(seed,i) mod (2*keys)` with value `i`; perform lookup passes and an inorder fold. Verify ordering, root color, red-child constraints, and equal black height. |

For `higher-order-pap`, define the function family explicitly:

```haskell
f a b x = (x + a) * 33 + b
```

Construct partial applications from runtime values and retain them in a list. Preserve the opaque boundary for the PAP variant only.

For `rb-tree-map`, keep a local implementation so the core ADT benchmark does not silently become a package comparison. A pinned `Data.Map.Strict` variant may be added under the same family with a distinct result key.

These workloads investigate trampoline, stack, allocation, and dispatch costs. They do not establish that any one mechanism dominates.

### Tier 2: Primops, memory, bignum, and serialization

| # | ID and initial parameters | Exact workload and result |
|---|---|---|
| 9 | `bytearray-compare-copy`, `bytes=262,144`, `rounds=16` | Allocate and fill two mutable byte arrays with `(index+seed) mod 251`. Freeze the comparison inputs. Measure equal comparisons, first-byte differences, last-byte differences, and nonoverlapping copies as separate subvariants. Force comparison signs and a full destination checksum. Use the pinned `compareByteArrays#` and copy primops through small local wrappers. |
| 10 | `addr-scan-copy`, `bytes=262,144`, `rounds=16` | Allocate owned buffers, write a seed-dependent `Word8` pattern, copy nonoverlapping regions, then read and checksum every byte through `Ptr`/`Storable` operations lowering to address primops. Allocate/free within the invocation; never expose addresses in output. |
| 11 | `bignum-arith-show`, `bits=4096`, `rounds=32` | Two independent subvariants. `arith`: construct seed-dependent multi-limb values, multiply, and reduce modulo `2^bits-159` each round. `show`: render `2^bits + seed`, force every decimal character, and fold its digits. Add a separately labelled `bits=1,048,576, seed=0` sentinel corresponding to `T22671`; it may timeout. |
| 12 | `integer-divmod`, `bits=256`, `pairs=2000` | Generate signed numerators and nonzero signed denominators around powers of two. Evaluate both `quotRem` and `divMod`; check reconstruction, remainder bounds, and sign laws. Fold quotient/remainder residues. Related to `T8726`. |
| 13 | `carry-overflow`, `pairs=100,000` | Cycle through zero, one, extrema, powers of two, neighbors, and seeded words. Execute `plusWord2#`, `addIntC#`, and `subIntC#`; compare each result/carry with an `Integer` reference computation inside the workload. Fold results and flags. Related to `CarryOverflow`. |
| 14 | `bytestring-builder-binary`, `records=10,000` | For record `i`, encode a `Word64` ID, `Word32` tag, and 32-byte seeded payload using explicitly little-endian `Data.ByteString.Builder` operations. Materialize all chunks, decode with local bounds-checked readers, and verify round-trip fields. Fold the complete encoded stream. |
| 15 | `word-bitops`, `words=1,000,000` | Generate words with `next(x)=6364136223846793005*x+1442695040888963407 mod 2^64`. Compute popcount, leading/trailing zero counts, byte swap, and narrow/widen conversions; mix every result. Include explicit zero and extrema cases. A separate wrapper variant compares selected primops with pinned wrappers, relating to `foundation`. |

Use these safeguards:

- Byte-array comparisons consume only the specified comparison semantics, ordinarily sign, rather than assuming a particular negative magnitude.
- Address allocation and copying remain within owned bounds.
- Signed division excludes zero denominators.
- Negative-to-`Natural` conversions are absent.
- `Natural` arithmetic is an explicit additional subvariant of family 11.
- No special bignum implementation is substituted just for benchmarking.
- `bytestring` comes from the pinned supported package closure. If only Stage 2 shims are available, name that configuration separately.
- Family 15 is not labelled as a reproduction of `T23071`.

### Tier 3: Concurrency, STM, exceptions, and FFI

| # | ID and initial parameters | Exact workload and result |
|---|---|---|
| 16 | `mvar-pingpong`, `rounds=10,000` | Two workers exchange a strict integer through two empty MVars. Each transfer increments it once. Parent waits for both workers and checks the final value against the exact transfer count. |
| 17 | `thread-ring`, `threads=32`, `hops=20,000` | One token traverses a ring of MVars; each hop increments a strict counter. A stop token is propagated to terminate every worker. Join all workers and check the exact final counter. |
| 18 | `stm-contended-bank`, `workers=4`, `transfers=2000` | Workers perform fixed transfers around a shared account ring. Debit and credit occur in one transaction. Separate deterministic rounds force `retry` and `orElse` through barrier-controlled empty/nonempty accounts. Verify conserved funds, nonnegative balances, completed transfer counts, and joined workers. |
| 19 | `atomic-primops-cas`, `workers=4`, `increments=5000` | Workers share one initialized integer array cell. Each operation performs a CAS-loop increment and a `fetchAddIntArray#` increment. Read with `atomicReadIntArray#`; verify final value `seed + 2*workers*increments`. Retry counts are diagnostics, not deterministic stdout. |
| 20 | `exception-catch-unwind`, `depth=64`, `rounds=2000` | `sync`: recurse through explicit Haskell frames, throw at the bottom, catch at the outer boundary, and verify cleanup. `async`: use ready/ack barriers and a masked setup to deliver `throwTo` to a worker and join it. Keep the non-allocating-loop cancellation case as a separate `O0` subvariant with a bounded watchdog. |
| 21 | `ffi-downcall-upcall`, `calls=10,000` | Separate `unsafe-downcall`, `safe-downcall`, `callback`, and `foreignptr-finalize` subvariants using one allowlisted hashed C library. C downcall returns an unsigned arithmetic transform; callback invokes a Haskell function synchronously; explicit `finalizeForeignPtr` verifies exactly-once cleanup. |
| 22 | `thread-enumerate`, `workers=32`, `enumerations=2000` | Keep known worker ThreadIds alive behind barriers. Repeatedly call `listThreads`, force the returned list, and verify membership of all owned workers. Fold only deterministic membership results. Release and join workers. Related to `T23071`; do not print nondeterministic ThreadIds. |

Concurrency rules:

- Parent/worker barriers determine logical order where output depends on ordering.
- No timing-dependent stdout.
- No reliance on a sleep “probably” letting another worker start.
- All workers finish before the timer stops.
- Timeouts classify failures; their delay is not treated as useful compute.
- One capability is the baseline for both runtimes.

For family 21, use a small C11 library with public fixed-width types and established FFI paths. Compile it once outside measured runtime intervals. Package or bind the exact same hashed implementation for both targets.

Explicit finalization measures deterministic cleanup. It does not measure naturally occurring GC-finalizer latency or establish reachability equivalence.

### Tier 4: Macro and compiler workloads

| # | ID and initial parameters | Exact workload and result |
|---|---|---|
| 23 | `json-parse-render`, `fixture=1 MiB` | Parse a frozen valid JSTG JSON fixture with the repository’s `Jstg.Json.parseJson`, traverse the complete `JVal`, render it with the benchmark renderer, parse the result again, and check structural equality. Fold rendered bytes and node counts. |
| 24 | `self-compile-hello` | Compile the fixed Hello program through the compiler matrix. Separate `backend-jstg` from `source-composite`. Verify produced program output and required Stage 1/Stage 2 identity. |
| 25 | `compile-module-graph`, `modules=16`, `functions/module=32` | Generate a fixed acyclic module graph with strict arithmetic functions, local ADTs, cross-module references, and a deterministic Main checksum. Compile from clean application outputs; execute the result for the oracle gate. |

For family 23:

- Generate a real admitted JSTG document from a deterministic Haskell source generator.
- Target 0.9–1 MiB of structural JSON, then use trailing JSON whitespace to reach exactly 1,048,576 bytes.
- Freeze the resulting fixture and generator hashes.
- Vary a designated same-width seed-bearing value per iteration.
- Load the immutable bytes outside the kernel, but include fresh string construction, parsing, traversal, and rendering inside it.
- The renderer preserves object order and duplicate keys, renders numbers using retained numeric text, emits valid escapes, and does not sort keys.
- Use a fixture containing ASCII strings and explicit escape cases so rendering behavior is fully specified.

`Jstg.Json` preserves object order and duplicates; the benchmark must not silently canonicalize them away.

The Hello source is:

```haskell
module Main where

main :: IO ()
main = putStrLn "Hello, benchmark!"
```

For family 25, define module functions as a deterministic recurrence with module/function indices and a runtime seed. Freeze generated sources before measurement. If Stage 2 cannot compile the graph, retain an unsupported/refused result rather than replacing it with Hello.

Families 24–25 are compiler workloads. Their warm mode refers to a supported persistent compiler session, not to repeatedly launching compiler subprocesses inside a Haskell kernel.

## 10. Compile-time matrix

### Compiler identities

| ID | Invocation category | Timed boundary |
|---|---|---|
| `native-ghc` | GHC 9.14, `-O0/-O1/-O2` | Source through linked native executable |
| `jvm-stage1-cli` | Native JVM-GHC, explicitly `--no-daemon` | Source through executable JAR |
| `jvm-ghcd` | Native Haskell/C product daemon | Client request through completed artifact and response |
| `jvm-stage2` | `java -jar ghc-on-jvm.jar` | JSTG through executable JAR |
| `jvm-java-batch` | `UpstreamTestsuiteBatchDriver` | Separate optional Java backend result |

The four required compiler categories remain visible. The Java batch compiler is an additional implementation within the warm-backend comparison, not a replacement for product `ghcd`.

### Representative commands

```sh
"$NATIVE_GHC" -O1 -rtsopts \
  -outputdir "$OUT/native-objects" \
  -o "$OUT/program" Main.hs
```

```sh
"$STAGE1" --no-daemon -O1 --prune \
  --repo-root "$REPO" \
  -o "$OUT/program.jar" Main.hs
```

```sh
"$STAGE1" --daemon-serve \
  --daemon-cores 1 \
  --socket "$OUT/ghcd.sock" \
  --idle-timeout-ms 300000 \
  --repo-root "$REPO"
```

```sh
"$STAGE1" --daemon --socket "$OUT/ghcd.sock" \
  -O1 --prune --repo-root "$REPO" \
  -o "$OUT/program.jar" Main.hs
```

```sh
"$JAVA" -jar "$STAGE2_JAR" \
  --repo-root "$REPO" \
  --prune -o "$OUT/program.jar" Hello.jstg.json
```

Actual executable and input paths must be absolute and recorded. Resolve toolchain paths from accepted manifests; do not install or fetch missing dependencies during a timed run.

### Stage 2 interpretation

Report two distinct measurements:

```text
stage2.backend:
  identical frozen Hello.jstg.json -> executable JAR

stage2.source_composite:
  pinned native frontend Hello.hs -> JSTG
  followed by Stage 2 JSTG -> executable JAR
```

The source-composite row includes the native frontend in its total. It must not be called a JVM-hosted Haskell frontend.

Stage 2 `-O1` does not optimize an already emitted JSTG document. Bind the optimization label to the frontend invocation that generated that document.

Record whether Stage 2 pruning uses:

```text
default host-assisted prune
--pure-haskell-prune
```

These execute different implementations and require separate keys.

### Compile-phase boundaries

Add default-off timers to the actual selected compiler paths:

```text
driver_init
frontend
input_read_parse
admission
codegen
prune
jar_assemble
artifact_write_close
other
```

The requested coarse matrix is:

```text
frontend:
  .hs -> normalized .jstg.json

admission+codegen:
  .jstg.json -> .class and .link.json

prune:
  reachability and removal/transformation of unused material

jar-assemble:
  archive construction, compression, writing and close
```

Use nested spans where operations overlap. Count disk input/output in a declared phase. Do not compute phases by subtracting unrelated commands.

The Java compiler already has `--trace-phases`; adapt its fields into the suite schema. Existing `PipelineTiming.hs` is a possible implementation pattern, not evidence that every native compiler CLI already supports timing flags.

Native GHC does not have the same stages. Report its total, frontend/backend diagnostics where available, object production, and native linking without pretending those are identical to JVM admission/pruning.

### Cache configurations

Define separate cases:

1. **Clean application build:** empty application output directories; installed compiler/package closure reused.
2. **Warm daemon, clean application build:** warm server and immutable boot cache; fresh application outputs.
3. **Incremental/no-op build:** optional, explicitly separate.
4. **Backend-only:** frozen JSTG input.
5. **Source-composite:** frontend and backend both timed.

For warm daemon measurements, vary output directories and verify that application compilation actually occurs. Record cache hits and misses rather than inferring them from latency.

### Daemon accounting

Client resource usage does not measure server compilation.

Collect:

- Client end-to-end latency.
- Server request queue time.
- Server service time.
- Per-stage server spans.
- Server CPU deltas.
- Frontend child CPU/resource usage.
- Sampled simultaneous process-tree RSS peak.
- Daemon startup/readiness cost.
- Completed request count.

Run only one request at a time for the latency baseline.

Also report session amortization:

```text
amortized_time(K) =
  (daemon startup + sum of K request latencies + shutdown) / K
```

Use declared `K`, such as 1, 10, and 100. These measurements remain distinct from warm-request latency.

Restart daemon sessions between independent statistical blocks.

## 11. Artifact footprint

For every successful compilation, record:

| Artifact | Required accounting |
|---|---|
| Native executable | Logical file bytes, allocated disk bytes, debug/stripping policy |
| Unpruned standalone JAR | Complete compressed bytes |
| Pruned standalone JAR | Complete compressed bytes |
| App-only thin JAR | App bytes plus a separately itemized required runtime/dependency closure |
| Intermediate outputs | JSTG bytes, generated class bytes, metadata bytes |
| Installed toolchain | Compiler, boot archive, native assets, dependencies, and JDK/native runtime assumptions |

Break JAR entries into disjoint categories:

```text
application classes
boot/library classes
link metadata
JVM RTS
third-party dependencies
native libraries
licenses and manifests
ZIP overhead
```

Report compressed and expanded bytes, entry count, generated class count, and method/code-size summaries.

The thin JAR is an **analytical footprint** until an actual supported thin-launch contract exists. Do not report it as equivalent standalone deployment.

Native binaries may rely on dynamic libraries; JARs rely on an installed JDK. Show both application artifact size and deployment closure assumptions.

Preserve deterministic-emission requirements. Stage 1/Stage 2 byte identity remains required where already asserted. Native-versus-JVM binaries are compared behaviorally, not byte-for-byte.

Compiler completion means successful close and process/request completion, not guaranteed durable media persistence. If durability is studied, add a separately labelled synchronization experiment.

## 12. Harness layout and CLI

```text
benchmarks/
  suite/
    manifest.json
    calibration/
      baseline-inputs.json
    tier1/
      tail-sum/
      collatz/
      fib/
      tak/
      higher-order-pap/
      thunk-sieve/
      nqueens/
      rb-tree-map/
    tier2/
      bytearray-compare-copy/
      addr-scan-copy/
      bignum-arith-show/
      integer-divmod/
      carry-overflow/
      bytestring-builder-binary/
      word-bitops/
    tier3/
      mvar-pingpong/
      thread-ring/
      stm-contended-bank/
      atomic-primops-cas/
      exception-catch-unwind/
      ffi-downcall-upcall/
      thread-enumerate/
    tier4/
      json-parse-render/
      self-compile-hello/
      compile-module-graph/
    fixtures/
    oracle/
      manifest.json
  harness/
    BenchmarkHarness.hs
    BenchLauncher.java
    native_main.c
    bench_supervisor.c
    compile_adapters.py
    collectors.py
    protocol.py
    statistics.py
    jfr_hotlist.py
    schema/
      suite-manifest-v1.schema.json
      sample-v1.schema.json
      summary-v1.schema.json
    jfr/
      benchmark.jfc
scripts/
  run_native_vs_jvm_bench.py
tests/
  bench/
    ...existing tests...
    test_native_vs_jvm_protocol.py
    test_native_vs_jvm_statistics.py
    test_native_vs_jvm_supervisor.py
```

Python is permitted here as repository validation/orchestration tooling under `INV-COMP-006`. It must not become a dependency of a shipped compiler, launcher, daemon, or generated program.

Generated artifacts, logs, JFR files, and raw samples go to an explicitly owned directory outside the repository, following the existing benchmark convention.

### CLI

```text
--tier 1|2|3|4|all
--only ID[,ID...]
--mode cold|phase|warm
--opt O0|O1|O2
--jvm temurin|graal|both
--compiler native|stage1|ghcd|stage2|java-batch|all
--compile
--compile-scope source|backend|both
--artifact pruned|unpruned|both
--profile native|pure
--forks N
--warmup W
--iterations N
--seed INTEGER
--calibrate
--input-manifest PATH
--jfr
--jfr-threshold RATIO
--perf
--json PATH
--compare BASELINE.json
--out ABSOLUTE_DIRECTORY
--budget-seconds SECONDS
--resume MANIFEST
```

Aliases:

```text
cold  -> cold-e2e
phase -> phase-split
warm  -> warm-jit
```

`--jfr` enables threshold-triggered diagnostic reruns, not profiling of the headline samples.

Examples:

```sh
nix develop -c make bench-native-vs-jvm \
  BENCH_ARGS="--tier 1 --mode warm --opt O1 --jvm both --out /private/tmp/ghc-jvm-bench"
```

```sh
nix develop -c python3 scripts/run_native_vs_jvm_bench.py \
  --only self-compile-hello \
  --compile --compiler all --compile-scope both \
  --out /private/tmp/ghc-jvm-compile-bench \
  --json /private/tmp/ghc-jvm-compile-bench/summary.json
```

### Make targets

```make
.PHONY: bench-native-vs-jvm bench-native-vs-jvm-check

bench-native-vs-jvm: ## Run the selected bounded native/JVM benchmark campaign
	$(PYTHON) scripts/run_native_vs_jvm_bench.py $(BENCH_ARGS)

bench-native-vs-jvm-check: ## Check benchmark protocol, collectors, and focused smoke
	$(PYTHON) -m unittest discover -s tests/bench
```

Running measurements should not silently rebuild an entire compiler or bootstrap Stage 2. Missing prerequisites produce a concrete preparation command and a missing-prerequisite result.

The existing foundation test can bootstrap Stage 2 if absent; do not invoke that bootstrap behavior inside a timed campaign.

## 13. Raw evidence contract

Use append-only JSONL for raw observations and a separate derived summary.

Each raw record includes:

```text
schema/version
campaign/block/fork/iteration IDs
benchmark ID and variant
source/input/seed hashes
compiler and artifact identity
mode and instrumentation
complete sanitized argv
effective runtime configuration
host/environment identity
start/end clock domains
raw wall/CPU/RSS measurements
raw phase spans
allocation/GC counters with scope
stdout/stderr paths, lengths and hashes
exit/signal/resource outcome
oracle result
measurement eligibility
```

Example shape:

```json
{
  "schema": "ghcjvm-native-jvm-sample-v1",
  "benchmark": "tail-sum",
  "mode": "warm-jit",
  "runtime": "temurin-c2",
  "block": 3,
  "fork": 3,
  "iteration": 7,
  "input_manifest_sha256": "...",
  "artifact_sha256": "...",
  "warmup": false,
  "wall_ns": 123456789,
  "allocation": {
    "bytes": null,
    "scope": "unavailable"
  },
  "outcome": {
    "kind": "exit",
    "code": 0
  },
  "oracle": {
    "stdout_equal": true,
    "exit_equal": true
  },
  "measurement_eligible": true
}
```

Numbers above are illustrative schema values, not measurements.

Derive configuration from actual argv and runtime observations. The older benchmark helper’s default metadata must not be copied blindly: metadata defaults are not proof that those flags were used.

Record dirty-source hashes for files relevant to a run. A Git commit alone does not identify a dirty working tree.

Retain exact binary stdout bytes. Use hashes for indexing, but perform byte comparison for the oracle gate.

## 14. Differential oracle gate

A timing is accepted only after the corresponding program passes the native differential oracle.

### Runtime gate

For each workload, parameter set, optimization level, and seed schedule:

1. Compile and run the pinned native reference.
2. Require its declared successful exit and structural assertions.
3. Store its exact stdout bytes and exit outcome.
4. Run the JVM artifact.
5. Compare stdout byte-for-byte and compare exit outcome.
6. Accept timing only if both match.

No whitespace normalization, line sorting, stderr filtering into stdout, or replacement of expected output after failure.

Warm runs emit the complete deterministic result vector after timing. The native reference uses the same `W`, `N`, and seeds.

Instrumentation goes to sidecars. It must not alter application stdout.

A failed timed run remains in the raw database with:

```text
measurement_eligible=false
```

### Compiler gate

Compiler stdout may legitimately differ between implementations. Compilation timing acceptance therefore requires:

- Successful compiler/request status.
- No refused bindings.
- Complete output artifact.
- Successful execution of the produced program.
- Exact produced-program stdout/exit agreement with native.
- Required deterministic identity checks.

A Java batch response containing `status:"ok"` and nonempty `refused` is not accepted.

For Stage 1/Stage 2 Hello, preserve the existing pruned and unpruned JAR identity checks. Broader compatibility requires additional evidence.

### Oracle ownership

Oracle sources, expected outputs, parameter meaning, and performance decision thresholds are protected inputs.

Benchmark authors may propose new workloads and freeze their initial references before comparison. An optimization author must not edit the reference or reduce the workload after observing a failure.

Original stock test outcomes remain unchanged. A successful smaller kernel is not a reclassification of its associated upstream failure.

## 15. Automatic JFR and native profiling

### Trigger

After a correct unprofiled warm comparison:

```text
if warm JVM/native ratio > configured threshold:
    enqueue diagnostic rerun
```

Default proposed threshold: `5.0`.

Record whether the point estimate or confidence interval triggered profiling. Profiling may be exploratory even when the ratio is statistically uncertain.

Do not rerun the entire corpus under JFR.

### JFR launch

Use a bounded recording:

```text
-XX:StartFlightRecording=name=bench,settings=/abs/benchmark.jfc,\
filename=/abs/run.jfr,dumponexit=true,maxsize=128m
```

The pinned `java` launcher documents the recording options. Verify support on each selected JDK. [JDK 25 launcher options](https://docs.oracle.com/en/java/javase/25/docs/specs/man/java.html)

Because current re-exec forwards only approved options, arbitrary JFR flags may disappear from the final image.

For diagnostics, use the existing verified post-grant route:

```text
java -Xrs -Dghcjvm.reexec.xrs=true \
     [JFR options] \
     -jar program.jar [warm arguments]
```

The product still validates the actual grant. Label this launch as a diagnostic single-image configuration; do not mix its startup latency with normal `java -jar` measurements.

Do not broaden production flag forwarding merely to make profiling convenient.

### Recording contents

Enable bounded collection of available events for:

- Execution samples.
- Compilation and deoptimization.
- Class loading.
- Allocation samples.
- GC and pause events.
- Monitor contention and thread parking.

Record warmup and measurement boundaries so analysis can restrict hot lists to the measured interval. Custom benchmark events are diagnostic-only and must remain outside hot loops.

Extract:

```sh
jfr summary run.jfr
jfr print --json --stack-depth 64 \
  --events jdk.ExecutionSample,jdk.NativeMethodSample,jdk.Compilation,jdk.Deoptimization \
  run.jfr
```

Use event availability checks for each JDK. The JFR CLI supports JSON extraction and event filtering. [JFR command reference](https://docs.oracle.com/en/java/javase/25/docs/specs/man/jfr.html)

### Hot-list output

Generate:

```text
hot-methods.csv
hot-generated-classes.csv
hot-bytecode.txt
compilation-summary.json
allocation-summary.json
gc-summary.json
```

For hot methods, report:

```text
class/method/descriptor
sample count and sample share
self and inclusive attribution
compiled state/compiler where observed
artifact hash
```

Use `javap -c -p` on the exact generated classes. Map generated module/method/block information back through retained `.link.json` and compiler metadata where possible.

Do not claim exact Haskell-function attribution when several blocks share one JVM method. Sampling identifies candidates, not exact per-call cost.

### Native profiling

On Linux, use user-permitted `perf stat` and `perf record` for diagnostic reruns. On macOS, use available process-scoped profiling tools. Never require root or change host-wide profiling permissions.

Keep native profiling and GHC cost-centre builds separate from the unprofiled baseline. They can change code generation and runtime behavior.

Profiling outputs explain hypotheses. Improvements still require unprofiled before/after measurements on both JVM flavours.

## 16. Resource supervision

Reuse the repository’s established sandbox and owned-process cleanup mechanisms.

Required policy:

- Exactly one heavy build/test/benchmark job at a time.
- Offline execution.
- Sanitized environment.
- Restricted generated-program filesystem access.
- Allowlisted hashed FFI libraries.
- No unrelated process termination.
- No automatic cache deletion to satisfy a limit.

Proposed lower suite limits, subject to existing stricter policies:

| Scope | Default bound |
|---|---:|
| Individual cold runtime | 30 seconds wall |
| Warm runtime fork | 300 seconds wall |
| Compile request | 300 seconds wall |
| Calibration | 8 adjustments per workload/configuration |
| Diagnostic JFR | 128 MiB per recording |
| Stdout | 1 MiB per run |
| Stderr/diagnostics | 16 MiB per run |
| Campaign shard | 2 hours; never exceed the applicable 4-hour hard cap |

Validate the planned `W`, `N`, and input against the fork bound before launch. A long fixed macro workload may need a separately declared bounded profile; do not silently raise its cap after failure.

Use an explicit heap ceiling, initially at most the existing 1 GiB packaged-runtime default where applicable, and the repository’s CPU ceiling of at most four logical processors. Heap ceilings do not substitute for process-tree memory monitoring.

Honor host memory thresholds:

```text
70%: incident
80%: stop admitting new work
88% or sustained swap thrashing: terminate owned work and diagnose
```

Preserve class-emission limits, including constructor/run sharding and constant-pool/method limits.

A full 25-family, three-runtime, multi-optimization campaign can exceed one shard. Materialize a bounded schedule and resume it from immutable manifests. Do not launch an unbounded Cartesian product.

Log concise supervisor progress outside benchmark processes. A quiet kernel is not evidence of a stalled supervisor.

## 17. Implementation sequence and acceptance

### Slice 1: Correct cold measurements

Implement:

- Manifest/schema.
- Bounded supervisor.
- Native and JVM build adapters.
- Byte-exact oracle gate.
- `tail-sum`, `mvar-pingpong`, and Hello.
- Temurin and GraalVM configuration discovery.
- Cold wall/CPU/RSS collection.

Acceptance: real native and packaged-JAR execution, valid raw records, matching output/status, and demonstrated timeout cleanup.

### Slice 2: Phase attribution

Reuse `StartupTimings`; add only missing observation boundaries and native diagnostics.

Acceptance:

- Normal packaged re-exec remains intact.
- Both images are retained.
- Nested phases do not double count.
- Clock domains and residuals are explicit.
- Flag-off behavior preserves output and exit semantics.
- Missing trace files are detected rather than interpreted as zero cost.

Commit instrumentation before optimization work.

### Slice 3: Warm shared driver

Implement seed schedules, strict result consumption, immutable setup declarations, worker cleanup, and fork-level analysis.

Acceptance:

- Repeated runs perform fresh seed-dependent work.
- No repeated linking or runtime initialization inside the loop.
- Native/JVM result vectors match.
- Unresolved warmup is represented explicitly.
- An intentionally memoized test fixture is detected by protocol checks.

### Slice 4: Compile matrix and footprint

Add Stage 1 cold, product daemon, Stage 2 backend/composite, and separate Java batch variants.

Acceptance:

- Cold Stage 1 cannot silently use a daemon.
- Daemon measurements include server work.
- Stage 2 does not claim `.hs` frontend support.
- Artifact behavior is checked before compile timing is accepted.
- Pruned/unpruned and thin analytical sizes are distinctly labelled.

### Slice 5: Full corpus and profiling

Implement all 25 families, freeze calibrated inputs, then add automatic diagnostic reruns.

Acceptance:

- Every requested family has source, bounds, dependencies, and an oracle.
- Both JVM flavours are exercised or visibly unavailable.
- Failures and unsupported configurations remain in the report.
- JFR runs are excluded from headline timing.
- Original stock tests and existing thresholds remain unchanged.

Focused harness tests must cover:

- Nanosecond/unit conversion.
- RSS unit normalization.
- Exit versus signal distinction.
- Descendant cleanup.
- Output-limit handling.
- Oracle mismatch.
- Missing/truncated metrics.
- Re-exec image accounting.
- Nested phase accounting.
- Unsupported MXBean values.
- Daemon client/server separation.
- Paired-block statistical resampling.
- Incompatible baseline rejection.

Use a short end-to-end smoke for implementation changes. Full Goal 0018 completion and optimization qualification remain separate claims requiring their actual technical evidence.

The resulting report must let a reader answer four independent questions: **How long does compilation take? How much is shipped? How long does a fresh invocation take? How fast does the same Haskell workload run after warmup?** Each answer must carry its own measured boundary, uncertainty, correctness gate, and explicit limitations.