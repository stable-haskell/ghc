# Conformance and validation plan

## 1. Test evidence hierarchy

1. Structural/schema validation.
2. Independent semantic validators and invariants.
3. JVM verifier and classfile-tool checks.
4. Native-GHC differential execution for specified behavior.
5. Metamorphic/property tests where exact output is insufficient.
6. Deterministic scheduler/JMM state-machine tests.
7. Protected regression corpus not writable by the implementation slice.
8. Package and real-program qualification.
9. Multi-platform FFI and runtime qualification.
10. Reproducible release replay.

No single layer certifies the system.

## 2. Corpus structure

```text
test/
  positive/
  negative/
  regression/
  differential/
  verifier/
  scheduler/
  reachability/
  ffi/
  packages/
  performance/
oracle/
  manifests/
  normalizers/
  expected/
  protected/        # not writable by ordinary implementation slices
```

## 3. Differential runner

For each case, record:

```text
case ID and source hash
GHC profile and exact compiler flags
JVM profile and flags
stdin/files/environment fixture
native exit/stdout/stderr/artifacts
JVM exit/stdout/stderr/artifacts
normalization steps and version
comparison classification
seed and timeout/resource limits
```

Nondeterministic fields are normalized only through reviewed rules with their own tests. Scheduler-sensitive tests compare permitted outcome sets and invariants, not one accidental order.

## 4. Critical semantic suites

### Laziness and sharing

- repeated forcing and exactly-once effects under controlled unsafe tests;
- recursive/cyclic structures;
- selector and function thunks;
- black-hole contention;
- exception during update;
- indirection chains;
- CAF concurrency and failure.

### Stack and exceptions

- deep recursion without host overflow;
- catchable logical stack overflow;
- stack capture/source frames;
- synchronous exception through every frame kind;
- async delivery at allocation, loop poll, block, FFI return, and direct-call bounce;
- competing `throwTo` requests;
- masked interruptible/uninterruptible operations;
- `noDuplicate#` and observable `unsafePerformIO` regression cases.

### Scheduler

- MVar FIFO/single wakeup and cancellation races;
- `throwTo` rendezvous;
- fiber termination while sender waits;
- capability migration/affinity;
- bound-thread native identity;
- sparks and work stealing invariants;
- timer and I/O cancellation.

### STM

- validation conflicts;
- retry watch/wakeup;
- `orElse` branch behavior;
- async exception cleanup;
- nested/large transactions;
- starvation/livelock bounded tests.

### Reachability

Use all cases in `REACHABILITY-AND-GC.md`, plus randomized bounded weak/resource graphs with an independent reference model.

### Memory and atomics

- alignment/endian access;
- freeze/shrink identity;
- CAS/fetch operations;
- acquire/release/volatile behavior via litmus tests;
- pinned storage migration and aliases;
- stable name/pointer lifetime.

### FFI

- scalar/layout conformance;
- callbacks/reentrant callbacks;
- callbacks from foreign native threads;
- safe/unsafe/interruptible scheduling;
- bound-thread requirements;
- pointer ownership and negative lifetime tests;
- exceptions across callback boundary;
- native library load allowlist.

## 5. JSTG and bytecode tests

- golden canonical JSTG from pinned frontend fixtures;
- negative malformed/referential/representation/control/trace/safe-point bundles;
- deterministic output under randomized frontend hash-map/process/path conditions;
- classfile verifier and stack-map tests;
- adversarial large methods/constants/classes and deterministic splitting;
- invalid symbol/link/profile diagnostics;
- hidden/duplicate classloader scenarios.

## 6. GHC testsuite triage

Goal 0017 classifies tests by:

- frontend-only and expected to pass before JVM codegen;
- runtime/primop specified;
- native backend/Cmm/object-layout specific;
- OS/native-profile specific;
- compiler API/plugin specific;
- performance/profiling specific;
- unsupported with rationale.

Never report a raw percentage without the classification denominator and exclusions.

## 7. Property and fuzz tests

All fuzzing is bounded, seeded, sandboxed, and reproducible. Useful generators:

- well-typed small JSTG programs;
- invalid JSTG mutations;
- closure/update state schedules;
- explicit-stack frame sequences;
- MVar/STM scheduler traces;
- weak/resource graphs;
- FFI layouts within supported ABI.

A found failure becomes a minimized permanent regression.

## 8. Performance tests

Preserve early baselines but gate optimization until Goal 0017 correctness. Measure:

- startup/class loading/metaspace;
- strict numeric loops;
- allocation-heavy lazy graph reduction;
- known versus unknown calls;
- direct-call bounce frequency;
- scheduler throughput/latency;
- HRP pause and retention;
- TH worker startup/reuse;
- FFI transition/callback cost;
- representative packages/programs.

Every benchmark records warmup, JVM flags, GC, machine, profile, commit, variance, and raw samples.
