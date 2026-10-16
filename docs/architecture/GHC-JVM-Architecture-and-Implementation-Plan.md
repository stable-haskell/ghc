# GHC Haskell on the JVM — architecture and implementation plan

- **Status:** implementation baseline
- **Date:** 2026-08-20
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Initial profile:** `stable-ghc-9.14` on `github:stable-haskell/ghc` (ADR 0007); JDK 25; jvm64
- **Execution model:** one Grok governor, bounded isolated subagents

## 1. Purpose

Build a compiler and runtime capable of accepting the source language of a named contemporary GHC release and producing Java classfiles that execute with Haskell semantics. Java interoperability is deliberately excluded from the initial program. Ordinary C ABI interoperability is restored through a native JVM profile; private GHC RTS ABI compatibility is not assumed.

The project is not “translate Haskell data types to pleasant Java classes.” It is a Haskell abstract machine whose code containers, primitive operations, optimizer, verifier, class loader, physical object storage, physical garbage collector, and native-call substrate are supplied by the JVM.

## 2. Success definition

A release candidate is successful when all of these are true:

- a pinned GHC frontend accepts the selected source profile and emits normalized JSTG;
- the JSTG contract is deterministic, validated, versioned, and independent of serialized GHC internal datatypes;
- generated classfiles pass the JVM verifier and execute a growing then complete supported primop set;
- lazy evaluation, sharing, bottoms, black holes, PAPs, CAFs, synchronous and asynchronous exceptions, MVars, STM, sparks, bound threads, weak pointers, stable handles, arrays, pinned memory, and ordinary `IO` satisfy differential and invariant tests;
- compile-time execution supports the selected Template Haskell profile through an isolated worker;
- the native profile supports the ordinary C ABI surface selected by the compatibility contract;
- Cabal can build a qualified package set without hidden manual steps;
- every known deviation is classified as target-defined, implementation-dependent, or unsupported rather than hidden;
- reproducible source, environment, native artifacts, tests, manifests, and release bundles can be rebuilt from a clean checkout.

The native compiler deployment outcome, clarified by the operator on
2026-10-17, is defined in section 5.5 and Goals 0029/0030: installed compilation
requires no Python, and the final native route produces standalone executable
JARs without a JDK/JVM on the compilation host. This is a planned outcome,
not a claim that the current Java/Python toolchain already satisfies it.

“Any contemporary Haskell” is never used without the named profile and exclusions.

## 3. Explicit non-goals

Initial non-goals:

- pleasant or stable Java-facing representations of arbitrary Haskell values;
- source-compatible reimplementation of the full GHC API;
- unchanged late-backend, Cmm, native codegen, linker, or private RTS plugins;
- native GHC closure layout, info-table addresses, GC timing, allocation identity, or byte-for-byte eventlog compatibility;
- exact POSIX `forkProcess` semantics inside an arbitrary multithreaded JVM;
- support for handwritten Cmm, `foreign import prim`, assembly, or C code dereferencing `StgClosure *` without explicit ports;
- peak native-GHC performance before semantic qualification;
- replacing the GHC frontend before the backend and runtime are mature;
- a custom physical heap/collector unless the hybrid reachability hypothesis is falsified.

## 4. Compatibility profile

Every build and artifact carries:

```text
source_profile       = ghc-<version>
jstg_abi             = jstg-<major>.<minor>
rts_abi              = ghc-jvm-rts-<major>.<minor>
jdk_profile          = jdk-<version>
machine_model        = jvm64
platform_profile     = pure | ffm-<os>-<arch>-<abi>
feature_manifest     = content hash
source_pin_manifest  = content hash
```

The initial machine model is fixed:

```text
Int# / Word#     64 bits
Addr# native     64-bit address in FFM profile
Char#            32-bit scalar value
Float#           IEEE binary32
Double#          IEEE binary64
Haskell ref      JVM object reference, runtime-private
State#           zero-width sequencing token
byte order       declared by platform profile
```

No code may infer the source compatibility profile from an incidental host JDK or operating system.

## 5. Compiler architecture

### 5.1 Initial pipeline

```text
Haskell source
  ↓
matching GHC parser / renamer / type checker
  ↓
desugared and optimized Core
  ↓
CoreToStg
  ↓
GHC STG-to-STG transformations
  ↓
unarisation
  ↓
GHC-version adapter
  ↓
validated normalized JSTG
  ↓
JSTG optimization and lowering
  ↓
JVM IR
  ↓
classfiles + metadata + runtime/profile manifests
```

The seam is deliberately before Cmm because Cmm commits to native calling conventions, register models, raw pointers, stack checks, info-table layout, and tables-next-to-code assumptions.

### 5.2 In-tree versus out-of-tree bootstrap

Goal 0000/0002 must select and record one initial integration route:

- a small in-tree GHC backend hook after unarisation; or
- a tightly versioned external plugin/driver that reaches the same representation without relying on textual dumps.

The route may be pragmatic, but the emitted JSTG is normative. GHC-specific structures must not leak into the runtime or general bytecode backend.

### 5.3 JSTG responsibilities

JSTG carries only information required for semantics, code generation, tracing, linking, diagnostics, and compatibility:

- modules, units, symbols, visibility, static references;
- closure forms, update flags, arity, free variables, constructor tags;
- concrete runtime representations of arguments, binders, fields, and results;
- flattened unboxed tuple/sum layouts;
- known versus unknown call classification;
- case alternatives and default behavior;
- literal forms and primitive operations;
- tail position, recursion/SCC hints, and direct-call eligibility facts;
- safe-point requirements and live semantic locations;
- strong/conditional/administrative trace-descriptor categories;
- CAF/static declarations;
- FFI declarations and calling metadata;
- source spans, cost centres, IPE/profiling metadata where available;
- feature flags and required RTS/primop versions.

It does not carry GHC heap offsets, Cmm registers, native info-table pointers, or serialized Haskell values from the frontend process.

### 5.4 Determinism and evolution

For identical source pins, frontend flags, package database, and inputs, JSTG emission must be byte-identical after canonical normalization. Unstable paths, timestamps, process IDs, hash-map order, temporary names, and object identities are removed or normalized.

Major JSTG versions may break compatibility. Minor versions are additive. Readers must reject unknown required features and may ignore unknown explicitly optional records. Every adapter has golden fixtures and round-trip/validation tests.

### 5.5 Compiler host and target dependencies

`jvm-unknown-java25-ghc` is to be a native host compiler targeting Java 25.
The target name does not require executing the compiler on a JVM. Retain the
pinned matching native GHC frontend and normalized JSTG boundary.

[Goal 0029](../../goals/0029-minimal-jdk-haskell-backend.md) moves the driver and
compiler semantics into native Haskell, with no installed Python requirement,
while retaining a small Java Class-File API adapter. [Goal 0030](../../goals/0030-no-jdk-classfile-writer.md)
adds independent native classfile emission and JAR assembly, removing the
remaining JDK/JVM dependency from ordinary source-to-JAR compilation. Keep the
API writer maintained as a reference; a future JVM-hosted compiler is a separate
execution profile.

The compiler owns resource discovery, frontend invocation, production
validation, diagnostics, bounded execution, cleanup and atomic publication.
The Python driver, validator, validation-reuse and pruning helpers must have
equivalent native behavior before their installed-path dependencies retire.
Python remains available for independent validation, differential tests and
development tooling. These deployment requirements amend ADR 0011; they do
not weaken independent validation or authorize a second compiler pipeline.

The final native distribution contains or discovers installed, pinned target
RTS classes, dependencies, native assets, metadata and licenses as data.
Application packaging requires neither Python nor Java tools, including `jar`.
The executable JAR runs through its compiler-recorded entry and `runMainIO`,
preserving explicit stacks, CAF initialization, Loader/Linker validation,
native asset safeguards and shutdown. It requires only its declared target
JVM/platform at execution, independently of the compiler installation.

## 6. JVM code-generation model

### 6.1 General execution ABI

The correctness baseline is an explicit machine:

```java
int executeBlock(Fiber fiber)
```

Conceptual status values:

```text
CONTINUE  execute selected block
ENTER     enter a closure
RETURN    consume an explicit continuation
BLOCK     suspend on a runtime object
YIELD     return capability to scheduler
RAISE     unwind explicit Haskell frames
FOREIGN   transition through FFI machinery
TRACE     enter semantic reachability global safepoint
DONE      terminate fiber
FAULT     runtime invariant violation
```

Generated code need not literally use one method shape forever, but every optimization must refine this semantics.

### 6.2 Call hierarchy

1. Self tail recursion becomes a JVM loop.
2. Small local recursive SCCs may become a loop with a state dispatch.
3. Known saturated non-recursive calls may become direct static calls inside a bounded direct-call region.
4. Unknown closure entry uses generated shape-specific or generic entry dispatch.
5. Undersaturation allocates a PAP with captured arguments.
6. Oversaturation invokes the known arity and applies remaining arguments.
7. Non-tail continuation state is explicit before the call can encounter a semantic safe point.

Direct calls are forbidden until their proof obligations are implemented and tested:

- statically bounded or runtime-fuel bounded host depth;
- no unique Haskell liveness only in Java frames at bounce/safe point;
- required update/catch/mask frames already explicit;
- no semantic stack inspection inside an unmaterialized region;
- deterministic bounce at poll, suspension, FFI, trace, and exceptional boundaries.

### 6.3 Multiple results

The universal ABI uses per-fiber result banks:

```text
ref results       Closure slots
word results      long slots
float results     float slots
double results    double slots
address results   native/abstract address slots
result tag        int
descriptor        runtime representation vector
```

A specialized direct method may use an ordinary JVM return where safe and profitable. It must lower back into the universal result representation at an ABI boundary.

### 6.4 Method and class limits

The backend owns deterministic splitting before class emission:

- split oversized STG functions into verifier-safe block methods;
- cap constant-pool growth through class sharding;
- group small closures per module rather than class-per-closure by default;
- make symbol names deterministic and collision-resistant;
- validate stack-map frames and bytecode with both the selected bytecode library and `java -Xverify:all`;
- retain a human-readable lowered-JVM dump for failures.

## 7. Runtime object model

### 7.1 Closure classes

The initial physical model uses JVM objects:

```text
Closure
  InfoTable / shape id
  profiling/static identity as needed

ConstructorClosure
  final payload fields
  constructor tag

FunctionClosure
  final environment fields
  arity / entry identity

ThunkClosure
  final environment fields
  mutable state cell
  waiter structure

PAPClosure
  target closure
  captured representation-aware arguments
```

Immutable constructor and environment fields are `final` where possible to obtain JMM safe publication. Mutable thunk/indirection state is accessed through documented VarHandle modes.

### 7.2 Thunk state machine

At minimum:

```text
UNEVALUATED
  --CAS claim--> BLACKHOLE(owner)
  --external update--> INDIRECTION(value)

BLACKHOLE(owner)
  --successful evaluation--> INDIRECTION(value)
  --synchronous/async failure policy--> reverted or exception state
  --contending enter--> waiter registration + block

INDIRECTION(value)
  --enter--> short-cut and enter/return value
```

Every transition has race tests, waiter wake-up tests, exception tests, and memory-order documentation. Host GC will not collapse indirection chains; entry paths may shortcut safely.

### 7.3 CAFs

Classes register immutable static descriptors. The RTS owns mutable CAF cells, update state, black holes, failure/retry policy, profiling identity, and static-root registration. Java `<clinit>` may load descriptors but may not evaluate or permanently poison a CAF.

## 8. Explicit stack and safe points

### 8.1 Stack structure

A fiber contains a segmented stack with typed/shape-described frames:

- return/case continuation;
- update frame;
- catch frame;
- masking-state restoration frame;
- apply/oversaturation frame;
- underflow/segment frame;
- FFI transition frame;
- profiling/IPE frame;
- stack-capture boundary;
- runtime-specific scheduler frame if required.

Frames store JVM object references and primitive slots in verifier-friendly structures. Frame layouts are versioned and inspectable by the RTS.

### 8.2 Semantic safe-point invariant

At a semantic safe point:

- the bounded Java accelerator stack has returned to the trampoline;
- all live Haskell closure references are in the current closure, explicit stack, argument/result banks, CAF/static roots, stable roots, or registered foreign frames;
- update/catch/mask state is explicit;
- mutator closure-state transitions are quiescent or in a documented handshake state;
- the scheduler can suspend, inspect, deliver an asynchronous exception, or start the HRP without reconstructing Java frames.

Host JVM GC may run anywhere using the JVM’s own maps. The semantic safe-point rule is for Haskell operations, not host physical memory safety.

### 8.3 Polling

Poll/bounce sites include:

- allocation slow paths;
- selected loop backedges;
- direct-call fuel exhaustion;
- explicit yield and blocking operations;
- FFI transitions and callback attachment;
- stack capture/inspection;
- pending asynchronous exception delivery;
- global semantic reachability requests;
- configurable fairness/preemption intervals.

Non-allocating loop behavior is part of the target profile and tested explicitly.

## 9. Exceptions

### 9.1 Synchronous exceptions

Haskell exceptions are Haskell values. Raising sets fiber state and unwinds explicit frames until a matching catch frame. Java exceptions are reserved for host/runtime faults or tightly controlled implementation shortcuts that are translated at an explicit boundary.

### 9.2 Asynchronous exceptions

`throwTo` is a scheduler protocol, not `Thread.interrupt`:

1. sender enqueues a typed Haskell exception request for the target;
2. masking and interruptibility state determine deliverability;
3. sender blocks until the required delivery rendezvous completes;
4. target bounces at a semantic safe point;
5. explicit update/black-hole and continuation state is preserved or reverted according to the runtime contract;
6. target unwinds through explicit frames;
7. sender is released with recorded outcome.

Tests must cover competing deliveries, masked/uninterruptible states, blocking operations, self-delivery, target death, black-hole ownership, and `noDuplicate#`/observable `unsafePerformIO` cases.

### 9.3 Stack overflow

The explicit Haskell stack has configurable logical limits and raises Haskell stack overflow through normal explicit unwinding. Accelerator depth has a separate conservative fuel/budget that forces a bounce before host overflow.

## 10. Scheduler and concurrency

### 10.1 Capabilities and fibers

```text
Capability
  platform carrier thread
  local run queues
  spark deque
  timer/I/O completions
  async delivery coordination
  allocation/accounting state

Fiber / TSO
  explicit stack
  current block/closure
  argument/result banks
  masking state
  pending async queue
  block reason and wait token
  capability/bound-thread association
  allocation/preemption counters
```

The first scheduler is deterministic enough for tests and supports configurable capability counts. Work stealing and aggressive parallelism come only after semantic tests are stable.

### 10.2 MVars

Implement empty/full state, FIFO single-wakeup semantics where required by the selected profile, take/read/put/try variants, masking/interruptible interaction, waiter cancellation, and reachability metadata for blocked-indefinitely detection.

### 10.3 STM

Implement TVars, transaction logs, validation, commit locking/versioning, retry watch sets, `orElse`, nested control structure, asynchronous interruption, and wakeup cleanup. Use GHC behavior and public semantics as oracle; do not infer correctness from a single algorithm description.

### 10.4 Sparks and bound threads

Sparks use capability-local work-stealing deques with explicit lifecycle and accounting. Bound Haskell threads use dedicated platform threads for native libraries that rely on OS-thread identity or thread-local native state.

### 10.5 I/O

Swap appropriate low-level `base` device implementations for NIO/Selectors and platform adapters. Handle buffering, encodings, cancellation, descriptor/native-handle ownership, and async delivery explicitly. Private `GHC.Event` assumptions are target-specific.

## 11. Storage, physical GC, and semantic reachability

### 11.1 Separation of concerns

The host JVM owns:

- physical allocation;
- TLABs and object placement;
- moving/non-moving physical collection;
- Java-root discovery;
- object reclamation;
- safe publication and JIT optimization.

The Haskell RTS owns:

- classification of Haskell semantic roots;
- classification of ordinary, conditional, weak-key/value, wait-queue, and administrative edges;
- weak-pointer activation/clearing and finalizer scheduling;
- blocked-thread reachability decisions;
- stable-name table semantics;
- Haskell heap inspection metadata;
- release of administrative strong references after semantic death.

### 11.2 Administrative physical roots

Some objects must be kept physically alive until the RTS decides their Haskell semantic status:

- weak records, keys, values, and finalizers;
- blocked fibers and wait structures;
- stable-name bookkeeping;
- pending native callbacks and foreign-call owner records;
- finalization state machines.

These Java references are explicitly non-semantic roots during HRP tracing.

### 11.3 Haskell Reachability Pass

Goal 0001 must prove or falsify this design. At a global semantic safe point:

1. stop capabilities through the RTS handshake;
2. enumerate true Haskell roots;
3. trace ordinary strong edges using generated closure shape descriptors;
4. iterate conditional weak and blocked-resource rules to fixed point;
5. classify inactive weak records and unreachable blocking resources/fibers;
6. schedule finalizers or blocked-indefinitely exceptions;
7. preserve continuations needed to receive those exceptions;
8. release semantically dead administrative references;
9. resume capabilities;
10. allow host GC to reclaim physical objects later.

The pass is a semantic tracer, not a physical collector. It does not allocate regions, move objects, manage free lists, or replace host barriers.

### 11.4 Fallback policy

If Goal 0001 demonstrates that exact roots cannot be enumerated, conditional reachability cannot be represented, pauses are structurally unacceptable, or host-object storage creates an unfixable semantic contradiction, create an ADR comparing:

- narrowly documented semantic deviation;
- special managed subheap for weak/deadlock structures;
- customized JVM support;
- complete logical guest heap/custom collector.

No fallback is selected from intuition alone.

## 12. Arrays, addresses, and primitives

### 12.1 Arrays

Object arrays store JVM closure references. Primitive arrays use appropriate JVM primitive arrays or wrappers with logical length/capacity and mutability state. Unsafe freeze preserves storage identity.

### 12.2 Byte arrays

A wrapper supports:

```text
JVM_ARRAY
NATIVE_SEGMENT
possibly MAPPED_SEGMENT
```

It records capacity, logical length, mutability/freeze state, alignment, pinning/native ownership, and atomic-view support. `shrinkMutableByteArray#` changes logical length in place.

### 12.3 Addresses

Native profile:

- `Addr#` is a 64-bit native address/capability tied to an owner/lifetime record;
- pinned arrays and foreign memory use native segments;
- exposing an address may migrate wrapper-backed storage once, preserving wrapper identity and aliases;
- all future access uses the migrated representation;
- lifetime is guarded by explicit owner roots and reachability fences where required.

Pure profile:

- `Addr#` may be an abstract base/offset capability;
- physical numeric-address operations are target-defined;
- native FFI is absent or externally shimmed.

### 12.4 Representation mapping

- `Int#`/`Word#`: JVM `long` with explicit unsigned operations;
- `Char#`: JVM `int`, validating Haskell scalar semantics where required;
- `Float#`/`Double#`: JVM primitive values with raw-bit operations;
- SIMD: scalarized first, vectorized only behind differential tests;
- prefetch: initially target-defined no-op where semantically permitted;
- `keepAlive#`/`touch#`: explicit lifetime protocol and host reachability fence;
- `unsafeCoerce#`: lower by runtime representation; never emit verifier-invalid stack types.

## 13. Primop and boot-library strategy

Generate a machine-readable primop inventory from the pinned GHC source. Every primop has:

```text
name
source GHC version
argument/result RuntimeReps
purity/effect classification
may allocate/block/raise/callback
safe-point behavior
memory-order behavior
profile availability
implementation status
positive/negative/differential tests
known target-defined behavior
```

Bootstrap order is driven by dependency evidence, not guessed package names:

1. runtime intrinsic layer;
2. `ghc-prim` surface;
3. necessary `ghc-internal`/`base` subset;
4. exception, IO, array, concurrency, text/bytes support;
5. full boot package closure for the selected profile.

No primop is marked supported because it compiles; it must execute the required tests.

## 14. Template Haskell, interpreter, and plugins

### 14.1 TH worker

Compile splice dependencies for JVM and execute them in a fresh or controlled reusable worker with:

- versioned request/response protocol;
- isolated classloader ownership;
- resource limits and cancellation;
- reification requests served by the matching GHC frontend;
- diagnostics, dependent files, annotations, finalizers, and typed splice support;
- explicit native-source/addForeignFile handling through the active platform profile;
- no credential inheritance.

### 14.2 GHCi

Incremental statements emit hidden or disposable classes, with runtime linking through versioned symbol tables. Debugger/heap commands are separate qualification items.

### 14.3 Plugins

While GHC is the frontend, source, typechecker, and Core plugins execute in GHC before JSTG. Late backend/Cmm/native plugins are outside the initial profile. An independent frontend later introduces a stable plugin API or retains matching GHC as a compatibility frontend service.

## 15. Native FFI

The native profile supports ordinary ABI operations through the pinned standard JDK FFM API:

- downcalls;
- dynamic function addresses;
- CAPI-generated shims;
- upcall stubs/wrappers;
- exported-entry native bootstrap shims;
- structs/unions/layouts;
- native allocation and pinned memory;
- callback thread attachment;
- safe/unsafe/interruptible call scheduling;
- bound-thread requirements;
- stable pointers and root/lifetime registration.

Test-only C libraries cover scalar, struct, variadic-policy, errno, callbacks, reentrant callbacks, long blocking calls, cancellation boundaries, native thread callbacks, and lifetime failures.

Private GHC RTS ABI usage is triaged separately and never passed through as though it were ordinary C.

## 16. Build, Cabal, and package ecosystem

### 16.1 Build environment

Nix pins GHC source/toolchain, JDK, bytecode library, Java build tool, native compilers, Cabal, test tools, and platform libraries. The root Makefile remains the human/agent interface.

Toolchain construction and installed compiler execution have separate
dependencies. The pinned JDK/`javac` may build Java RTS/support assets and run
reference/verifier checks, as `$CC` builds native components. The final native
compiler uses prebuilt target assets and does not require Python or Java to
compile Haskell and package its JAR. Building the RTS from Java source is a
declared asset-build operation, not an implicit step of every user compilation.

### 16.2 Cabal integration

Implement a compiler flavor/toolchain descriptor that handles:

- package units and databases;
- interfaces and recompilation fingerprints;
- `hs-boot`, Backpack, mixins where selected;
- Template Haskell stages;
- custom `Setup.hs` under controlled host execution;
- C/C++ sources, `hsc2hs`, `c2hs`, `pkg-config`;
- class/JAR/native artifact linking;
- executable and test entry points;
- target CPP macros and platform profile.

### 16.3 Overlay

Maintain a versioned package overlay with explicit categories:

```text
unchanged pure Haskell
ordinary FFI packaged per platform
CAPI shim
performance-only C with portable fallback
OS platform adaptation
private RTS/Cmm/assembly port required
GHC API/compiler-extension dependency
unsupported with reason
```

Every patch is minimized, tested upstream where feasible, and tied to a package/version/profile.

## 17. Observability and diagnostics

Provide:

- deterministic JSTG dump;
- lowered JVM IR dump;
- classfile/verifier diagnostics;
- fiber/stack snapshots;
- scheduler event stream;
- weak/finalizer/HRP summaries;
- FFI transition/lifetime records;
- source spans and IPE-like information;
- runtime counters with target-defined semantics;
- optional JFR integration;
- reproduction bundles stripped of secrets and absolute paths.

Facts, hypotheses, target-defined behavior, and external oracle verdicts are distinct fields.

## 18. Conformance strategy

Correctness proceeds in layers:

1. schema/IR validation;
2. JVM verifier correctness;
3. primitive and strict subset differential tests;
4. laziness/sharing/exception tests;
5. deterministic scheduler and JMM tests;
6. reachability/weak/deadlock tests;
7. boot-library tests;
8. GHC testsuite subsets classified by feature;
9. package qualification matrix;
10. bounded randomized/property/metamorphic testing;
11. multi-platform native FFI qualification;
12. release replay from detached clean checkout.

Native GHC outputs are normalized only for documented nondeterminism. The normalizer itself is protected and tested.

## 19. Performance strategy

Performance work is gated behind semantic qualification. Preserve baselines from early prototypes, but do not reject a correct design solely from unoptimized numbers.

Optimization candidates:

- direct known-call regions with depth fuel;
- local SCC loops;
- arity/representation-specialized entry points;
- closure grouping and class sharding;
- allocation avoidance/scalar replacement for non-escaping strict values;
- `invokedynamic` specialization after a measured case;
- indirection shortcutting;
- result-bank specialization;
- compact immutable representations for selected graphs;
- vector lowering;
- scheduler queue and cache-locality tuning;
- HRP trigger, descriptor, and mark-set optimization.

Every optimization has differential tests and a rollback path.

## 20. Implementation phases

The detailed goals are normative. Broadly:

- **Phase A:** foundation and architecture falsification (0000–0001).
- **Phase B:** frontend seam, JSTG, bytecode kernel (0002–0004).
- **Phase C:** sequential language/runtime core (0005–0008).
- **Phase D:** concurrency, memory, reachability (0009–0012).
- **Phase E:** primops, boot libraries, TH, FFI, ecosystem (0013–0016).
- **Phase F:** qualification, optimization, release/upstreaming (0017–0019).

No phase begins around a failed hard gate.

## 21. Known hard boundaries

Even a successful implementation will classify these explicitly:

- private GHC RTS C ABI and native closure layout;
- handwritten Cmm and backend-specific assembly;
- `foreign import prim` without a target port;
- arbitrary late GHC backend plugins;
- exact native `forkProcess` behavior;
- exact allocation identity, GC timing, physical addresses of movable objects, or optimization accidents;
- exact eventlog/profiling binary parity unless separately implemented;
- native packages unavailable for a target profile.

## 22. Failure handling

When a gate fails:

1. freeze artifacts and exact reproduction;
2. distinguish implementation defect, environment defect, source/profile misunderstanding, and architectural falsification;
3. permit one fresh infrastructure retry only where evidence supports it;
4. seek a read-only adversarial review for architecture/JMM/FFI/reachability issues;
5. create a narrowly scoped remediation goal or ADR;
6. leave dependent goals blocked;
7. never rewrite the failed criterion after seeing the result.

## 23. Definition of program completion

Goal 0019 completes only after the named release profile can be rebuilt and qualified from a detached clean checkout with content-addressed source/native artifacts; all supported-feature claims map to tests; all deviations are classified; every goal completion record is complete; all subagent work is reviewed; and no hidden manual intervention is required.
