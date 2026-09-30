# Compatibility contract

## 1. Claim format

Never claim “supports modern Haskell” without naming:

```text
GHC source profile
language extensions/features
boot-library versions
JSTG ABI
RTS ABI
JDK/JVM profile
machine model
OS/architecture/native ABI profile
package overlay revision
known deviations
```

## 2. Behavior classes

### Specified

The project intends to match the named GHC profile and public library/runtime behavior. Examples include ordinary non-strict evaluation, sharing, `seq`, typed exceptions, selected primop results, MVar/STM behavior, and supported FFI calls.

A specified claim requires an executable test and, where observable, a native-GHC differential oracle or independently derived semantic witness.

### Target-defined

The JVM target supplies a documented answer where GHC exposes implementation details but portability does not require native layout identity. Examples may include:

- logical closure layout returned by heap-inspection primops;
- info-table identity representation;
- compact-region physical representation;
- pure-profile `Addr#` numeric conversion;
- `readWideCharOffAddr#` on static-literal or pure-profile `Addr#` (refused, not read);
- profiling/event stream format;
- exact safe-point/preemption cadence;
- statistics counters.

Target-defined behavior must be deterministic or explicitly state its variability.

`readWideCharOffAddr#` on a static-literal or pure-profile `Addr#` is
target-defined refused: the JVM run faults with exit 4 and a
`REFUSED: readWideCharOffAddr# on a static Addr# byte region`
diagnostic, while native GHC reads the bytes (1684234849 for `"abcd"`).
The `read` (mutable) OffAddr family reads live memory; static-literal
support belongs to the `index` (immutable) sibling, not this primop.

Until cross-unit linking lets the RTS reference base's real closures, caught stack overflow and empty-read-set `retry#` deliver placeholder closures (`rts-placeholder:stackOverflow`, `rts-placeholder:blockedIndefinitelyOnSTM`, `rts-placeholder:blockedIndefinitelyOnMVar`, `rts-placeholder:nonTermination`). They are at WHNF; `seq` observes them. Pattern-matching `SomeException` is a known divergence (native 7, JVM exit 4). CP-2 is not met. The `seq` probes (`CatchStackOverflow` 7, `CatchStackOverflowIgn` 9, `CatchStmEmpty` 7) stay.

#### Out of profile (not tested)

The differential oracle and the JVM RTS profile correspond to GHC's **threaded** RTS (`ghc -threaded`). Behaviour that exists only under the non-threaded RTS (for example `rtsSupportsBoundThreads == False`, or APIs that refuse without `-threaded`) is **target-defined out-of-profile**: it is recorded here so claims stay honest, and it is **not** exercised by the conformance harness. Cases declaring any RTS flavour other than `rts = "threaded"` are refused at validate. Optional `runtime_flags` (for example `+RTS -N2 -RTS` or `+RTS -K8m -RTS`) may be declared when a threaded case needs them; they must be exactly `+RTS … -RTS` with an allowlisted body (explicit `-N<k>`, or one `-K<size>` with an optional `k`/`m`/`g` suffix; bare `-N` is refused), and they are recorded in the capture transcript. `--check-jvm` maps `-K` onto `--stack-limit` (8-byte slots) and still refuses `-N`.

### Implementation-dependent

Behavior may vary between builds/configurations within documented bounds:

- scheduler interleavings;
- physical GC and finalizer timing;
- JIT compilation timing;
- object identity where the source program relies on unsafe optimizer-sensitive observations;
- resource usage and pause timing.

### Unsupported or requires a port

Examples:

- handwritten Cmm and `foreign import prim` lacking a JVM implementation;
- private GHC RTS header/`StgClosure *` manipulation;
- native assembly and object-format-specific linker plugins;
- arbitrary late Cmm/native backend plugins;
- exact POSIX `forkProcess` semantics;
- Java interop before an explicit later profile.

Unsupported surfaces fail with a precise compile/link diagnostic; they must not silently miscompile.

## 3. Source compatibility versus compiler API compatibility

The first program targets source/type-system compatibility through a matching GHC frontend. Existing parser/typechecker/Core plugins operate in that frontend before JSTG. This does not promise a source-compatible independent implementation of the `ghc` package or private GHC APIs.

An eventual independent frontend must either:

- offer a stable new plugin API;
- retain matching GHC as a compatibility frontend service; or
- port specific plugins.

## 4. Native compatibility

Ordinary C ABI support is profile-specific. Each platform profile lists:

- calling conventions;
- supported scalar/vector/layout types;
- variadic policy;
- callbacks and thread attachment;
- safe/unsafe/interruptible behavior;
- native artifact packaging;
- unsupported private RTS assumptions.

## 5. Unsafe observations

Unsafe operations are not a blanket exemption. Each is classified:

- faithfully implementable over the JVM-Haskell logical model;
- target-defined;
- optimization/configuration dependent;
- outside the supported contract.

Tests must not assume that one particular native GHC optimization creates exactly the same closure graph or pointer identity.

## 6. Release claim matrix

Goal 0017 generates a machine-readable matrix:

```text
feature_id
profile
status
classification
test_ids
oracle/witness
known_issue_ids
first_supported_release
last_verified_date
```

Release documentation is generated from this matrix so claims cannot drift from evidence.
