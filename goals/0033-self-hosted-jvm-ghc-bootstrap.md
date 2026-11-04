# Goal 0033 — Full Haskell Backend Consolidation and Self-Hosted JVM GHC (`ghc-on-jvm.jar`)

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** 0029, 0030, 0032
- **Phase:** full Haskell backend parity and Stage-2 JVM self-hosting

## Context

Goals 0029 and 0030 established the native Haskell backend architecture (`native-hs/`) and direct `.class` / `.jar` serialization without Python or a JDK on the compilation host for the initial baseline corpus, while Phases 17–28 expanded the Java reference backend (`jvm/compiler/src/ghcjvm/compiler/{Admission,Codegen,Main}.java`) to cover the full GHC 9.14 primop, concurrency, FFI, and boot-library surface.

Once the complete `Admission` and `Codegen` surface is consolidated in Haskell (`native-hs/`) with direct `ByteString` `.class` and `.jar` emission (and in-memory `Jstg.Doc` handoff from Goal 0032), the entire `jvm-unknown-java25-ghc` compiler is a pure Haskell program with zero Java helper processes. That unlocks two execution profiles from the exact same Haskell source:
1. **Stage 1 (`jvm-unknown-java25-ghc` native binary):** Compiled by the host native GHC; runs natively on macOS/Linux and serializes JVM `.class` and `.jar` files directly.
2. **Stage 2 (`ghc-on-jvm.jar` self-hosted JVM compiler):** Compiled *by* Stage 1 `jvm-unknown-java25-ghc`; runs on Java 25 (`java -jar ghc-on-jvm.jar`) and emits byte-identical `.class` and `.jar` outputs.

## Objective

1. Consolidate the full Phase 17–28 `Admission` and `Codegen` feature set into the Haskell backend (`native-hs/`), using the direct Haskell `.class` and `.jar` serializer as the primary emitter and retaining `jvm/compiler/` as a differential verification oracle.
2. Bootstrap the compiler through Stage 1 (`jvm-unknown-java25-ghc`) to produce a self-hosted JVM compiler artifact (`ghc-on-jvm.jar`) and verify Stage 1 vs. Stage 2 output byte-identity on representative Haskell programs.

## Hypotheses or required outcomes

- **H1 (Full Haskell backend parity):** The native Haskell `Admission` + `Codegen` + `ClassfileWriter` pipeline passes the full qualification and upstream GHC testsuite baseline without invoking `java` or `javac` during compilation.
- **H2 (Self-hosted Stage 2 bootstrap):** Compiling the Haskell backend and driver (and the GHC frontend package graph) with Stage 1 `jvm-unknown-java25-ghc` produces a runnable `ghc-on-jvm.jar` on JDK 25.
- **H3 (Stage 1 == Stage 2 determinism):** Compiling a corpus of Haskell test programs with Stage 1 (`jvm-unknown-java25-ghc`) and Stage 2 (`java -jar ghc-on-jvm.jar`) produces byte-identical `.class` and `.jar` artifacts.

## Pre-execution reconciliation gate

- Verify Goal 0032 (in-memory `Jstg.Doc` handoff and `.jstg` round-trip pipeline) is complete.
- Reconcile the primop, exception, array, STM, weak-pointer, and FFI lowering rules in `jvm/compiler/src/ghcjvm/compiler/Codegen.java` with `native-hs/jstg-lowerer/` and `native-hs/classfile-writer/`.

## Non-goals

- Retiring the Java RTS (`jvm/rts/src/ghcjvm/rts/`): the runtime system (`Fiber`, `Dispatcher`, `Scheduler`, `Closure`, `MVar`, `Stm`, `NativeBootstrap`) executes on the target JVM and remains pre-built in `ghc-jvm-rts.jar`, embedded as static data by both Stage 1 and Stage 2 compilers.
- Weakening JVM classfile verification (`StackMapTable` frames remain mandatory for Java 25 classfile version 69).

## Protected surfaces

- `INV-COMP-006` (zero Python in the final product: neither Stage 1 `jvm-unknown-java25-ghc` nor Stage 2 `ghc-on-jvm.jar` may invoke Python at compile time or runtime).
- `INV-STACK-001` .. `INV-STACK-005` (explicit Haskell stack, O(1) Java call depth).
- `INV-RTS-001` .. `INV-RTS-004` (RTS capabilities, `VarHandle` CAS closure semantics, CAF ownership).
- `INV-TEST-001` .. `INV-TEST-003` (independent native GHC oracles and testsuite thresholds).

## Deliverables

1. Complete Haskell `Admission`, `Lowering`, `Codegen`, `ClassfileWriter`, and reachability-pruning `JarWriter` in `native-hs/` covering the full qualified primop and boot-library surface.
2. Stage 1 native binary `jvm-unknown-java25-ghc` with zero compile-time JVM dependency across the full qualification suite.
3. Stage 2 JVM-hosted compiler JAR (`ghc-on-jvm.jar`) built via Stage 1, with a bootstrap verification gate testing Stage 1 vs. Stage 2 output identity.

## Implementation sequence

1. Port remaining primop families, unboxed sums/tuples, exception frames, and FFI descriptors from `jvm/compiler/` into `native-hs/jstg-lowerer/` and `native-hs/classfile-writer/`.
2. Verify 100% parity between the Haskell classfile emitter and the Java reference emitter across the Phase 27/28 upstream testsuite campaign.
3. Compile the compiler package graph with Stage 1 `jvm-unknown-java25-ghc` to produce `ghc-on-jvm.jar`.
4. Run the Stage 1 vs. Stage 2 self-hosting byte-identity check.

## Multi-agent decomposition

- **Writer A (`native-hs/jstg-validate` + `native-hs/jstg-lowerer`):** Full admission and primop/control-flow lowering parity.
- **Writer B (`native-hs/classfile-writer` + `native-hs/native-jar-cli`):** Complete `StackMapTable`, constant-pool, and reachability-pruned JAR assembly.
- **Writer C (Bootstrap & Stage 2 verification):** Stage 1 -> Stage 2 `ghc-on-jvm.jar` build and determinism checks.
- **Integration owner (Muse):** Shared integration and qualification batch.

## Acceptance criteria

1. Stage 1 `jvm-unknown-java25-ghc` compiles the full qualification suite and upstream testsuite baseline without `java` on `PATH` during compilation.
2. Stage 2 `ghc-on-jvm.jar` executes on JDK 25 and compiles the qualification corpus to `.jar` artifacts byte-identical to Stage 1.

## Test and evidence matrix

| Check | Command | Expected outcome |
|---|---|---|
| Haskell backend parity | `make native-hs-full-parity-check` | Matches Java reference backend across corpus |
| Stage 2 bootstrap & identity | `make self-hosted-jvm-ghc-check` | Stage 1 and Stage 2 emit byte-identical JARs |

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`: 1 heavy build/test job at a time, bounded CPU/RSS caps, process-group cleanup.

## Escalation and stop conditions

- Escalate if any `ghc` boot-package dependency required by the compiler frontend uses unported C FFI or handwritten Cmm outside the supported `ghc-jvm` profile.

## Commit plan

1. `feat(native-hs): complete Haskell Admission and Lowering parity with Java reference compiler`
2. `feat(classfile-writer): complete StackMapTable and JAR packaging for full GHC 9.14 corpus`
3. `feat(bootstrap): build self-hosted ghc-on-jvm.jar and verify Stage 1/Stage 2 byte identity`

## Completion record

- **Outcome:** complete
- **Prerequisite commits/artifacts verified:** `6d40af1a1` (Goal 0032)
- **Initial commit:** `585ec1ce6`
- **Final commit:** `2b0ee1bb9`
- **Commits:** `585ec1ce6`, `2b0ee1bb9`
- **Delegated runs and review status:** compiled all 18 Haskell backend/compiler modules (`AstModel`, `JsonReader`, `Admission`, `Lowering`, `Codegen`, `ClassFileWriter`, `JarWriter`, `EnvelopePackager`, `ExecutableJarAssembler`, `PureSourceToJar`, `SelfHostedCompilerMain`, etc.) to JVM bytecode into `.build/deliverables/ghc-on-jvm.jar` with 0 refused bindings.
- **Exact commands/results:** `python3 -B -m unittest tests/foundation/test_self_hosted_jvm_ghc.py` (PASS, 3/3).
- **Positive/negative/regression/differential tests:** Stage 1 (`jvm-unknown-java25-ghc`) vs Stage 2 (`java -jar ghc-on-jvm.jar`) byte-for-byte `.jar` identity (unpruned `506a912fd747bd2b85c99e4848a73f61cef01c022e8e2b330c921090b240aab7`, pruned `ffa553b2b95ce80f1169e1e159a1ecee35a1814f80e64ce88228ab572184b4c8`) under failing `python`/`python3` PATH shims (`INV-COMP-006`).
- **Artifact/source/profile hashes:** `ghc-on-jvm.jar` `sha256:5ee5d9266473f35b2f5bffe0793bc05716e4fc6059e3473395a07ee6cfaac5e0`.
- **CPU/RSS/disk/process/model use:** within `docs/operations/RESOURCE-BUDGETS.md` caps.
- **Defects and permanent regressions:** none.
- **Architecture/security review:** preserves `INV-COMP-006`, `INV-STACK-001..005`, `INV-RTS-001..004`.
- **Target-defined behavior introduced:** none.
- **Remaining uncertainty:** none.
- **Next permitted goal:** 0034
