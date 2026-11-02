# ADR 0011 — Write the JSTG-to-classfile compiler in Java

- **Status:** accepted (2026-09-14, by the operator)
- **Date:** 2026-09-14
- **Amendment:** native compiler deployment requirement accepted by the operator, 2026-10-17 (below)
- **Goal:** 0022
- **Depends on:** ADR 0010 (JSTG v2 carries program bodies)

## Context

Facts at `3d0c92bc`:

- The Goal 0004 backend lowers in Python (`backend/lowering/`). It writes a
  text block format, `GHC-JVM-BLOCK-v0` (`backend/emit/emit.py:155`), and
  starts a `java` child process that parses the text again and builds the class
  with the JDK Class-File API (`backend/emit/Emit.java`). Each emit also runs
  `javac` on the runtime (`backend/emit/emit.py:173-181`).
- Logic exists twice, once per language: block termination
  (`backend/lowering/ir.py`, `Emit.java`), identity decoding
  (`backend/naming/names.py`, `backend/runtime/Loader.java`), and the
  `<clinit>` check (`Emit.java`, `Loader.java`).
- The pinned bytecode library is the JDK 25 Class-File API
  (`profiles/initial-profile.json`, `bytecode_library`). It is a Java API. The
  runtime and the checked loader are Java, and the six Goal 0001 spikes are
  mainly Java (the reachability spike has a Python reference model, and the FFI
  spike has C test libraries).
- No ADR chose Python. `docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md`
  decides only that the output is bytecode, not Java source.
- ADR 0001 requires that the backend and RTS consume JSTG and never import GHC
  internals. Under ADR 0010, JSTG v2 carries what the backend needs, so the
  backend no longer depends on hand-written bodies.

## Decision

1. **One Java program compiles JSTG v2 to classfiles.** The reader, admission,
   lowering, splitting, emission and link-manifest writer are Java 25, in the
   `ghcjvm.compiler` package. One JVM process compiles all modules given to it.
2. **The runtime is Java 25**, in `ghcjvm.rts` (ADR 0012). Compiler and runtime
   share one definition of every ABI constant — status codes, descriptor kinds,
   frame layout — in one class that both use. Nothing is copied.
3. **No third-party Java dependency.** The compiler uses `java.base` and the
   Class-File API only. It reads JSTG v2 with a small strict reader that refuses
   any input that is not in canonical form (ADR 0010).
4. **Python keeps three roles:** the JSTG v2 validator, which must stay
   independent of both producer and consumer; the test and differential
   harness; and repository tooling. Python does not lower or emit code.
5. **The Goal 0004 Python backend is frozen.** It gets no new features and stays
   gated until Goal 0022 completes. Before any of its tests is retired, the Java
   compiler re-establishes each property that still applies — method size,
   constant-pool limits, deterministic refusal of oversized forms — with its own
   tests. Each retirement is a test change and needs operator approval.

## Why

- The code generator, the bytecode library, the runtime and the ABI constants
  then live in one language and one process. That removes the text re-encoding,
  the JVM start per module, and the twin copies of logic.
- Checks that inspect emitted bytecode — the Class-File API verifier and the
  stack spike's static liveness check (STACK-004) — can run in the same process
  on the same bytes.

No performance claim is made here. Compile-time cost is measured before it is
optimised.

## Rejected alternatives

- **Keep Python.** Keeps two languages, the text hop and the twin logic. The
  Class-File API still needs a JVM for every emit.
- **Haskell, inside the frontend.** Couples code generation to one GHC
  version's API, against ADR 0001 and INV-COMP-002. No pinned Haskell classfile
  library with a verifier exists, so the project would write and verify its own
  encoder.
- **Kotlin or Scala.** A second JVM toolchain to pin and license, for no
  capability that Java 25 lacks.
- **ASM.** An extra dependency; the Class-File API ships with the pinned JDK.

## Consequences

- **Build.** `javac --release 25` and `jar` from the pinned JDK, driven by
  documented Make targets, with output in a gitignored build directory. JAR
  entry timestamps are fixed with `jar --date`, so repeated builds are
  byte-identical.
- **Tests.** Python unittest drives the compiler and launcher through their
  command lines. In-process Java checks run from a plain `main`. A Java test
  framework would be a new dependency and needs its own decision.
- **Memory.** One JVM holds all modules of one compilation. Its heap bound is
  recorded under `docs/operations/RESOURCE-BUDGETS.md`.
- **People.** Changing code generation needs Java, not Python.

## Amendment — native compiler deployment (2026-10-17)

The operator requires a native host `jvm-unknown-java25-ghc` compiler. The
installed compilation path must have no Python requirement. Its final native
route must also compile Haskell source and assemble executable JARs without a
JDK/JVM on the compilation host. Java 25 identifies the application target;
the emitted application requires the declared compatible JVM to execute.

This qualifies decision items 1 and 4: the Java compiler remains the working
baseline and maintained API reference writer, while retained Python tooling
does not impose a dependency on the deployed compiler. The staged migration is:

1. [Goal 0029](../../goals/0029-minimal-jdk-haskell-backend.md): native Haskell
   driver and compiler semantics, with the selectable Java API writer. This
   route has no installed Python dependency; the API writer still needs Java.
2. [Goal 0030](../../goals/0030-no-jdk-classfile-writer.md): independent native
   classfile emission and JAR assembly, using prebuilt target assets without
   Python or Java execution or runtime linkage on the compilation host.

The compiler owns CLI/resource discovery, pinned frontend invocation,
production validation, packaging, bounded execution, cleanup and atomic
publication. Port the behavior of the existing Python driver and required
helpers in runnable slices; remove each installed dependency only after
equivalent acceptance and refusal checks pass. Keep the Python JSTG validator
independent for development/oracle use, along with test and repository tools.
Removing the legacy Goal 0004 backend is a separate retirement task.

Building the compiler distribution, Java RTS or Java support assets may use
the pinned JDK/`javac` and other declared tools, just as native components use
`$CC`. Reference-writer, verifier and differential qualification may also use
them. Ordinary installed Haskell compilation consumes pinned prebuilt target
assets as data and must not need those Java tools in the final native route.

The pinned native GHC frontend, JSTG boundary, runtime semantics, independent
oracles and resource limits remain applicable. This amendment records the
required outcome; it neither activates the blocked goals nor establishes any
completed migration, qualification, size or performance result.
