<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0029 — Haskell Backend with a Minimal Class-File API Dependency

- **Status:** blocked
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** the selected pinned JSTG/RTS ABI and an executable baseline of the existing Java backend; verify exact commits and artifacts at implementation start
- **Phase:** compiler implementation and future bootstrap work
- **Blocking dependency:** a selected executable Java-backend baseline with pinned JSTG/RTS ABI and corpus bindings; implementation is not active

## Context

The current backend reads JSTG, checks admission, lowers Haskell execution
semantics, and writes classfiles with the JDK Class-File API. Compiler logic
can be implemented in Haskell independently of the compiler's execution
platform. The stable normalized JSTG boundary remains before Cmm.

The operator requests retaining the Class-File API path permanently, including
as a reference for the eventual independent writer. Here, "minimal JDK" means
minimizing the Java-specific part of the compiler while retaining that API;
it does not promise a particular runtime-image size. The API is in java.base.
A native bootstrap backend and a future JVM-hosted backend have different
runtime requirements: the latter still needs a JVM/JRE.

## Objective

Implement the JSTG compiler backend in Haskell, preserving its supported
behavior and runtime ABI, with a small, selectable Java adapter responsible
for Class-File API construction, parsing and verification. Keep this writer
maintained after the independent writer is introduced.

## Required outcomes

- Haskell owns the JSTG model/reader, admission, primop specifications and
  lowering, continuation and frame construction, local-slot allocation,
  diagnostics, and compiler metadata.
- A typed JVM emission representation records the information both writers
  need, including method descriptors, labels, exception regions and source
  metadata. Java builder objects do not define compiler semantics.
- The Java adapter owns builder scopes, object lifetimes, callbacks, Java
  exception translation, class-hierarchy resolution and returned bytes.
- Preserve explicit Haskell stacks, safe points, representation conventions,
  classfile limits, source/profile bindings and deterministic output.
- Keep reference-writer checks runnable through documented Make targets.

## Implementation sequence

1. Bind the existing backend, corpus, source profile, JSTG ABI, RTS ABI, JVM
   version, 64-bit machine model and pure/native profile. Use passed evidence
   while its relevant inputs remain unchanged.
2. Map the existing lowering/emission boundary. Prove one compiled Haskell
   arithmetic example through a Haskell lowering and the API writer.
3. Select and pin the adapter transport: useful Java FFI or a bounded JVM
   helper. Investigate its actual callback, lifetime and exception behavior.
   Any mechanism requiring an ADR under existing invariants remains subject
   to that requirement; this goal grants no JNI or Unsafe exception.
4. Migrate remaining compiler families and control-flow lowering in runnable
   slices. Preserve the original regression cases and independent oracles.
5. Run relevant integrated compiler checks once on the assembled backend.
   Retain the API writer and its regression route as a supported backend.

## Acceptance criteria

1. Every supported case in the bound baseline corpus compiles through the
   Haskell backend and API writer, verifies, and matches the independent
   native-GHC expected behavior under the same selected profile.
2. Existing invalid-JSTG, admission, ABI mismatch and class-limit controls
   retain their acceptance meaning. Refused cases remain explicit.
3. Compiled Haskell examples exercise arithmetic, applications, laziness,
   explicit-stack continuations, exceptions and scheduling where the baseline
   supports them. A generated literal result is insufficient for these claims.
4. Identical bound inputs produce deterministic classfiles and metadata.
5. Adapter failure and cleanup checks cover Java errors, callback failures,
   object-reference lifetimes and owned-process cleanup as applicable.
6. The API writer remains selectable and tested through Goal 0030 and afterward;
   completing this goal does not authorize removing it.

## Tests and protected surfaces

Use existing verifier/classfile, compiler ABI, negative JSTG, regression and
native differential suites for the migrated behavior. Add focused adapter
checks where necessary. Native-GHC expected results, goldens, thresholds,
profiles and acceptance meaning remain independent of the implementation.
The API writer is a classfile reference, not a substitute for the native
Haskell semantic oracle. Shared lowering bugs require independent tests.

## Non-goals

- Porting the JVM runtime, scheduler, JMM operations or FFM implementation.
- A new frontend, public Haskell-to-Java interop, or complete GHC self-hosting.
- Repairing unrelated Nix packaging or displacing the current Hello work.
- Performance or deployment-size claims without instrumentation and measurement.
- Removing the JDK from runtime development or qualification infrastructure.

## Resources and ownership

Follow current project hard limits: isolated disjoint writers, one integration
owner, at most six writers within actual capacity, and one heavy build/test
job at a time. Generated programs and helpers have bounded execution, no
network, restricted filesystem access and owned cleanup. Investigate the
cause after two failures at the same blocker. No push is authorized.

## Completion record

Pending implementation. No tests, dependency choice, FFI capability, migration,
performance improvement, runtime-image size or compatibility claim is established
by this goal record. Exact commands, bound artifacts and remaining unsupported cases
belong in the existing project completion/status record when executed.

## References

- docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md, sections 5 and 6
- https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/classfile/package-summary.html
- https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/classfile/ClassBuilder.html
