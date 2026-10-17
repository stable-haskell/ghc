# Goal index

| Goal | Status | Depends on | Purpose |
|---|---|---|---|
| [0000](./0000-repository-foundation-and-pins.md) | complete | — | Establish the Reproducible Repository, Source Pins, and Agent Governor |
| [0001](./0001-architecture-falsification-spikes.md) | complete | 0000, 0020 | Falsify the Critical Stack, Reachability, FFI, and Bytecode Assumptions |
| [0002](./0002-ghc-to-jstg-adapter.md) | complete | 0001 | Implement the Pinned GHC Post-Unarise Adapter and Deterministic JSTG Export |
| [0003](./0003-jstg-v1-specification-and-validator.md) | complete | 0001, 0002 | Specify, Validate, and Tool JSTG v1 |
| [0004](./0004-jvm-bytecode-backend-kernel.md) | complete | 0001, 0003 | Build the Verifier-Safe JVM Backend Kernel |
| [0005](./0005-strict-end-to-end-subset.md) | complete | 0002, 0003, 0004, 0021, 0022 | Compile a Strict, Prelude-Light Haskell Subset End to End |
| [0006](./0006-lazy-closures-paps-blackholes-cafs.md) | complete | 0005 | Implement Lazy Closures, Sharing, PAPs, Black Holes, and CAFs |
| [0007](./0007-explicit-stack-and-synchronous-exceptions.md) | complete | 0006 | Productionize the Explicit Stack and Synchronous Exception Semantics |
| [0008](./0008-asynchronous-exceptions-and-stack-observability.md) | complete | 0007 | Implement Faithful Asynchronous Exceptions and Stack-Preserving Interruption |
| [0009](./0009-scheduler-capabilities-mvars-throwto.md) | complete | 0008 | Implement Capabilities, Fibers, MVars, Masking, and Synchronous throwTo |
| [0010](./0010-stm-sparks-timers-nio-bound-threads.md) | active | 0009, 0023 | Implement STM, Sparks, Timers, NIO I/O, and Bound Threads (signing `9060cffe` void) |
| [0011](./0011-primitive-memory-arrays-atomics-addresses.md) | active | 0010, 0024 | Implement Primitive Memory, Arrays, Atomics, Addresses, and Stable Handles |
| [0012](./0012-semantic-reachability-weak-finalizers-deadlock.md) | blocked | 0011, 0027 | Productionize Semantic Reachability, Weak Pointers, Finalizers, and Deadlock Detection (remainder; HRP core in 0027) |
| [0013](./0013-primop-completeness-and-boot-libraries.md) | blocked | 0012 | Complete the Selected Primop Surface and Bootstrap GHC Boot Libraries |
| [0014](./0014-template-haskell-interpreter-ghci.md) | blocked | 0013 | Implement Template Haskell Worker, Interpreter Services, and GHCi Profile |
| [0015](./0015-ffi-and-native-platform-profiles.md) | blocked | 0013 | Implement Ordinary C FFI and Native Platform Profiles |
| [0016](./0016-cabal-and-package-ecosystem.md) | blocked | 0013, 0014, 0015 | Integrate Cabal and Qualify a Foundational Package Overlay |
| [0017](./0017-conformance-qualification-and-tooling.md) | blocked | 0016 | Qualify the Named GHC Profile and Publish an Evidence-Backed Support Matrix |
| [0018](./0018-performance-and-jit-optimization.md) | blocked | 0017 | Optimize the Qualified Runtime Without Weakening Semantics |
| [0019](./0019-release-upstreaming-and-version-adapters.md) | blocked | 0018 | Produce a Reproducible Release and Prove the Version-Adapter Maintenance Model |
| [0020](./0020-native-ghc-reproducible-oracle-provenance.md) | complete | 0000 | Bind the Native GHC Oracle Binary to the Pinned Source by a Reproducible Artifact Chain |
| [0021](./0021-stranded-defect-repair.md) | complete | 0000 | Repair the Stranded Defects That Deadlock the Goal Chain |
| [0022](./0022-executable-jstg-and-dispatcher-kernel.md) | complete | 0002, 0003, 0004, 0021 | Export Executable JSTG v2 and Run It on a Dispatcher Kernel |
| [0023](./0023-unify-rts-wait-wake-ownership.md) | active | 0009 | Unify RTS wait/wake ownership (D2: Option 4 fiber rules + one object lock) |
| [0024](./0024-primop-abi-block-resume-and-families.md) | active | 0009 | Primop calling ABI, BLOCK resume, generated table, and family corpora |
| [0025](./0025-xunit-cross-unit-linking.md) | active | 0006 | XUNIT cross-unit linking: CAF-XMOD, X-statics, X-cycle |
| [0026](./0026-xunit-build-abi-roots-prim-routing.md) | active | 0025 | XUNIT build model, ABI gates, RTS roots, prim routing |
| [0027](./0027-haskell-reachability-pass-and-weak-firing.md) | blocked | 0009, 0020, 0023, 0024 | Haskell Reachability Pass and Weak-Pointer Firing (pulled ahead of 0011) |
| [0029](./0029-minimal-jdk-haskell-backend.md) | blocked | Executable Java backend; pinned JSTG/RTS ABI and corpus | Native Haskell compiler/driver with no installed Python dependency; retain the Class-File API reference backend |
| [0030](./0030-no-jdk-classfile-writer.md) | blocked | 0029 emission contract and API reference writer; pinned runtime ABI and oracle | Native source-to-executable-JAR compilation without Python or JDK/JVM; use prebuilt target RTS assets |
| [0031](./0031-jvm-hosted-base-profile-and-managed-services.md) | active (S0 planning) | Pinned executable baseline; staged overlay, managed-call and lifetime prerequisites | JVM-hosted base/ghc-internal profile: managed digest, Handle IO, buffers and files; independent of compiler-host migration |
