# Integrated architecture baseline

- **Date:** 2026-08-20
- **Status:** normative starting hypothesis; subject to Goal 0001 falsification
- **Owner:** Moritz Angermann <moritz@zw3rk.com>

## Thesis

Compile a named GHC Haskell profile to JVM bytecode by preserving a Haskell abstract machine above the JVM rather than mapping Haskell semantics onto ordinary Java execution semantics.

The initial implementation keeps a pinned GHC frontend through post-unarise STG and converts it to a stable normalized JSTG contract. Generated JVM code uses ordinary JVM objects and physical garbage collection, but Haskell semantic continuations, scheduling, asynchronous exception delivery, and conditional reachability remain RTS responsibilities.

## Integrated decisions

1. **Pipeline seam:** post-unarise STG, before Cmm.
2. **Independence mechanism:** versioned JSTG adapters, not a permanent fork of GHC internals.
3. **Stack:** explicit semantic stack. The Java stack is a bounded accelerator only.
4. **Calls:** loops for self/local SCC recursion; direct known saturated calls only within proven bounded regions; trampoline/generic apply fallback.
5. **Safe points:** asynchronous delivery and Haskell semantic tracing occur only when unique Haskell liveness is explicit in the fiber/RTS roots.
6. **Heap:** ordinary JVM object storage and host physical GC by default.
7. **Reachability:** prototype an RTS Haskell Reachability Pass (HRP) that distinguishes semantic roots from administrative physical roots and implements ephemeron/deadlock fixed points.
8. **Fallback:** a packed guest heap/custom collector is not authorized unless the HRP architecture is falsified and an ADR records measured alternatives.
9. **Concurrency:** capabilities are carrier platform threads; Haskell fibers are runtime-owned; Loom does not define Haskell semantics.
10. **CAFs:** RTS-owned cells; never Java class initialization.
11. **FFI:** native profile through standard JDK FFM; pure-bytecode profile keeps abstract-address options where native loading is absent.
12. **TH/plugins:** isolated JVM worker for generated code; existing source/typechecker/Core plugins remain in the matching GHC frontend.
13. **Compatibility:** specified, target-defined, implementation-dependent, and unsupported behavior are classified explicitly.
14. **Versioning:** every artifact names GHC profile, JSTG ABI, RTS ABI, JDK/JVM profile, machine model, and native platform profile.
15. **Interop:** Java interop is deferred so closure roots remain completely controlled.

## Hard questions Goal 0001 must answer

- Can the HRP implement cyclic ephemeron activation/clearing and chains without relying on Java weak-reference semantics?
- Can blocked-indefinitely detection ignore administrative fiber/resource cycles while preserving continuations for exception delivery?
- Can every semantic safe point guarantee that Java frames contain no unique Haskell liveness?
- Can interruption during thunk evaluation preserve update/black-hole/noDuplicate behavior without host stack capture?
- Can native downcalls, upcalls, callback threads, pinned memory, and roots be expressed safely through the selected JDK profile?
- Can generated code remain verifier-correct and method/class sizes bounded for adversarially large STG?

Dependent goals remain blocked until these questions have executable evidence and an accepted ADR set.
