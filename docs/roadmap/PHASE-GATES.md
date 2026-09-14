# Phase and continuation gates

## Gate A — Foundation (Goal 0000)

Required before any implementation delegation:

- reproducible Nix environment;
- immutable source/toolchain/dependency pins and licenses;
- working Makefile and supervised agent/worktree runner;
- source/compatibility profile decision recorded;
- clean native GHC oracle smoke test;
- security/resource baseline;
- goal and review machinery working.

Failure leaves Goal 0001 blocked. Review F13 (native oracle binary not bound to `ghc_rev`) is remediated as Goal 0020 without renumbering Goals 0000–0019. Goal 0001 stays blocked until 0020 completes.

## Gate B — Architecture falsification (Goal 0001)

Required evidence:

- cyclic/chained ephemeron prototype outcome;
- blocked-fiber/resource cycle outcome;
- exact semantic root publication at safe points;
- async interruption/noDuplicate explicit-stack outcome;
- bounded direct-call proof/prototype;
- FFM downcall/upcall/root/lifetime prototype;
- adversarial classfile splitting/verifier prototype;
- measured comparison against a minimal packed-heap alternative sufficient to inform—not preselect—the fallback;
- accepted ADRs reflecting evidence.

If hybrid reachability or explicit stack invariants fail, create remediation/alternative goals. Do not start the general runtime.

## Gate C — Compiler spine (Goals 0002–0005, 0022)

Required:

- deterministic GHC→JSTG corpus;
- JSTG v1 validator and compatibility rules;
- verifier-safe bytecode kernel;
- JSTG v2 with program bodies from the oracle GHC, and a dispatcher kernel that runs it (Goal 0022, inserted 2026-09-14 before Goal 0005);
- strict end-to-end programs compiled from Haskell source through GHC/JSTG to JVM and differentially passing.

## Gate D — Sequential semantics (Goals 0006–0008)

Required:

- lazy closures, sharing, PAPs, black holes, CAFs;
- explicit stack and sync exception semantics;
- async exception/noDuplicate/stack-observation corpus;
- no Java-stack correctness dependency.

## Gate E — Concurrent runtime (Goals 0009–0012)

Required:

- capabilities/fibers/MVars/masking/throwTo;
- STM/sparks/timers/NIO/bound threads;
- arrays/atomics/pinned/native address/stable handles;
- production HRP/Weak#/finalizer/deadlock behavior or an accepted replacement architecture;
- JMM and reachability stress suites.

## Gate F — Language ecosystem (Goals 0013–0016)

Required:

- generated primop inventory and qualified boot libraries;
- TH worker/GHCi profile;
- ordinary native FFI profile;
- Cabal/package overlay and foundational package matrix.

## Gate G — Release qualification (Goals 0017–0019)

Required:

- classified GHC testsuite and package qualification;
- claim matrix and known limits;
- correctness-preserving performance work;
- clean reproducible release artifacts;
- adapter/update drill for the next selected GHC version;
- upstreaming/maintenance process.
