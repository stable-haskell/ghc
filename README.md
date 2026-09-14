# GHC Haskell on the JVM — Grok implementation handoff

This repository-ready handoff defines a guarded implementation program for compiling a named contemporary GHC Haskell profile to JVM bytecode while preserving Haskell semantics through a JVM-hosted runtime system.

It is an **implementation contract and execution scaffold**, not a claim that the compiler already exists. The intended executor is one top-level Grok coordinator using bounded, isolated subagents. The coordinator remains the only integration authority.

## Baseline architecture

The project begins with these decisions:

1. Keep a matching GHC frontend through optimized Core, STG transformations, and unarisation. Export a normalized, versioned `JSTG` representation before Cmm.
2. Make every semantic Haskell continuation explicit. The Java stack may accelerate bounded known-call regions, but correctness never depends on inspecting, preserving, or unwinding Java frames.
3. Implement Haskell capabilities, fibers, masking, asynchronous exceptions, MVars, STM, sparks, timers, and bound threads in the RTS. Loom is not the Haskell scheduler.
4. Use ordinary JVM objects and JVM physical garbage collection by default. Validate an RTS-owned **Haskell Reachability Pass** for ephemerons, blocked-thread reachability, finalizers, and related semantics before considering a packed guest heap.
5. Use JDK Foreign Function & Memory facilities for the native-FFI profile. Maintain a separate pure-bytecode profile only where native loading is unavailable.
6. Treat a named GHC release, JSTG version, runtime ABI, JVM version, word model, and platform ABI as a versioned compatibility profile.

The attached source review is preserved verbatim at `inputs/01-source-cross-review.md`. Later integrated decisions are recorded separately; the original is never rewritten to make it agree retroactively.

## Start here

1. Read `GROK_HANDOFF.md`.
2. Read `AGENTS.md`.
3. Run `make validate`.
4. Give `goal-prompts/ORCHESTRATOR.goal` to the top-level Grok session.
5. Execute Goal 0000 first. Do not skip the architecture-falsification gate in Goal 0001.

A typical invocation is conceptually:

```sh
grok "$(cat goal-prompts/ORCHESTRATOR.goal)"
```

Use the invocation syntax supported by the installed Grok tooling. Goal 0000 must record that tooling and implement or configure a supervised subagent adapter before parallel work begins.

## Authoritative order

When instructions conflict, apply this order:

1. `AGENTS.md` and accepted ADRs;
2. the active `goals/NNNN-*.md` file;
3. the corresponding `goal-prompts/NNNN-*.goal` execution prompt;
4. architecture and operations documents;
5. subagent reports and model suggestions.

An agent-generated claim, passing local test, or benchmark improvement never overrides an acceptance gate.

## Goal graph

The implementation is decomposed into Goals 0000–0019 plus inserted remediations. Historical goals are not renumbered. Every later goal has explicit dependencies and stop conditions in `state/goal-state.json` and `docs/roadmap/PHASE-GATES.md`.

```text
0000 foundation and immutable source/toolchain pins
  ↓
0020 native GHC reproducible oracle artifact chain (F13 remediation)
  ↓
0001 architecture falsification spikes
  ├── 0002 GHC → JSTG adapter
  ├── 0003 JSTG v1 specification and validator
  └── 0004 JVM backend kernel
          ↓
0022 executable JSTG v2 and dispatcher kernel (inserted before 0005)
  ↓
0005 strict end-to-end subset
  ↓
0006 laziness, closures, PAPs, black holes, CAFs
  ↓
0007 explicit stack and synchronous exceptions
  ↓
0008 asynchronous exceptions and stack observability
  ↓
0009 scheduler, capabilities, MVars, masking, throwTo
  ↓
0010 STM, sparks, timers, NIO and bound threads
  ↓
0011 primitive memory, arrays, atomics, Addr and stable handles
  ↓
0012 semantic reachability, Weak#, finalizers and deadlock detection
  ↓
0013 primop coverage and boot libraries
  ├── 0014 Template Haskell, interpreter and GHCi
  ├── 0015 FFI and native profiles
  └── 0016 Cabal and package ecosystem
          ↓
0017 conformance qualification and tooling
  ↓
0018 performance optimization
  ↓
0019 release, upstreaming and version-adapter process
```

## Validation helpers

The handoff itself includes no external Python dependencies.

```sh
make help
make validate
make goal-list
make goal-next
make hashes
```

`make validate` checks required files, goal headings, dependency cycles, prompt coverage, JSON schemas, local Markdown links, and manifest consistency.

## Safety posture

This plan deliberately fails closed:

- no silent move to Cmm;
- no Java-stack-dependent semantics;
- no weak-reference-only assertion of exact ephemerons;
- no bespoke guest heap unless Goal 0001 evidence and an ADR require it;
- no direct-call optimization before explicit-stack/safe-point proofs;
- no CAFs implemented with `<clinit>`;
- no Java interruption or deprecated thread termination used as Haskell asynchronous exceptions;
- no unrestricted agent shell, secret inheritance, recursive agent swarms, or self-merging delegated branches;
- no test, oracle, threshold, or compatibility claim weakened to make progress look green.

The coordinator may continue unassisted while gates pass. When a gate fails, it must create a bounded remediation goal or stop with exact evidence; it must not improvise across an architectural boundary.
