# ADR 0004 — Implement the Haskell scheduler and async protocol in the RTS

- **Status:** accepted
- **Date:** 2026-08-20

## Decision

Capabilities are normally Java platform carrier threads. Haskell threads are RTS fibers with explicit stacks. Loom may be used internally for isolated blocking helpers only if it does not define `ThreadId`, masking, `throwTo`, interruptibility, scheduling, or reachability semantics.

Java interruption and deprecated forced thread termination are not arbitrary Haskell exception delivery mechanisms.
