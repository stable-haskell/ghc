# ADR 0002 — Use an explicit Haskell semantic stack

- **Status:** accepted
- **Date:** 2026-08-20

## Context

Tail calls alone do not capture the requirement. Asynchronous exceptions, thunk update, black holes, masking, stack overflow, stack capture, IPE/profiling frames, and `noDuplicate#` require semantic continuations that the RTS can inspect and preserve.

## Decision

All semantic frames are explicit in fiber-owned segmented stacks. The Java stack may accelerate bounded known-call regions but is empty of unique semantic state at every Haskell safe point. Host stack overflow is prevented rather than used as semantics.

## Consequences

- Correctness is independent of JVM frame inspection.
- Generated code needs bounce/poll discipline.
- Direct-call optimization carries proof obligations.
- Explicit stack layouts become an RTS ABI and observability surface.
