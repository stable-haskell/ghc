# ADR 0002 — Use an explicit Haskell semantic stack

- **Status:** ACCEPTED WITH BOUNDS; confirmed by Goal 0001 (2026-09-05)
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

## Goal 0001 disposition — ACCEPTED WITH BOUNDS

The `stack` joint is PASS-WITH-BOUND. The explicit semantic stack with
trampolining does what this ADR requires: logical overflow does not surface as a
host `StackOverflowError`, and STACK-004's static verifier rejects
liveness-blind rules while accepting compliant ones.

BOUNDS INHERITED. THE VERDICT IS CONDITIONED ON THE HOST INVOCATION and the
spike now measures it: grading runs on a thread created at the declared size and
the deepest recursion must sustain, so `-Xss512k` or `-Xint` yields UNRESOLVED
with a named reason rather than a swallowed crash. Any citation must name the
invocation. STACK-006 searches 105 distinct interleavings, not the 1351
encodings that produce them. `javap -c` cannot see constants reachable only
through an invokedynamic bootstrap. Under the frozen direct-call fuel of 64,
only 1 of 17 STACK-005 injection points is delivered at all; the exhaustive
sweep bounces after every step, which is a strict refinement, not the frozen
operating point.
