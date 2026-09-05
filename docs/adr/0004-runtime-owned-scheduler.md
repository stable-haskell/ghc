# ADR 0004 — Implement the Haskell scheduler and async protocol in the RTS

- **Status:** ACCEPTED WITH BOUNDS; confirmed by Goal 0001 (2026-09-05)
- **Date:** 2026-08-20

## Decision

Capabilities are normally Java platform carrier threads. Haskell threads are RTS fibers with explicit stacks. Loom may be used internally for isolated blocking helpers only if it does not define `ThreadId`, masking, `throwTo`, interruptibility, scheduling, or reachability semantics.

Java interruption and deprecated forced thread termination are not arbitrary Haskell exception delivery mechanisms.

## Goal 0001 disposition — ACCEPTED WITH BOUNDS

The `deadlock` joint is PASS-WITH-BOUND. A runtime-owned scheduler is what makes
the classification in S-6 expressible at all: the runtime must know which fibers
are blocked on what, and must be able to decide reachability over its own
structures.

Goal 0001 produced its one genuine falsification here. The prototype classified
on `!marked(resource)` alone; S-6 measured that a reachable `ThreadId` is a TRUE
SEMANTIC ROOT for its fiber, so resource-unreachability is NECESSARY BUT NOT
SUFFICIENT. The predicate was corrected on the joint's one justified repeat.

BOUNDS INHERITED. S-6 rests on 20/20 per arm, bounding each at ~15%, and is
scoped to the pinned oracle at `-threaded`, `-N1`, MIO, copying GC, `-O0` -- of
which only `-threaded` was RECORDED; the rest are asserted. It says nothing
about `-N>1`, the nonmoving collector, the non-threaded RTS, `mkWeakThreadId`,
`StablePtr`, or `threadStatus`.
