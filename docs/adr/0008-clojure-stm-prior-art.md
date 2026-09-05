# ADR 0008 — Clojure's STM as prior art: adopted for commit/conflict, not for blocking

- **Status:** accepted (2026-09-05)
- **Date:** 2026-09-05
- **Goal:** 0001 (recorded during, does not change any recorded verdict)

## Context

The prior-art survey for concurrency on the JVM contains NO reference to
Clojure anywhere in this work. That is a genuine gap: Clojure ships the most
widely deployed software transactional memory on the JVM, and omitting it from
the survey leaves the impression that JVM-hosted STM is unproven. It is not.

## What Clojure's STM is

Library-level MVCC: `ref`, `dosync`, `ensure`, `commute`, `alter`, with
retry-on-conflict. It is implemented above the JVM with no runtime
modification, and it is production-proven at scale for both viability and
performance.

## What it does NOT solve for us

GHC's STM is RTS-INTEGRATED, and the specific property this goal measured lives
in the integrated half.

`DEAD-005`, recorded as `S-4` in `docs/architecture/SELECTED-SEMANTICS.md`:
**STM retry with no possible writer IS classified.** That is `retry` blocking
on a TVar until someone writes it, with the RTS proving VIA REACHABILITY that
no writer can ever exist, and raising `BlockedIndefinitelyOnSTM`.

Clojure has no `retry`/`orElse` in that sense, and nothing analogous to that
deadlock proof. Its transactions abort and re-run on conflict; they do not
block awaiting a write that reachability can prove will never come.

So the two systems overlap on the commit/conflict machinery and diverge exactly
where Goal 0001 took a measurement.

## Decision

Record Clojure's STM as ESTABLISHED PRIOR ART for the commit and conflict half
of any STM the backend needs: it demonstrates that MVCC transactional memory is
viable and performant on the JVM without runtime changes, and its design is
worth mining for that layer.

Record explicitly that it is NOT prior art for the reachability-integrated
blocking half. `BlockedIndefinitelyOnSTM` requires the same TSO-reachability
machinery as `BlockedIndefinitelyOnMVar` (see S-6), and that has no Clojure
analogue.

## Consequences

- No recorded Goal 0001 verdict changes. S-4 stands as measured.
- A future STM goal may cite Clojure for the transactional layer and must NOT
  cite it for the blocking/classification layer.
- The prior-art survey gap is closed for STM specifically. Other JVM-hosted
  functional runtimes have not been surveyed and this ADR makes no claim about
  them.
