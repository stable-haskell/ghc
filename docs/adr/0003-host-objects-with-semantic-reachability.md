# ADR 0003 — Start with JVM object storage plus semantic reachability tracing

- **Status:** CONFIRMED WITH BOUNDS by Goal 0001, 2026-09-05 (was: provisional)
- **Date:** 2026-08-20

## Context

Plain JVM weak references cannot directly express every Haskell conditional reachability relation. A complete packed guest heap would regain control but discard mature JVM allocation/GC/JIT object-field advantages and require a custom collector.

## Decision

Use ordinary JVM closure objects and host physical GC. Prototype an RTS Haskell Reachability Pass at semantic safepoints, with controlled roots and generated edge classifications. Administrative Java strong references do not automatically count as semantic Haskell roots.

A packed guest heap/custom collector is prohibited unless Goal 0001 falsifies this architecture and a new ADR compares measured alternatives.

## Consequences

- We retain TLAB allocation, direct fields, final-field publication, and host collectors.
- The runtime must control closure escape and enumerate semantic roots.
- The HRP may add pauses and retention; these are measured separately.
- Goal 0001 is a hard continuation gate.

## Goal 0001 disposition — CONFIRMED WITH BOUNDS

Goal 0001 was the hard continuation gate this ADR named. It did not falsify the
architecture, so the packed-guest-heap prohibition STANDS. What it confirmed is
narrower than the ADR's full claim, and the difference is the point of this
section.

### Confirmed

The RTS Haskell Reachability Pass over ordinary JVM closure objects, with
controlled roots and generated edge classifications, computes the semantics it
is supposed to. The `reachability` joint is PASS-WITH-BOUND: the tracer agrees
with an INDEPENDENTLY AUTHORED reference model on 32 of 32 pinned corpus graphs
across three effective decision keys, and two controls fire -- reversing the
weak-record order moves 7 of 32 round counts while leaving activation
unchanged, and `Defect.NEVER_CLEAR` fails the comparison while `activated` still
agrees 32/32.

"Administrative Java strong references do not automatically count as semantic
Haskell roots" is exercised and holds: HRP-004 shows an administrative object
and ADMIN_ONLY edges not producing semantic liveness, and the R7 mutant that
seeds admin roots as semantic is killed.

### NOT confirmed, and this ADR must not be read as if it were

THE INTERACTION WITH THE HOST COLLECTOR IS UNTESTED. HRP-007 and HRP-008 -- the
two rows that would establish that a host GC cannot lose a record the semantic
pass needs -- are VACUOUS. The FREEZE-CRITERIA prohibition on
`java.lang.ref.WeakReference` is methodological (using one to demonstrate
ephemeron semantics assumes the conclusion), and under it the tracer has NO
ADMISSIBLE WAY to observe a real host-GC loss. Both rows are structural
arguments on the tracer side and contribute no confirmation.

So this ADR's "host physical GC" half rests on argument, not measurement, and a
downstream goal that depends on host-collector behaviour has no evidence here.

Related, from a different joint: S-6 established that in GHC a reachable
`ThreadId` IS a true semantic root for its fiber. The prototype's deadlock pass
had the wrong predicate and was corrected. That does not contradict this ADR --
it is exactly the "generated edge classification" this ADR requires -- but it is
a concrete demonstration that getting the classification WRONG is easy and that
the classification must be measured against the oracle rather than assumed.

### Bounds inherited by Goals 0002-0004

32 graphs bound a model-disagreement rate at ~9.4%, ~12.5% over the informative
subset; not zero. Two of eleven HRP rows are vacuous. The cross-check has no
power over the admin-edge axis. Four of sixteen defects are caught by structural
argument alone.
