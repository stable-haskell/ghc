<!-- SPDX-License-Identifier: Apache-2.0 -->
# E1 reachability joint — verdict: UNRESOLVED

`ac6: false`. Records the independent comparison and the joint verdict.

## Verdict

**`reachability` = UNRESOLVED.** Per the contract's definition: evidence
insufficient; dependents stay blocked.

This is NOT a failure of either implementation. Nine of ten mandatory cases are
determined by the specification, and two independently written implementations
AGREE on all nine. The joint is unresolved because the specification itself does
not determine the tenth, and because A-09 leaves the fixed point non-unique.

Resolving it requires an operator decision, not more engineering.

## The comparison

Two implementations, written concurrently by different agents in file-disjoint
worktrees, neither able to read the other. Independent in substance as well as
by rule: the tracer is Java (`spikes/reachability/src/`), the reference model is
Python (`spikes/reachability/reference/`), no shared code.

| case | reference model | tracer | agree |
|---|---|---|---|
| HRP-001 | determined | pass | yes |
| HRP-002 | determined | pass | yes |
| HRP-003 | determined (A-03 on round count) | pass | yes |
| HRP-004 | determined | pass | yes |
| HRP-005 | determined (A-06 on terminality) | pass | yes |
| **HRP-006** | **AMBIGUOUS — A-01, A-02, A-08** | **pass=true** | **NO** |
| HRP-007 | determined (A-05 on retention) | pass | yes |
| HRP-008 | determined | pass | yes |
| HRP-009 | determined (A-07 on thresholds) | pass | yes |
| HRP-010 | determined | pass | yes |

Tracer: `failed=0 of 10`, `oracle_disagree=0`, artifact sha256
`c9ad5654be831248556add7166638713af308fa5c6d0784c4f4fd7896cefb826`. Verified in
the MAIN checkout, not only the authoring worktree.

## The one divergence, and why it is the point

HRP-006's required observation is "profile-specific finalizer/resurrection
result", and NO frozen document selects a profile.

- The reference model refused to grade it and recorded AMBIGUOUS, on the
  grounds that a PASS would be graded against its own guess.
- The tracer chose a resurrection profile — `pass = phase1Dead && resurrected` —
  and reported PASS. Its own report calls this a "hypothesis".

Both authors read the same frozen documents and reached opposite conclusions.
Neither is careless: the matrix's FALSIFIER for HRP-006 is about
representability ("tracer cannot represent required phase ordering"), and the
tracer did demonstrate representability, which is a real result. What it cannot
do is claim the profile-specific outcome the "required observation" column asks
for, because that column names no observation.

**Credit where due**: HRP-006 phase 1 — dead key clears, finalizer scheduled
exactly once, nothing marked — IS spec-determined, and the two implementations
agree on it exactly. Only the phase-2 resurrection claim is ungradeable.

Regraded: **HRP-006 = UNRESOLVED**, with representability recorded as
demonstrated.

This divergence is only visible because the two authors could not see each
other. A single author would very likely have implemented one reading
consistently in both and reported a clean 10/10 — the comparison would have
proved only that a choice agrees with itself.

## Blocking decisions, operator-owned

1. **A-09 FinalizerPolicy.** `REACHABILITY-AND-GC.md` §5's guard is
   anti-monotone and §5 fixes no enumeration order, so finalizer activation is
   order-dependent. Witness: corpus graph `random-004` node `w5`. §4 classes
   value and finalizer as ONE class ("conditional value/finalizer"), which
   supports the key-conditioned reading and restores monotonicity. The model
   ships both readings with NO default; a caller must name one.
2. **A-08 HRP-006 profile.** Until a profile is selected, HRP-006 is
   ungradeable and the joint stays UNRESOLVED.

## Evidence quality

- Tracer R7: reintroducing admin roots makes HRP-004 FAIL (`allInactive=false`),
  restoring makes it pass. Observed, not asserted.
- Tracer avoids `java.lang.ref.WeakReference`, which FREEZE-CRITERIA declares
  INADMISSIBLE as proof of ephemeron behaviour.
- Model: 22 tests, 21 negative controls all observed failing, including
  `strongify_weaks` (the inadmissible implementation) and
  `check_literal_non_confluence` (guards A-09 against being vacuous).
- Bound: pinned corpus N = 32 bounds a model/tracer disagreement rate at
  ~3/32 = 9.4% (95%) and establishes nothing about zero.
