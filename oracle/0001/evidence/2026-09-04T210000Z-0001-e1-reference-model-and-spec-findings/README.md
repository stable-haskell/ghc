<!-- SPDX-License-Identifier: Apache-2.0 -->
# E1 — independent reference model, and three findings about the specification

`ac6: false`. Records the E1 reference model and what building it revealed.

## Why this model exists separately

FREEZE-CRITERIA E1 requires the reference model be written WITHOUT reference to
the tracer's implementation: "if one author writes both, that is a finding."
So the model and the tracer were built concurrently by different agents in
file-disjoint worktrees, neither able to see the other. They are independent in
substance as well as by rule — the tracer is Java, this model is Python, and no
code is shared.

`spikes/reachability/reference/`, Python 3.12, stdlib only. 22 tests, ~2 s.
Re-verified in the MAIN checkout, not only in the authoring worktree, because a
worktree's green is the weaker claim.

## FINDING A-09 — the specification does not define a unique fixed point

**This is the headline result, and it is a defect in
`docs/architecture/REACHABILITY-AND-GC.md`, not in any implementation.**

§5's fixed-point body reads:

```
for weak in allActiveWeakRecords:
    if weak.key is marked and weak.value is not marked:
        traceStrong(weak.value)
        activate any semantics-required finalizer reachability
```

The conjunct `and weak.value is not marked` is **anti-monotone**: marking more
can make it false. The finalizer activation sits INSIDE that guard, and §5
specifies no enumeration order for `allActiveWeakRecords`. So if another record
marks `weak.value` first, this record's finalizer is never activated. Two
conforming implementations legitimately disagree about finalizer activation.

**Witness, not argument.** Pinned corpus graph `random-004`, node `w5`:
activated under `synchronous` and `chaotic_reverse`, not under
`chaotic_forward`. Divergence is confined to the strong closure of the finalizer
objects; the structural argument is checked across all 43 graphs.

**Available resolution.** §4 classes value and finalizer as ONE class —
"conditional value/finalizer" (§4, line 7). Reading the finalizer clause as
conditioned on the key alone restores monotonicity and uniqueness. That reading
is implemented, but so is the literal one, as `FinalizerPolicy` with **no
default anywhere**: a caller must name a policy. The model deliberately does not
choose, because choosing would be a specification decision and the tracer would
then be graded against a guess.

**Governor decision required** before the reachability joint can be graded on
finalizer behaviour.

## FINDING A-08 — HRP-006 is not gradeable as written

The falsification matrix's required observation for HRP-006 is "profile-specific
finalizer/resurrection result", which names no observation, and its falsifier is
about representability rather than outcome. No frozen document selects a
profile. Under the contract's vocabulary the resurrection question can therefore
only be `UNRESOLVED`. A PASS would be graded against the model author's guess.
The model asserts only what every reading agrees on.

## FINDING A-07 — the pinned thresholds are not mutually derivable

Max objects 10000 admits an ephemeron chain of ~3300 links requiring ~3300
rounds, which exceeds the pinned 1024-round cap. The round cap is therefore a
real limit a legal-size graph can trip, not a consequence of the object cap. The
generator honours the chain cap of 64 so the pinned corpus cannot trip it; the
cap is enforced loudly and both sides of the 1024 boundary are tested.

## Decisions per case

| ID | model decision | spec-determined? |
|---|---|---|
| HRP-001 | activated {R,K,V}; weak live; nothing finalized | yes |
| HRP-002 | activated {}; K,V inactive; weak cleared | yes |
| HRP-003 | activated {R,K1,V1,K2,V2}; 2 productive rounds | yes (round count flagged A-03) |
| HRP-004 | activated {}; ADM not seeded; both records cleared | yes |
| HRP-005 | pass1 activate; pass2 clear + finalize once; pass3 no transition | yes (terminality flagged A-06) |
| HRP-006 | live key activates; dead key clears, finalizes once. **Resurrection UNRESOLVED** | **no — A-01, A-02, A-08** |
| HRP-007 | host GC preserves {R,K,V,W}; decision identical to no-GC | yes |
| HRP-008 | 8 host-GC schedules -> 1 distinct outcome | yes |
| HRP-009 | chain 64 -> 129 activated / 65 rounds; 1023 -> exactly 1024; 1024 -> raises | yes |
| HRP-010 | validate and semantic_pass both raise, naming `K.mystery` | yes |

Six further ambiguities A-01..A-06 are recorded as DATA in `ambiguities.py` with
supporting quotations, not as prose. The wait-resource half of §5 (E2/DEAD-*)
raises `OutOfScopeError` rather than being guessed at.

## Negative controls — R7 discharged mechanically

21 controls, **21 observed failing**, then passing on restore. Defects are
switches on `Runner`, so the oracle is never edited and nothing can be left
un-restored. Highlights:

- `strongify_weaks` — the weak-references-only implementation FREEZE-CRITERIA
  declares INADMISSIBLE — breaks HRP-002 and HRP-004.
- `seed_admin_roots` breaks HRP-002, HRP-004 and admin-roots-excluded.
- `carry_marks` breaks HRP-005 pass 2: "stale mark kept the dead key activated".
- `host_gc_sees_admin=False` turns HRP-008's 8 schedules into 6 distinct outcomes.
- `max_rounds=10**6` breaks HRP-009 with "DID NOT FAIL LOUDLY".
- `check_literal_non_confluence` fails with "no graph in the corpus exhibits it,
  so A-09 rests on an argument with no instance" — a control guarding this
  package's own headline finding against being vacuous.

Three meta-tests enforce that every check has a control, every switch is used,
and no control is defect-free.

## Bound, stated numerically

The pinned corpus is N = 32 (43 graphs including the named cases). Under R2 that
BOUNDS a model/tracer disagreement rate at ~3/32 = 9.4% (95%) and establishes
nothing about zero. This is asserted numerically in
`TestSampledClaimsStateTheirBound` so it cannot be rounded down in prose later.
Sampled claims rest primarily on structural arguments named in each check's
docstring: order-independence from monotonicity under WITH_VALUE; host-GC
invariance from `activated ⊆ physical closure of (true ∪ admin) roots`;
termination from "every productive round adds >= 1 node".

## Status

No verdict is recorded for the `reachability` joint here. The tracer is still
being written, and A-09 must be resolved before finalizer behaviour is gradeable.
