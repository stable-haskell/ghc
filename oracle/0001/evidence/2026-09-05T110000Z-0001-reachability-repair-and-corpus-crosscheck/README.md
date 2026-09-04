<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reachability: three defects repaired, and CORRECTION 1 CLOSED by third-party cross-check

`ac6: false`.

## The corpus cross-check that had never been run

`CORRECTION 1` (in `2026-09-05T000000Z-…`) recorded that the claimed N=32
model/tracer comparison **was never performed** — the tracer never consumed the
model's corpus, and the two "N=32"s were unrelated experiments sharing a number.
The repair agent could not close it: running the comparison requires reading the
reference model, which would have destroyed the independence the joint depends
on. It said so and stopped, correctly.

**The supervisor is the third party** — author of neither implementation — and
ran it. `CorpusCross.java` drives the TRACER's public `Heap` API with the
MODEL's pinned graphs, so both meet on the same objects instead of each
re-deriving a generator.

```
policy=with_value          graphs=32  agree=32  disagree=0
policy=literal_pseudocode  graphs=32  agree=29  disagree=3
    DISAGREE random-013 tracerOnly=[w3] modelOnly=[]
    DISAGREE random-020 tracerOnly=[w1] modelOnly=[]
    DISAGREE random-021 tracerOnly=[w2] modelOnly=[]
```

**Under the shipped key-conditioned policy the two independent implementations
agree on all 32 graphs.** E1's PASS condition — "matches the independent
reference model" — is met for the first time.

**CORRECTION 2026-09-05 — the A-09 attribution below was FALSE and is retracted.**

The original text claimed the literal-policy control "reproduces A-09's
non-confluence across two implementations written by different authors who never
saw each other's code." **Neither half of that is true**, and an adversarial
reviewer established both:

1. **There is no second implementation in the comparison.**
   `CorpusCross.java:54` calls `SemanticPass.run(h)` — the shipped
   key-conditioned guard — for BOTH columns. The tracer is never run under a
   literal-guard defect switch. The "literal" column is the MODEL alone, so the
   comparison is tracer-vs-model for one policy and model-vs-model for the other.
2. **None of `random-013`/`020`/`021` is non-confluent under the literal
   policy.** All three give identical activation sets under `SYNCHRONOUS`,
   `CHAOTIC_FORWARD` and `CHAOTIC_REVERSE`. The only literal-non-confluent graph
   in the corpus is `random-004`, which the control does NOT flag, because
   `cli.py corpus-decisions` emits `mode=SYNCHRONOUS` only.

**What the control actually shows** is the A-01/A-02 finalizer-policy
difference: in all three graphs the disagreeing node is the finalizer of a weak
record whose key AND value are already marked, with no other incoming strong
edge. That is a genuine, non-vacuous discriminator — it is not a naming artifact,
and the cross-check is not vacuously agreeing — but it is **not** A-09.

The A-09 evidence remains the `HRP-A09` case in the spike itself, which does
run both enumeration orders and does fail when the guard is reverted.

**CORRECTION — the stated bound understates the limits.** `3/32 = 0.094` counts
all 32 graphs as informative draws. **8 of the 32 have no true roots**, so both
sides produce the empty set and 25% of the "agreements" are empty-vs-empty. Over
the 24 informative graphs the bound is **3/24 = 0.125**.

The bound must also name what the comparison does NOT cover, all established by
review: ONE pass per graph (so HRP-005 exactly-once and HRP-006 terminality —
the rows this spike exists for — have no model-agreement evidence at all); ONE
enumeration mode; ONE of the eight fields the model's own
`SEMANTIC_DECISION_KEYS` names (though `weak_live`, `weak_cleared_now` and
`finalizers_scheduled_now` were separately checked by the reviewer and also agree
32/32); and NO power over the admin-edge axis, since admin roots cannot influence
`activated` in either implementation.

## The three repaired defects

**D1 — `ADMIN_ONLY` was declared and never constructed.** `twoEphemeronCycle()`
now builds a real administrative object with two `ADMIN_ONLY` edges through a new
`Heap.addAdminRoot`, plus a second graph distinguishing an `ADMIN_ONLY` edge from
a `STRONG` one. Three controls, each firing on a DIFFERENT assertion so neither
half is carried by the other.

**D2 — 2 of 10 rows had controls.** Now `r7_controls=18`,
`r7_rows_covered=11` (all rows), `r7_defects=17`, `r7_unseen=0`,
`r7_unrestored=0`, `mutants=17 killed=15 survived=2`. Defects are injected as
DATA, never by editing the shipped path, and the runner fails if any declared
defect has no control.

**D3 — the suite could not detect losing its own fix.** New case `HRP-A09` is the
amendment's minimal witness extended to `deRefWeak`. Flipping
`SemanticPass.java:81` back to the literal guard now produces:

```
HRP-A09 pass=false confluent=false
  forward{FA=false V2=false wc=CLEARED}
  reverse{FA=true  V2=true  wc=ACTIVE}
```

`deRefWeak wc` returning `Nothing` or `Just` on nothing but enumeration order.
Source restored and re-verified bit-identical.

## Corrections the repair made to the REVIEW

Recorded because a reviewer's count is evidence, not authority:

**Mutants R05/R12 are EQUIVALENT MUTANTS, not survivors.** The review counted
"removing the clearing-loop ACTIVE guard" among 8 survivors. It is unkillable by
any test: `clearOnce()` returns immediately when already CLEARED, and its early
return is dead code while its one caller tests `state == ACTIVE`. Exactly-once is
protected by two redundant guards, so no single-point mutation is observable.
R15 removes BOTH and IS killed by HRP-005 (`clearCount=2`). The redundancy is
kept and `mutants.json` records the argument so the harness does not report them
as holes.

The repair also notes what its own numbers do not support: "killing 15 of 17
chosen mutants bounds nothing about mutations nobody wrote down."

## Reported, NOT removed — a governor decision remains

**HRP-007 and HRP-008 are vacuous with respect to host GC.** Confirmed:
`registry().size()` on a strongly-held `ArrayList` cannot change, and
`System.gc()` cannot perturb a strongly-held graph, so HRP-008's
`bound~=0.09375` bounds nothing because its 32 draws are not draws.

The new `drop-admin-retention` controls make those assertions fail — but they
model the ABSENCE of administrative retention. **They are evidence about the
detector, not the host collector.** Under the `WeakReference` prohibition the
tracer has no admissible way to exhibit a real host-GC loss, so both rows remain
structural arguments. Assertions left in place and labelled `VACUITY=` in the
artifact. Replacing those rows is a governor decision, not the writer's.

## Verdict

The writer proposed `UNRESOLVED` on the grounds that the corpus comparison had
not been established by anyone. **That ground is now removed** — it agrees 32/32
under the shipped policy, verified by a third party with a discriminating
control.

**Proposed: `reachability = PASS-WITH-BOUND.`** The bound is explicit and
target-defined: two of ten frozen rows (HRP-007, HRP-008) have no non-vacuous
tracer-side assertion for host-GC behaviour, and cannot have one while
`WeakReference` is inadmissible. Their content rests on the model side and on
structural argument.

This verdict is proposed, not recorded as final: it changed after the last
adversarial review and should be attacked before the continuation manifest cites
it.
