<!-- SPDX-License-Identifier: Apache-2.0 -->
# E1 adversarial review — corrections, and two decisions

`ac6: false`. Reviewer: **Opus 5** (Fable 5.1 was rate-limited, HTTP 429, twice).

Verdict on the verdict: **CONFIRM `reachability = UNRESOLVED`** — but the
evidence package supporting it was materially weaker than it claimed, and two of
its headline sentences were false. Those are corrected here.

---

## CORRECTION 1 — a false claim in committed evidence

`2026-09-04T220000Z…/README.md` line 91 and `2026-09-04T210000Z…/README.md`
line 111 both state that the pinned corpus "N = 32 bounds a model/tracer
disagreement rate at ~3/32 = 9.4%".

**No model/tracer comparison over the corpus was ever run.** The tracer never
consumes the model's corpus: its only use of the seed is
`new Random(20260820L)` at `HrpCases.java:239`, a coin flip for `System.gc()`
calls in HRP-008. The model ran the corpus against ITSELF (mode/policy
invariance). The two "N=32"s are unrelated experiments that happen to share a
number. `cli.py corpus` / `corpus-decisions` were written expressly so the
tracer would consume the same objects, and were never consumed.

The reviewer ran the comparison that the claim described. **It does not agree.**
Under the tracer's shipped policy the two implementations disagree on the
activation set for `random-010` (node `cw39`), and on `random-004` (`w5`)
against two of the model's three conforming orders. Round counts differ on 6 of
32.

**The joint therefore has TEN comparison points, not forty-two.** The 3/32
sentence is withdrawn. It may not be cited.

## CORRECTION 2 — two of the "nine agreements" are vacuous on the tracer side

- **HRP-007.** `HrpCases.java:209`: `recordsAvailable = h.registry().size() ==
  before` after four `System.gc()` calls. `Heap.registry` is a strongly-held
  `ArrayList`; its size cannot change. `o.id() != null` on a final field is
  likewise constant. The row's falsifier is unreachable by construction. Across
  15 mutants the assertion was true in every run.
- **HRP-008.** Its host-timing half is vacuous for the same reason:
  `System.gc()` cannot perturb a strongly-held graph, so `stable=true` is a
  determinism check on a pure function.

The model's counterparts are real: it computes a physical closure, drops
objects, and has a `host_gc_sees_admin` control that fails with "host GC lost
records: ['K','R']". **These are not the same claim, and the verdict's table
recorded them as agreeing.**

The tracer's own author flagged exactly this at `REPORT.md:131-134`:
"`System.gc()` is not evidence that a collection happened. Do not read
'stable=true' as 'never happens'." The verdict lost it. **The verdict was less
honest than the artifact it graded.** That is the pattern this correction exists
to stop.

Both rows are regraded: **tracer assertion vacuous; model-side coverage only.**

## CORRECTION 3 — the tracer has already chosen a side of A-09

The verdict said "the model ships both readings with NO default", implying the
question was open in the implementations. True of the model, misleading overall:
`SemanticPass.java:81` implements the LITERAL reading and `:77` iterates
`heap.weaks()` in insertion order — exactly `LITERAL_PSEUDOCODE` +
`CHAOTIC_FORWARD`, the configuration A-09 shows to be non-confluent, and the
side DECISION 1 rejects.

## CORRECTION 4 — R7 is not discharged for the tracer

`FREEZE-CRITERIA` R7: an assertion never observed failing is not yet a test. The
verdict cited ONE tracer control as sufficient. Under 14 mutations of the
shipped tracer, **8 survive the entire HRP-001..010 suite**, including deleting
the finalizer `traceStrong`, adopting the key-conditioned guard (so the suite
cannot see A-09 at all), following `ADMIN_ONLY` edges as strong, and removing
the round-cap throw.

`EdgeKind.ADMIN_ONLY` is declared and **never constructed anywhere**. HRP-004's
frozen falsifier is "Java strong admin refs make it active" and the tracer's
HRP-004 graph contains no admin ref at all.

**HRP-004 is currently the only tracer assertion that is a test.**

---

## DECISION 1 — A-09: KEY-CONDITIONED, and §5 must be AMENDED

**Decided.** The finalizer clause is conditioned on the key alone.

The licence is in the frozen document itself: `REACHABILITY-AND-GC.md:96` —
"The actual GHC weak-pointer algorithm and public behavior are the oracle. **The
pseudocode is a hypothesis, not proof.**" §4 is a normative classification; §5's
block is a self-declared hypothesis. Where they conflict, §4 wins. §4:53 makes
value and finalizer ONE class ("conditional value/finalizer"), and one class
takes one activation condition. §5:87 also says "After **the** fixed point",
presupposing a uniqueness the literal reading does not provide.

Verified executably, not textually: over the pinned corpus the key-conditioned
reading agrees with the tracer **32/32 under all three enumeration orders**,
while the literal reading gives 31/32, 30/32, 30/32. Under the literal reading
`FREEZE-CRITERIA` E1's PASS condition is not merely unmet, it is **not a
well-defined predicate**, because the model's answer depends on an order §5
refuses to fix.

**This is recorded as a SPEC FIX, not as "the document already meant this."**
§5:73 literally says the other thing; the indentation is unambiguous. §5 is
defective as written.

**Correcting the earlier verdict**: it said "Resolving it requires an operator
decision, not more engineering." That was wrong. Engineering follows —
`SemanticPass.java:81` implements the rejected side and needs a one-line change,
verified to leave all ten HRP cases passing.

Invalidated by: a GHC-behaviour capture showing real GHC strands a finalizer
when the value is already marked (§5:96 makes GHC the oracle, and that
observation would beat the textual argument outright); or a profile document
selecting the literal reading AND fixing an enumeration order.

### A-09 is real, and stronger than first recorded

The witness reproduces. Three strengthenings:

- **Lead with forward-vs-reverse**, not the three-way comparison including
  `synchronous`. Two enumeration orders of the SAME literal reading diverge,
  both fully conforming to a §5 that fixes no order. That form cannot be
  dismissed as synchronous batching being non-conforming.
- The corpus witness is **degenerate** (`w5`'s finalizer is `w5` itself). A
  minimal non-degenerate witness exists and is verified: `R→K`,
  `wa=(K,V,finalizer FA)`, `wb=(K,V,no finalizer)`. Forward marks `FA`; reverse
  does not.
- **The divergence reaches `deRefWeak`.** The earlier claim "confined to the
  strong closure of the finalizer objects" is literally true but misleading:
  that closure can contain other weak records' KEYS. Verified: add `FA→K2` and
  `wc=(K2,V2)`; forward leaves `wc` live, reverse CLEARS it. That is
  `deRefWeak wc` returning `Just` vs `Nothing`, and contradicts §5:90's
  "finalizers are scheduled exactly once" being well-defined. The model's own
  guard would not have surfaced this: `invariants.py:369-417` compares only
  `activated`, never `weak_cleared_now` or `finalizers_scheduled_now`.

---

## DECISION 2 — A-08: a general rule for rows whose required observation is unstateable

**Decided, as a general rule, because nine matrix rows have this shape** —
HRP-006, DEAD-002, DEAD-004, DEAD-005, STACK-007, STACK-010, STACK-012, FFI-006,
FFI-007 — spanning four of six joints.

> A row whose required observation is unstateable from frozen text still
> discharges its FALSIFICATION duty on its falsifier alone, and is recorded
> **NOT-FALSIFIED**. It contributes no positive confirmation. A joint verdict
> needing positive confirmation from that row is UNRESOLVED on that ground — but
> the hybrid is **not falsified** by it, and that must be recorded rather than
> dissolved into UNRESOLVED.
>
> Test the profile question as "is the profile selectable from ANY frozen
> document?", not "does the required-observation column contain the word
> profile".

The matrix supports this split at its own line 3: categories and "failure
meaning" are frozen, while "exact native outputs and thresholds are recorded by
Goal 0001". The falsifier column is normative; the required-observation column
is partly a recording instruction.

This is **stricter** than crediting the row with a PASS, because it denies the
row any positive credit.

**Applied: HRP-006 = NOT-FALSIFIED.** Representability is demonstrated; the
confirmation duty is unstateable (neither `profiles/initial-profile.json` nor
`oracle/0001/contract.json` selects a finalizer/resurrection profile).

**This reorders the operator's queue.** The earlier verdict said "until a profile
is selected, HRP-006 is ungradeable and the joint stays UNRESOLVED." Wrong.
HRP-006 IS graded. The joint stays UNRESOLVED because of A-09 and the evidence
defects above. Selecting a profile is on the critical path to **PASS**, not to
unblocking falsification.

### Consequence for the stack joint (27bf8b0)

That verdict instructs future writers: "if no frozen document selects the
profile it depends on, report that case UNRESOLVED." **That instruction is
over-broad** and, applied literally, would have made its own STACK-007/010/012
UNRESOLVED. Those grades are correct under this rule — STACK-010's poll profile
is derivable from the contract's pinned fuel 64, and STACK-012's is settled by
the contract's "Forbidden in spikes: Java interruption as Haskell async
delivery" — but the instruction must be amended to the rule above before it
propagates to the remaining joints.

---

## The missing artifact, larger than A-08

`REACHABILITY-AND-GC.md:30` and `:90` both defer to "the selected semantics", and
nine matrix rows defer to a profile. **No document in the repository selects
one.** A `docs/architecture/SELECTED-SEMANTICS.md` covering finalizer
resurrection, thread-handle roots, STM retry classification and async delivery
would convert nine UNRESOLVED-shaped rows into gradeable ones across four joints.
Operator-owned; recommended.

## What the review confirmed

- **Independence is sound**, and is the strongest part of the package. `spikes/`
  did not exist at `7f489d8`, so the model was literally absent from the tracer
  author's tree. Token overlap is entirely spec vocabulary; structurally the two
  diverge throughout (3 edge classes vs 8, different graph per row).
- **`WeakReference` avoidance is real**, verified by scanning every compiled
  classfile's constant pool: no `java/lang/ref` reference anywhere.
- **A-07's arithmetic is correct** (⌊9999/3⌋ = 3333 links vs a 1024-round cap),
  and stronger than recorded: `validate()` never enforces the chain cap, which is
  a generator convention rather than a validated constraint, and "chain" is
  undefined in the contract.
- **The HRP-006 regrade was correct, slightly too harsh** — `resurrected` is
  definitionally true, but representability is genuinely demonstrated. Hence
  NOT-FALSIFIED rather than UNRESOLVED.
- **The artifact hash holds**: an isolated rebuild reproduced
  `sha256 c9ad5654…` bit-identically.

## Queue for the operator

1. Amend `REACHABILITY-AND-GC.md:73-75` to the key-conditioned guard; change
   `SemanticPass.java:81`; re-run.
2. Corrections 1 and 2 above (done in this package).
3. Add per-assertion defect switches to the tracer; build an `ADMIN_ONLY` edge
   into HRP-004.
4. Create the selected-semantics document — it unblocks nine rows.
5. Amend the stack verdict's profile instruction to DECISION 2's rule.
