<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review of the five HIGH fixes — and a governor grading retracted

Third review round, dispatched against `236b1fc3`, re-verified against the
current tree. It reviewed **the fixes**, not the code they repaired.

**Reviewer:** Opus 5, read-only against the main checkout. This round
produced *contradictory evidence* — it refuted a governor grading — which the
supervising goal routes to Fable 5.1. It was dispatched to Opus 5 before that
routing was re-read, and the substitution is recorded here rather than left
implicit. The **goal-completion review will go to Fable 5.1**, with a fallback
to Opus 5 only on a rate limit, stated in the record.

**Result: 2 HIGH, 2 MEDIUM, 2 LOW, 2 BOUND.** Three of the five fixes were
verified sound. Two were incomplete, and one of those introduced the very
defect class it was closing.

## The retraction

Commit `236b1fc3` graded a residual gap BOUND with this argument:

> such a case estimates at 112 against a budget of 8000, so the peel can
> always place it, and stranding one requires exceeding 8000, which plan.py
> already declares uncovered.

**That argument is wrong, and the sweep behind it was worse.** It assumed at
most one trailing fall-through case. My 384-shape sweep varied the case's
*position* — leading applies and trailing applies — but never placed more
than one case, so it could not have found this no matter how many shapes it
covered. A sweep that varies the wrong dimension is not weak evidence; it is
no evidence, and quoting its `0/384` alongside a structural claim made it
look like two independent confirmations when it was zero.

Reproduced at the current HEAD:

```
ncase=1: shards=[(0,165,'addPrim$s1'),(1,40,None)]  ACCEPTS  non-final ending on CASE: []
ncase=2: shards=[(0,164,'addPrim$s1'),(1,42,None)]  ACCEPTS  non-final ending on CASE: [0]
ncase=3: shards=[(0,164,'addPrim$s1'),(1,43,None)]  ACCEPTS  non-final ending on CASE: [0]
```

The reviewer's sweep varied the dimension mine omitted — ncase 1 to 5 — and
found 0 stranded at ncase=1, 21 at ncase ≥ 2. The finding is regraded HIGH
and is repair 8's first item.

## HIGH

**A — the peel is a single `if`.** Repair 7 peels one trailing fall-through
case. Two in a row and the shard still strands: `continue_to` is set,
`check_plan` accepts, and `Emit.java`'s `moreFollows` emits `clearResults;
return`, leaving the continuation dead. The same 204-becomes-nothing symptom
H3 was filed for, one op later. `if` → `while` gives 0 stranded across all
525 shapes.

**C — the F7 repair's new assertion is a tautology.** It asserts every name
the child receives is `in _CHILD_ALLOW or startswith("LC_")` — restating
`_child_env`'s own predicate using the same constant. It catches a mutation
of the filter body and never one of the allowlist. Adding `OPENAI_API_KEY`
to `_CHILD_ALLOW` leaves the suite green; so does adding `SSH_AUTH_SOCK`,
`ANTHROPIC_API_KEY` and `NPM_TOKEN` together. Exactly two credential names
are enumerated — which is the three-name denylist the module docstring says
it replaced. The repair for a vacuous control reproduced the enumerated-set
defect one layer up.

## MEDIUM

**B — the new `check_plan` rule refuses correct plans at ~4.2%.** A group can
terminate and still have successors, from the unused-joins branch or a
mid-body `OpReturn`; those successors are dead code and the plan was
correct. 600 generated over-budget blocks replayed against both trees: 25
planned before and refuse after, 0 in the other direction. MEDIUM because
the failure is a loud typed `Refusal`.

**D — the overwrite guard guards a path nothing writes.** It checks the
package path; `emit_class` writes `emitted.class`. Nothing writes the package
path except the test, which plants the bytes by hand and so manufactures its
own precondition. On the real route two different classes silently replace
each other's staging file. No wrong artifact results today, since callers use
the return value.

## What was verified sound

**`methods_count`** — the feared `inspect_sizes`-vs-members divergence does
not apply: `Emit.java` builds exactly one method per Model plus the `SLOTS`
field, and `members == sorted(inspect_sizes keys)` was measured on a 3-shard
plan. The bound is exact.

**`Case.bound`** — the riskiest fix, since it changed lowering semantics.
All five attack vectors came back clean: the alias does not leak past the
case (the snapshot is retaken per alt), two alts binding one name get
distinct dests, a binder shadowing a name a join reads still gives the join
its correct free variables, and **determinism is intact because `alias()`
never calls `alloc()`, so the slot bank's `_next` is unperturbed** — 20
in-process emits gave one digest, and five `PYTHONHASHSEED` values gave
identical encodings. That was the specific risk worth naming, and it did not
materialise.

The reviewer also noted honestly that the corpus binder in
`C5Unar-stg.txt:22` is **unused by its alts**, so `pickSum` encodes
byte-identically with and without `bound="tag"`. The corpus does not
exercise the fix; the two dedicated tests do. A fixture that cannot
distinguish the fixed code from the broken code is not coverage, and saying
so unprompted is the standard this project needs.

**The manifest half of the case-fold fix** — `IDENTITY` is ASCII-only, so
`casefold()` has no Unicode gap: `İstanbul.f`, `Große.f`, `Åa.f` and `ıd.f`
are all rejected by the identity gate before the check runs.

## LOW and BOUND

E: a *fresh* `bound` name that an alt also binds via `Unbox` now raises a
typed `Refusal` where it previously lowered — GHC's STG uses unique names, so
plausibility is low. F: a branching case used as a value gives an untyped
`IndexError`, identical before and after these commits, so pre-existing;
noted because it is the same untyped-escape class `MAX_EXPR_DEPTH`'s
docstring forbids. Bounds: a shard consisting *entirely* of trailing
fall-through cases still strands even with `while`, guarded by `len(cur) >
1`; and `>65535` methods reached by invoking `Emit.java` directly bypasses
the Python-side check.

## Not covered

The Java `Emit.emit()` entry point invoked directly; behaviour on a real
case-insensitive volume (reasoned from paths, no HFS+/APFS-CI image was
created); and the four MEDIUM fixes committed at `c6b3d7cf`, which landed
after the review began and are unreviewed.
