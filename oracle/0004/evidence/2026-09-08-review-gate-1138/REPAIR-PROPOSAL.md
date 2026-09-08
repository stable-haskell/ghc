<!-- SPDX-License-Identifier: Apache-2.0 -->
# Repair proposal for the two backend HIGHs — FOR REVIEW, NOT APPLIED

Two patches, both unapplied, both `git apply --check` clean at this pin.

| artifact | numstat | applies |
|---|---|---|
| `lower-high1-high2.patch` | 48+/4− `backend/lowering/lower.py` | rc 0 |
| `test-lower-regressions.patch` | 62+/0− `backend/tests/test_lower.py` | rc 0 |

**The test patch is withheld pending approval.** The goal file requires
explicit operator approval for a test change, and adding regression cases is
a test change. It adds only; it weakens nothing and edits no existing
assertion.

## Failing-first validation — RUN, not planned

Against **current** source, the four proposed tests fail:

    Ran 4 tests ... FAILED (failures=5)     [5 failures: one test has 3 subTests]
    AssertionError: Refusal not raised

Against the **patched** copy, they pass:

    Ran 4 tests in 0.001s ... OK

And the three reproducers, run directly against both trees:

| shape | current | patched |
|---|---|---|
| HIGH 1(a) terminating scrutinee, no binder | **ACCEPTED** → `OpCase, OpLit, OpReturn` | refused: "continuation is unreachable" |
| HIGH 1(b) `Ret` scrutinee, with binder | **ACCEPTED** → `OpReturn, OpLit, OpReturn` | refused: same |
| HIGH 2 `7#` and `07#` | **ACCEPTED** → 1 `OpCase` | refused: "duplicate case tag value 07#" |

The op sequences match the reviewer's static prediction exactly: sequel ops
after a terminator.

## Evidence status — corrected per the monitor

**Reproduced (no longer a static trace):** that `lower()` accepts all three
shapes and emits sequel ops after a terminating op. Observed by running
`lower()` against both trees.

**Still a static trace, NOT reproduced:** every claim about the resulting
*bytecode* — that the sequel lands at an unreachable PC, that the function
returns 1 or 2 instead of 99, and that the second alt body is dead. No
`javac`, no JVM, no `Emit` run. Whether HIGH 1 yields a wrong answer or a
verifier rejection depends on the JDK's `DeadCodeOption`, unconfirmed. Both
outcomes are defects; which one it is remains untested.

## The semantics choice behind HIGH 1's fix — confirmed before choosing

Two repairs were possible: **refuse** the shape, or **drop** the dead sequel.
Chosen: refuse, on the module's own precedent. `_value_slot`'s docstring
already says a branching case used as a value "is a typed refusal, not
IndexError", and `lower.py` refuses every other inexpressible shape by name.
Dropping would silently accept IR the module cannot express.

Note the counter-precedent, declared: `lower.py:436` already appends a dead
`OpReturn` after an alt body whose last op terminates. That is the same class,
benign, and this patch does not change it. **If the intended semantics is
"drop, don't refuse", this patch is the wrong shape and should be rejected —
that is the decision to make before applying it.**

## What the patch does

* **HIGH 2**, one predicate: dedupe by `_int_hash_as_java_long(tag)` rather
  than by tag text, keyed on `__DEFAULT` by text. The value is already
  computed on the following line.
* **HIGH 1**, a new `_ops_terminate(ops)` predicate over the returned op
  tuple, mirroring its twins `plan.py:_terminates` and `Emit.terminates`,
  checked on **both** paths — the strict-seq path before the binder test, and
  the branching path before the scrutinee prefix is kept. Emptiness of `dests`
  could not express the property: it is false for `Ret`, and never consulted
  when `Case.bound` is `None`.

## Not addressed by this patch

The four MEDIUMs from the same review: `_check_case_tag` on one path only,
`check_plan` outside the recursion window, the tautological
`check_slots_not_arity`, and the `Loader.identityOf` twin gap. Clause 2 of the
freeze's §5 requires each **closed or declared with its measurement**.


---

# Corrections after the fresh review of 32d48784

Five, all incorporated. Patches regenerated; both still `git apply --check`
clean (`lower` 48+/4−, tests 61+/0−).

## 1. The proposed class was appended AFTER `unittest.main()` — fixed

`test_lower.py` ends with the `if __name__ == "__main__"` guard, so direct-file
execution would not have discovered the new class. It now precedes the entry
point. **[verified]** `python3 test_lower.py TerminatorAndTagValueTests` →
`Ran 4 tests ... OK`.

## 2. "All four tests fail" was wrong — the positive control passes

**[verified]** exact result against current source: **5 failures across 3
methods**, and the positive control **passes**.

| method / subTest | current |
|---|---|
| `test_case_tags_equal_by_value_are_refused` (`7#`,`07#`) | FAIL |
| … (`0#`,`-0#`) | FAIL |
| … (`0#`,`00#`) | FAIL |
| `test_terminating_ret_scrutinee_is_refused` | FAIL |
| `test_terminating_scrutinee_without_binder_is_refused` | FAIL |
| `test_distinct_tag_values_are_still_admitted` | **ok** |

The positive control passing pre-repair is correct and required: it proves the
suite is not simply refusing everything.

## 3. The docstring claimed a test that does not exist — corrected

It said "a differential test binds all three". **[verified]**
`test_terminates_agree.py` binds `plan._terminates` and `Emit.terminates` —
**two**. It does not know about `_ops_terminate`, which is a **third**
implementation of the same rule bound by nothing. The docstring now declares
that as a risk rather than asserting coverage. Binding all three needs a
change to that test, which needs approval.

## 4. The repair preempted an existing regression — fixed, assertion untouched

The reviewer found that the new refusal fired **before** `_value_slot` in
`BranchingCaseAsValueTests.test_branching_case_as_a_value_is_a_typed_refusal`
(`test_lower.py:789-808`), which requires both "branching" and "value" in the
diagnostic — and the new message has neither. A branching case's alts all
terminate, so `_ops_terminate` was true and preempted the existing message.

Fixed by **ordering, not by changing the assertion**: `_value_slot` runs first
on both paths, so the existing diagnostic contract is preserved.
**[verified]** `BranchingCaseAsValueTests` → `Ran 2 tests ... OK`, and the
whole suite is unchanged against a control:

    unpatched control : Ran 45 tests ... FAILED (errors=1)
    patched           : Ran 49 tests ... FAILED (errors=1)

The single error is identical in both — `ModuleNotFoundError: No module named
'refuse'`, an artifact of the scratch tree, since the adapter lives outside
`backend/`. **The patch adds four tests and breaks nothing.**

## 5. The expected-99 claim is WITHDRAWN

The reviewer finds the typed refusal defensible at the current kernel
boundary, but on this IR contract a `Ret` becomes a method `OpReturn`, and no
frontend `Expr` adapter establishes nested returns as continuation results.
**So "the function returns 1 or 2 where the correct answer is 99" is not
established** and is withdrawn.

What survives: `lower()` accepts a shape whose continuation is unreachable and
emits sequel ops after a terminator — reproduced. The *consequence* of that,
in bytecode or in source semantics, is not established. HIGH 1 is therefore
**not resolved** pending the final review; the patch is the proposed
disposition, not a settled one.


---

# FINAL corrected proposal — revise-before-integration, not accepted

Per `lowering-review-32d48784.md`. Verdict: **revise before integration.**

## The refusal is the EXISTING kernel restriction — not a semantics question

I framed this as an operator decision between "refuse" and "drop". **That
framing was wrong and is withdrawn.** The review finds the typed refusal
supported as the kernel's *existing* restriction: on this IR contract a `Ret`
becomes a method `OpReturn`, and no frontend `Expr` adapter establishes nested
returns as continuation results. So refusing a shape whose continuation is
unreachable states a restriction the kernel already has. **Nobody needs to
invent general Haskell semantics for this fix**, and I should not have asked.

Corollary, already withdrawn and restated: the expected-99 claim is **not
proven**. What is reproduced is that `lower()` accepts the shape and emits
sequel ops after a terminator.

## What `_ops_terminate` is, stated precisely

**A last-op predicate with a well-formed-prefix precondition — not a general
reachability proof.** It inspects `ops[-1]` and, for `OpCase`, recurses into
alts. It assumes the prefix is well formed; it does not prove any op in the
prefix is reachable. Anything relying on it for reachability is relying on
more than it establishes.

## Limits — the terminator defect class is NOT closed

Two dead-return paths remain, both using the same last-op check that does
**not** recognise a terminating `OpCase`:

* **alternatives**, `lower.py:436-437` — an alt body whose last op is a
  terminating `OpCase` still gets a dead `OpReturn` appended;
* **joins**, `lower.py:449-450` — identical shape, identical omission.

And **a hand-built `Block` bypasses `lower()` entirely**, so neither the
repair nor these two sites constrain the declared input type at all.

This patch closes the two shapes it names on the scrutinee path. It does not
close the class.

## New coverage added, per the review

Three cases the first draft lacked, all failing-first:

| case | why it was a gap | unpatched | patched |
|---|---|---|---|
| branching **outer** Case | every other case took the strict-seq path; this takes the other branch, with a different message | FAIL | ok |
| `Jump` scrutinee | the other terminator `_ops_terminate` recognises; nothing reached it | FAIL | ok |
| wrapped terminating scrutinee | shows the predicate looks through a prefix | FAIL | ok |

Existing diagnostic assertions are untouched.

## Exact validation counts — a PARTIAL comparison, stated as such

`TerminatorAndTagValueTests`, 7 methods:

* **unpatched**: `FAILED (failures=8)` — 6 negative methods fail (the tag test
  contributes 3 subTests), and `test_distinct_tag_values_are_still_admitted`
  **passes**, as it must.
* **patched**: `Ran 7 tests ... OK`.

Whole `test_lower` module in the scratch tree:

* **unpatched**: `FAILED (failures=8, errors=1)`
* **patched**: `FAILED (errors=1)`

**The single error is present in BOTH and is `ModuleNotFoundError: No module
named 'refuse'`** — the adapter lives outside `backend/`, which my `cp -R
backend` scratch tree does not contain. **This is a partial comparison and is
not proof that the patch breaks nothing.** Outstanding and not run: the full
module with `refuse` resolvable, the guard checks, and the corpus checks.

## What remains blocked, and by what

* **The test patch** (`test-lower-regressions.patch`, 7 methods) is blocked by
  the goal file's explicit rule: *"A test change needs EXPLICIT operator
  approval."* It adds only — no existing assertion is edited, none weakened.
* **The lower patch** is blocked on the final review completing, not on a
  semantics decision. That decision is withdrawn.
* **Full-module, guard and corpus validation** is blocked on running them with
  `refuse` resolvable. Not attempted: no additional infrastructure retry, no
  full gate.
* **HIGH 1 is not resolved.** The patch is a proposed disposition.
