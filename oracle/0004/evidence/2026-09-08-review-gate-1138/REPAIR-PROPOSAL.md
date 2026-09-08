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
