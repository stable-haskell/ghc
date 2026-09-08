<!-- SPDX-License-Identifier: Apache-2.0 -->
# Repair proposal for the two backend HIGHs — FOR REVIEW, NOT APPLIED

**One current proposal.** Earlier drafts carried stale counts, a withdrawn
expected-99 claim, a "breaks nothing" claim and a request for a semantics
decision, with retractions appended below them. All of that is removed rather
than annotated; git history preserves it. Everything here is current.

Status: **review COMPLETE**, including a Fable 5.1 verdict recorded in-repo at
`FABLE-VERDICT.md`. (The earlier working reviews live under `.agent-runs/`,
which `.gitignore:1` excludes — a later reader cannot re-derive those from the
repository, so `FABLE-VERDICT.md` carries the reasoning that matters.) Independent
verification returned 0 for both `git apply --check` commands and for
`git diff --check 32d48784..e2b0abfe`.

This is **not AC10 acceptance**, and **neither HIGH is closed** by proposal
review. The two patches are kept together so the repair is validated
failing-first when authorized.

**The one remaining integration decision is the explicit test-change
authorization required by the active goal.**

## The two patches

| artifact | numstat | applies | whitespace-only lines |
|---|---|---|---|
| `lower-high1-high2.patch` | 48+/4− `backend/lowering/lower.py` | rc 0 | 0 |
| `test-lower-regressions.patch` | 106+/0− `backend/tests/test_lower.py` | rc 0 | 0 |

Blank context lines are emitted as genuinely empty lines rather than as a bare
space, so `git diff --check` is clean on the patch files themselves while
`git apply --check` still returns 0. Whitespace checks are not weakened; the
artifact representation is fixed.

## What the patches do

* **HIGH 2 — regraded MEDIUM by Fable**, and still worth landing. The
  artifact verifies, builds identically and dispatches correctly; the
  text/value gap is exactly leading zeros and `-0#`, which GHC's printer does
  not emit, so no well-formed source is miscompiled. It is a
  refusal-completeness defect and belongs to §5 **clause 2**. The fix:
  dedupe case tags by `_int_hash_as_java_long(tag)` instead of by
  tag text, keying `__DEFAULT` by text. `Emit.emitCase` dispatches every
  non-default tag through `Long.parseLong`, and the int parser deliberately
  admits leading zeros, so `7#` and `07#` name one dispatch target and the
  second alt body would be unreachable. The value is already computed on the
  following line. **Sound for the admitted domain.**
* **HIGH 1** — a new `_ops_terminate(ops)` predicate, checked on both paths
  **after** `_value_slot`, so the existing branching-as-value diagnostic keeps
  precedence.

## Why refusal, and why this is not a question for the operator

The typed refusal states the **kernel's existing restriction**, and dropping
the dead sequel would **silently discard source** — the defect with a different
spelling. An earlier draft asked the operator to choose between the two as
though this were a general Haskell-semantics question. **It is not, and that
request is withdrawn.**

**One supporting argument is struck.** I wrote that "no frontend `Expr`
adapter establishes nested returns as continuation results". Fable found that
vacuous: there is **no non-test `Binding(` constructor anywhere** in
`backend/` or `patches/` — every binding is hand-transcribed in tests. The
restriction rests on `_value_slot` and `test_lower.py:789`, not on an
adapter.

## What `_ops_terminate` is, precisely

**A last-op predicate with a well-formed-prefix precondition — not a general
reachability proof.** It inspects `ops[-1]`, recursing into `OpCase` alts. It
assumes the prefix is well formed and proves nothing about whether any prefix
op is reachable.

It is also a **third** implementation of a rule already written twice
(`plan.py:_terminates`, `Emit.terminates`). `test_terminates_agree.py` binds
those two to each other and does not know about this one, so nothing detects
drift. Binding all three needs a change to that test.

## Limits — the terminator defect class is NOT closed

* **Alternatives, `lower.py:436-437`** — an alt body whose last op is a
  terminating `OpCase` still gets a dead `OpReturn` appended.
* **Joins, `lower.py:449-450`** — identical shape, identical omission.
* **A hand-built `Block` bypasses `lower()` entirely**, so nothing here
  constrains the declared input type.

This patch closes the two scrutinee-path shapes it names. It does not close
the class.

## Proposed coverage — 7 methods, all validated failing-first

| method | unpatched | patched |
|---|---|---|
| `test_terminating_scrutinee_without_binder_is_refused` (HIGH 1a) | FAIL | ok |
| `test_terminating_ret_scrutinee_is_refused` (HIGH 1b) | FAIL | ok |
| `test_case_tags_equal_by_value_are_refused` (HIGH 2, 3 subTests) | FAIL ×3 | ok |
| `test_branching_outer_case_with_terminating_scrutinee_is_refused` | FAIL | ok |
| `test_jump_scrutinee_is_refused` | FAIL | ok |
| `test_wrapped_terminating_scrutinee_is_refused` | FAIL | ok |
| `test_distinct_tag_values_are_still_admitted` (**positive**) | **ok** | ok |

    unpatched: FAILED (failures=8)      [6 negative methods; the tag test has 3 subTests]
    patched:   Ran 7 tests ... OK

The positive control passes in **both** directions by design — it exists so
the suite cannot pass by refusing everything.

**The Jump case required a fix to be meaningful.** An earlier draft used a
bare `Jump("k", …)` with no binder; the unpatched lowerer already refused that
with `join k is not a binder of this block`, so its red was a **diagnostic
mismatch, not an accepted bad scrutinee**, and the parent-acceptance claim was
false. It now declares a real local `JoinBinder("k", ("v",), Ret(...))`, and
the unpatched lowerer genuinely **accepts** the shape (`Refusal not raised`).

## Module-level validation — COMPLETE, with `refuse` resolvable

The earlier "partial" caveat is resolved. `refuse` lives at
`patches/ghc/adapter/refuse.py`; putting that directory on `PYTHONPATH` is the
repository-established import path, and the scratch tree's `ModuleNotFoundError`
was a scratch-layout artifact, not an open question.

    PYTHONPATH=patches/ghc/adapter python3 -m unittest tests.test_lower

    unpatched: Ran 52 tests ... FAILED (failures=8)
    patched:   Ran 52 tests ... OK

**Zero failures, zero errors on the patched tree.** The eight failures on the
unpatched tree are exactly the six new negative controls (the tag test
contributing three subTests). Nothing else in the module changes state.

The twin differential guard is unaffected in both directions, and it **ran
rather than skipped** — see the Evidence status section for its exact command,
counts and skip status:

    tests.test_terminates_agree   unpatched: Ran 2 ... OK    patched: Ran 2 ... OK

Still not run, and not required for this decision: the corpus checks and the
full gate. No infrastructure retry was spent.

## Evidence status

**Reproduced:** `lower()` accepts these shapes and emits sequel ops after a
terminating op, observed by running it against both trees.

**Correction — the blanket "no javac, no JVM, no Emit run" was stale.**
`test_terminates_agree` *does* compile and execute Java, and it **ran, it did
not skip**, in both trees:

    PYTHONPATH=patches/ghc/adapter python3 -m unittest tests.test_terminates_agree -v

    scratch tree : Ran 2 tests in 4.019s ... OK    (both `... ok`, 0 skipped)
    main checkout: Ran 2 tests in 4.329s ... OK    (both `... ok`, 0 skipped)

It calls `compile_skeleton` (`:127`), `javac`s `plant/PlantTerminates.java`
(`:128-129`) and launches `java -cp … ghcjvm.plant.PlantTerminates` (`:147-148`).
The ~4s runtime is consistent with a real toolchain invocation; a pure-Python
test in this module runs in milliseconds. Note `.cache/` is absent from **both**
trees, so the silent-skip trap the goal file warns about did not apply here —
verified by the per-test `... ok` lines and a zero skip count, not inferred
from the summary.

So `javac` and the JVM **were** exercised — by the twin differential guard.
**But not the emission path**: `PlantTerminates.java:23-33` calls only
`parseAll` and `terminates` by reflection. `Emit`'s emitter was not exercised
by anything in this proposal. An earlier sentence here said "`Emit`, `javac`
and the JVM were exercised", which invited over-reading.

**Scoped statement of what is NOT reproduced:** the original HIGH 1
reproducer has never been **emitted, verified or executed**. No `Emit` run, no
`javac`, no JVM for *that* IR. Whether it would yield a wrong answer or a
verifier rejection is unestablished, and the earlier "returns 1 or 2 where the
answer is 99" claim is **withdrawn** — the IR contract does not establish
nested returns as continuation results.

**Reproduced, to be exact:** that `lower()` accepts the shapes and emits sequel
ops after a terminating op, observed by running `lower()` against both trees.

## What remains blocked

* **The test patch** — by the goal file's explicit rule: *"A test change needs
  EXPLICIT operator approval."* It adds only; no existing assertion is edited
  or weakened, and the existing branching-as-value diagnostic is preserved by
  ordering rather than by modification.
* **The lower patch** — blocked only by being kept together with the test
  patch, so the repair is validated failing-first when authorized. It is
  **not** waiting on a reviewer; independent review and delta are complete.
* **Corpus checks and the full gate** — not run, and not needed for the
  test-change decision. The module-level validation above is complete.

## Related disposition

The four MEDIUMs from the same report are **declared with their measurements**
in `oracle/0004/AC-STATUS.md`, satisfying §5 clause 2 for them without code
changes. The new third twin is declared alongside them.
