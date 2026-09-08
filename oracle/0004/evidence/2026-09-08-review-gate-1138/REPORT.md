<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review gate at 108 commits — TAG WITHHELD

`scripts/review_status.py`: last tag `review-1030`, **108 commits since**,
`REVIEW REQUIRED: stop feature work`. The goal file makes this a hard
constraint: *"stop feature work, run a fresh adversarial review, place an
annotated `review-<n>` tag."*

Fresh read-only adversarial review run over the production backend code
changed in the range — 14 files, 1742 insertions — prioritising the
lowering/emission path. **Recommendation: do not place the tag.**

## Why this matters more than everything else this phase

This session spent seventeen commits on an unrun verification driver. The
mandatory gate review found, in fifteen minutes, **two defects that produce
silently wrong bytecode in code that actually ships** — and both are instances
of the defect class the goal file itself names as seen thirteen-plus times.

## HIGH 1 — a terminating expression gets a fall-through sequel — **[verified]**

`backend/lowering/lower.py:404-412` (strict-seq) vs `:414-421` (branching).

The guard is `_value_slot(dests)`, whose docstring says "A branching case
yields dests=() and cannot be a value. That is a typed refusal." It tests
**emptiness of `dests`** — an enumerated proxy for the real property, *does
this expression fall through to its continuation?* Two shapes evade it:

* **[verified]** `_value_slot` is called on the strict-seq path only
  `if expr.bound is not None` (`:409`), while the sibling branching path calls
  it **unconditionally** (`:421`). And `Case.bound` defaults to `None`
  (`ir.py:112`) — `case e of { __DEFAULT -> body }` with no binder is the
  ordinary sequencing spelling. **The two paths do not pass the same check.**
* A `Ret` scrutinee returns `dests = slots`, which is non-empty, so
  `_value_slot` accepts it even though `OpReturn` has already been emitted.

Trigger the reviewer gives, accepted by `lower()`, `check_plan` *and* `Emit`:
a nested `Case` whose inner alts all terminate, with an outer `__DEFAULT ->
Ret(99#)`. `Emit.emitCase` leaves `needAfter` false, the sequel ops are
emitted at an unreachable PC, and the function **returns 1 or 2 depending on
the input where the correct answer is 99 in both cases**.

`plan.py:_terminates` inspects only the *last* op, so `check_plan` raises
nothing. Nothing downstream scans for a terminator in non-final position.

## HIGH 2 — duplicate tags compared by text, dispatched by value — **[verified]**

`backend/lowering/lower.py:425-429`: `if tag in seen` over a list of **raw
strings**. But `_int_hash_as_java_long` deliberately admits leading zeros, and
`Emit.emitCase` resolves every tag through `Long.parseLong`. Measured:

    '7#'  -> 7      '07#' -> 7
    '0#'  -> 0      '-0#' -> 0      '00#' -> 0

So `("7#", A), ("07#", B)` is two admitted alts and two emitted `ldc 7L`
chains — **`B` is unreachable, silently.** The dominant defect class verbatim:
an enumerated set (the `seen` text list) standing in for the property it names
(distinct tag *value*). The fix is one line — compare over
`_int_hash_as_java_long(tag)`, already computed on the next line.

## MEDIUM 3 — the atom/CASE-tag asymmetry is enforced on one path only

`_check_case_tag` has exactly one caller. `check_plan`, `estimate_pool`,
`encode_block` and `Emit.parseAll` none of them re-derive it, so a hand-built
`Block` — the declared input type — carrying a `Double#` tag reaches
`Long.parseLong("2.0#")` and dies with a Java stack trace as its refusal
reason, rather than at the typed gate.

## MEDIUM 4 — `check_plan` runs outside the raised recursion limit

`emit.py` raises `sys.setrecursionlimit` only around `encode_block`, but calls
`check_plan` before that window; `check_plan` reaches the recursive
`_terminates`. ~1500 nested `OpCase`s — well under `MAX_EXPR_DEPTH = 4096`, so
not a refusable shape — raises `RecursionError`, which both `plan.py` and
`lower.py` state is not an acceptable outcome.

## MEDIUM 5 — the unarisation guard is a tautology over production output

`check_slots_not_arity` compares `len(block.params)` to `len(binding.slots)`,
but `_lower_body` sets `params = tuple(range(len(binding.slots)))`, so it holds
by construction for everything `lower()` emits. It restates its own constant.
The `swapTup` case (Arity=1, two slots) is handled correctly — but **the guard
erected to prove that cannot fail on production output**, so it must not be
counted as coverage for it.

Also: MEDIUM 6, `Loader.identityOf` omits the LEAKY and R2.3 gates its Python
twin applies, so a path-shaped token can reach Launch's stdout, which its own
class doc forbids. LOW 7 (`COST_COPY_SLOT` dead; bounds hand-checked and they
hold) and LOW 8 (unquoted whitespace-delimited wire format mis-parses rather
than refusing).

## Twins checked and found in agreement

`_terminates` vs `Emit.terminates`; `_needs_ldc_int` vs `Emit.loadInt`;
`_emit_lit_text` vs `emitLit`'s discriminator; `inspectClinit` vs
`clinitKind`. **No drift** in any pair. `emitCase`/`emitJump` local-slot reuse
traced and found correct.

## Disposition

**Tag withheld.** Four instances of the project's stated dominant defect class
sit in the four highest-priority files, two of them producing wrong output
from input the whole pipeline accepts. Placing `review-1138` now would reset
the counter over exactly the kind of defect the gate exists to catch — the
error this project has already paid for once, recorded as *"annotation text
does not enforce the missing review."*

## Declared limits of this review

The reviewer read **HEAD state, not the diff**, so it cannot say which
findings are new in this range versus pre-existing. It did not read the four
adversarial plants, `Bank.java`, any test file except `test_identity_agree.py`,
the JSTG authorities under `patches/ghc/jstg/`, or the freeze documents —
every "the freeze says X" is quoted from a module docstring, not the freeze.
Nothing was executed; every bytecode claim is a static trace. Whether HIGH 1
yields a silently wrong answer or an emit-time failure depends on the JDK's
`DeadCodeOption`, which was not confirmed; **either outcome is a defect.**
