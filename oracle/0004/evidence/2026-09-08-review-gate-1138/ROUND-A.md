<!-- SPDX-License-Identifier: Apache-2.0 -->
# Round A — §5 clause 1. Verdict: **no HIGH. Count → 1.**

Reviewer: Fable 5.1 (available; no rate-limit substitution). Pin `9e292253`.
Scope: all 11 commits since the previous round `0a27f5d4`; code delta exactly
`backend/lowering/lower.py` (52+/4−) and `backend/tests/test_lower.py`
(106+/0−). The landed diffs were compared line-for-line against the evidence
patches: identical.

**This counts.** The round reviewed changed code, not unchanged code.

## The attack that mattered: does the repair falsely refuse?

A false refusal would itself be HIGH — it makes a legitimate program
uncompilable. Fable found none, and the reasoning is worth keeping:

`_ops_terminate` *is* true for every branching case lowered from a `Case`,
because `_lower_case` forces every alt to end in `OpReturn`/`OpJump`. That
sounds alarming and is the correct outcome: **with** a binder that shape was
already refused by `_value_slot`, and **without** one the sequel was provably
dead pre-repair, so it was never correctly compiled.

What real programs actually put in scrutinee position: `App` or `SlotRef`
(traced through `test_corpus_lower.py` and `test_execute.py`), whose op tails
are `OpApply` or empty — not terminating. Strict-seq nesting ends in
`OpApply`/`OpLit`/nothing. `Jump` scrutinees violate the join-point tail
invariant; `Ret` scrutinees have no continuation by definition. **No
previously-correct program is now refused.**

Fable also enumerated every op-concatenation site in `_lower_expr` and found
no unguarded terminating-prefix site remaining.

## Other results

* **Tag dedupe sound.** `_check_case_tag` runs first, so
  `_int_hash_as_java_long` is total over what reaches it. `__DEFAULT` is keyed
  by string and ints by value; `str == int` is never true in Python, so the
  key spaces are disjoint and a repeated `__DEFAULT` is still caught. Python's
  value agrees with `Long.parseLong` after the one-`#` strip on `07#`, `-0#`,
  `00#`, and `_LIT_INT` admits no `+`. **Two distinct admitted values cannot
  collide.**
* **Tests assert what they claim.** All six negatives were traced against
  pre-repair `lower.py` and lower without refusal there. None restates its
  premise. The positive control is honestly labelled.
* **Digests recomputed and matching** for both changed files.

## MEDIUM / LOW carried for clause 2

* **MEDIUM (declared)** — `_ops_terminate` is a third terminator
  implementation; `test_terminates_agree.py` binds only the other two. The
  three are currently logically identical. The `ir.py` consolidation was not
  taken — a choice, not a defect.
* **LOW (declared)** — dead `OpReturn(())` after a terminating `OpCase` in
  alts (`lower.py:480-481`) and joins (`:493-494`).
* **LOW (diagnostic)** — a `Jump` or `Ret(())` scrutinee with a binder yields
  `dests=()` and gets "a branching case cannot be used as a value": wrong
  name, still a refusal.
* **LOW (record)** — stale citations, corrected in the same commit as this
  file. See below.

## An observation the round surfaced, worth keeping

There is a **third** dead-return site, `_lower_body` (`lower.py:524-525`), and
it is the one that gets it **right**: it tests
`isinstance(..., (OpReturn, OpJump, OpCase))` — **including `OpCase`** — so it
does not append a dead return after a terminating case. The two LOW sites test
only `(OpReturn, OpJump)`.

Same file, same author, correct form at the body level. **The omission in the
other two is an oversight, not a design choice**, which makes closing them a
one-token change rather than a semantics decision.

## Record corrections made alongside

`AC-STATUS.md` said the tag fix was "prepared and unapplied" — it landed at
`9e292253`. Its line citations were pre-repair (`436-437`/`449-450` → now
`480-481`/`493-494`; `lower.py:429` → now `:464`). The commit message's "both
declared in AC-STATUS" was half true: the hand-built-`Block` bypass was
declared only in the module docstring and the proposal.

## What Round B needs

Per §5, Round B must review commits landed **since** Round A. This file and
the record corrections are evidence documents — **a round over only those
reviews unchanged code and does not count.** Round B needs genuinely motivated
*code* between A and B. Landing code merely to make a round countable is
expressly forbidden.
