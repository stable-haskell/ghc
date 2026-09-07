<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2 — AC9 reads DEMONSTRATED against the one property AC10 cannot close

## The two rows

`oracle/0003/AC-STATUS.md:30`

| 9 | no binary encoding, no hidden second semantic model | DEMONSTRATED |

`handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md` §11, on spec rule **R1.6**,
which states *the same property*:

> R1.6 says there is one semantic model and no binary encoding. … every
> syntactic guard is an enumerated approximation … round 18 beat the 663-line
> version six ways in one sitting.

On their face these contradict: one row calls the property demonstrated, the
other calls its enforcement unclosable. AC-STATUS mentions AC9 twice
(lines 92, 113) and **never reconciles them**.

## The distinction that resolves it

They are two questions about one rule, not two rules. The spec binds R1.6 to
AC9 in its own text — R1.6's annotation reads *"(AC9; `test_single_model.py`.)"*
— so "different rules" would be wrong. The split is:

- **AC9 asks whether the rule holds.** Does the shipped tool contain a binary
  encoding or a second semantic model? It does not. `schema.py` generates the
  schema from `features.py` and `canonical.py` rather than carrying a
  handwritten copy, and `test_schema` pins it. That is a checkable fact about
  what exists, and it holds.
- **AC10 asks whether review can certify it.** AC10's criterion is *"no
  unresolved critical/high"*, and the R1.6 findings are exactly that. They
  report the guard can be walked around, not that a second model exists.
  Independent review cannot rule one out, because "computes a second representation" is
  a semantic property and every in-repo guard is a syntactic approximation the
  next reviewer reads and writes around.

Both are true at once. AC9 is a statement about the present tree; the R1.6
HIGHs are statements about the guard's reach over future edits.

## Why this needs to be written down, not left implicit

**It is load-bearing for the decision that gates the goal.** §11 asks the
operator to choose among stating a threat model (A), recording AC10 as PARTIAL
on R1.6 (B), or running round 19 (C). A reader who takes AC9's DEMONSTRATED at
face value will price option B as cheap — "one row already demonstrates the
property". A reader who takes the R1.6 finding at face value will wonder how
AC9 was ever graded DEMONSTRATED. Neither reading is available from the
documents as they stand.

**And the dependency runs the other way too.** If the operator's intended
reading of AC9 is the *enforcement* one rather than the artifact one, then
AC9's row is wrong and should move to PARTIAL alongside AC10 — a second row
changed by the same decision, currently unflagged.

## What I changed

A note in `AC-STATUS.md` stating the distinction and the dependency. It changes
no verdict. It does not assert which reading the operator intends; it names
both and says which one AC9's current grade rests on, so that choosing §11 does
not silently decide AC9 as well.
