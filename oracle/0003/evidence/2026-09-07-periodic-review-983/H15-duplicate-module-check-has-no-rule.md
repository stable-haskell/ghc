<!-- SPDX-License-Identifier: Apache-2.0 -->
# H15 — the duplicate-module check enforces a rule the spec does not state

Reported by review 983's validator reviewer; **verified here** against the spec
text and the code's own standard.

## The standard being applied

`validate.py:6`, the module's own docstring:

> a rule with no check here, **or a check with no rule there**, is a defect

## The check

```
modules=M1,M1,M2  ->  R2.1: modules names 'M1' more than once
```

## The rule it cites

R2.1's frozen span, read in full, defines the header keys and says:

> A key MUST appear at most once: two headers with the same key and different
> values are a contradiction

That is about header **keys**. The span contains neither "more than once" about
module names, nor "duplicate" in any form. Nothing in R2.1 makes
`modules=M1,M1,M2` invalid.

The code comment at `:296` states the gap itself, accurately:

> R2.1 has a duplicate-KEY check and an empty-element check and **no
> duplicate-ELEMENT check**

so a repeated module name has no rule of its own and was attached to R2.1's
label.

## What is NOT wrong

The reclassification from R3.1 to R2.1 (review 928's M7) was correct and is
well tested: a duplicate module previously reported as "stg records are not in
modules order", naming the wrong defect entirely. Deduping before the order
comparison, so order and duplication are independent, was also right and was
found by mutation. The behaviour is better than it was; it is the **attribution
to a spec rule** that has no basis.

Also confirmed: no test, spec line or document anywhere still asserts the old
R3.1 attribution.

## The decision, because both repairs are the operator's

| | repair | why it is yours |
|---|---|---|
| **a** | add a duplicate-element clause to R2.1 | `docs/spec/JSTG-V1.md` is frozen and normative; changing it needs an invalidating revision |
| **b** | remove the check | it removes an enforcement that catches a real malformed document, which the standing rule bars me from doing |

**If you decline both:** the reader keeps a check that is right in behaviour and
wrong in citation, and `test_spec_coverage.test_R2_1_states_the_two_rules_the_code_enforces`
keeps asserting two rules while the code enforces three — so the guard designed
to catch exactly this cannot see it.

Filed as decision **21**.
