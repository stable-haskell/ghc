<!-- SPDX-License-Identifier: Apache-2.0 -->
# H6 — the freeze derivation replaced a document list with a directory list

`tests/foundation/test_normative_documents_frozen.py:71-73`

```python
NORMATIVE_ROOTS = ("docs/spec/", "docs/policy/", "docs/adr/", "docs/architecture/")
NORMATIVE_FILES = ("docs/testing/GOAL-0003-FREEZE.md",)
NORMATIVE_GLOB  = "goals/0003-"
```

Reported by a cleared-context reviewer; **verified here directly against
`git ls-files`**, which is the part that makes it a finding.

## What the change did and did not fix

Converting `NORMATIVE_DOCS` from a hand-written allowlist into a derivation was
right, and the derived set *is* pinned in both directions. But the derivation's
own inputs are four hardcoded directory prefixes, one hardcoded filename and
one hardcoded prefix, and **nothing binds any of them to anything**.

The class was repaired at the document dimension and reopened one level up, at
the directory dimension. That is this review's recurring shape (see `REPORT.md`,
"Note for the next review").

## The instance that proves it is live

`docs/testing/GOAL-0002-FREEZE.md` opens:

> Frozen at `1c6d4f9c` (Goal 0001 completion), before any adapter code exists.
> Nothing below may be changed after implementation results are visible except
> by an explicit invalidating revision that states what was learned.

It is a freeze document by its own first sentence, it has the **same name shape
and the same directory** as the one file that had to be added to
`NORMATIVE_FILES` by hand — and it is not frozen.

## Everything else currently outside the derivation

Measured with `git ls-files 'docs/**/*.md' 'goals/*.md'`, minus the covered
roots:

- `docs/testing/` — `GOAL-0002-FREEZE`, `GOAL-0001-EXPERIMENT-CONTRACT`,
  `GOAL-0001-FALSIFICATION-MATRIX`, `CONFORMANCE-PLAN`, `ORACLE-POLICY`,
  `RISK-REGISTER`
- `docs/operations/` — all five, including `SECURITY-AND-SUPPLY-CHAIN.md` and
  `REVIEW-CHECKLIST.md`
- `docs/roadmap/` — `FILE-OWNERSHIP`, `INTERFACE-MAP`, `PHASE-GATES`
- `docs/research/SOURCE-REGISTER.md`
- `goals/` — every goal file except `0003-*`, including the completed
  `0000`, `0001`, `0002` and the next goal `0004`

## Why this is filed, not fixed

Two different questions are tangled here, and only one is mechanical.

1. **Mechanical:** `docs/testing/GOAL-0002-FREEZE.md` is a freeze document
   whose sibling is already hand-listed. Adding it is the same category as the
   entry that exists.
2. **Governance:** whether `docs/operations/`, `docs/roadmap/`,
   `docs/research/` and the completed goal files are *normative* is a policy
   call. Freezing a document says it may not be edited without an invalidating
   revision. That is the operator's to declare, not a mechanical widening — and
   deriving the roots automatically would decide it silently for every future
   directory as well.

Filed as decision **18**.
