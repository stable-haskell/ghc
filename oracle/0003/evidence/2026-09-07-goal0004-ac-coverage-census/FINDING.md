<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 AC coverage census after step 5 — two real gaps, one false positive

Governor census over the ten acceptance criteria against the 67 backend tests,
run before step 6 so the remaining steps target what is actually missing.

## Result

| AC | | |
|---|---|---|
| 1 | **NO ENFORCEMENT** | consumes only validated JSTG, rejects unvalidated/feature-mismatched |
| 2 | covered | byte-identical repeated builds |
| 3 | covered | `java -Xverify:all` |
| 4 | **FALSE POSITIVE** | deterministic split/shard — step 6, not written |
| 5 | covered | cross-module symbols, missing/duplicate/profile |
| 6 | covered | no Haskell state in `<clinit>` |
| 7 | covered | IR testable without a bytecode library |
| 8 | covered | classloader unload/soak |
| 9 | **NO TEST** | generated code sandboxable, no credentials/network |
| 10 | open | no unresolved critical/high — the review criterion itself |

## AC1 — a docstring standing in for a check

The code states the precondition and never enforces it:

```
ir.py:66    # --- source binding (validated JSTG, already admitted) ---
ir.py:133   """One validated JSTG binding.
lower.py:3  """Lower a validated JSTG binding to one JVM IR block.
```

`lower()` accepts a `Binding` and trusts it. Nothing calls the validator,
checks the magic, or rejects a feature-mismatched bundle. A caller can hand the
kernel an unvalidated document and it will lower it.

**That is the project's signature defect in its purest form**: a comment
asserting a property no code checks. AC1 is the *first* criterion, and it is
the one with no enforcement at all.

## AC4 — the census's own false positive, worth recording

The keyword scan reported AC4 covered because `shard` appears in
`backend/tests/test_names.py`. That is a **name component** — the shard index
inside a generated name — not a splitting pass. There is no split module and no
split/shard function anywhere.

So the census instrument reproduces the very defect class it was written to
find: **a keyword hit standing in for a property.** Recorded rather than
quietly corrected, because the same instrument would mislead the next reader.
Treat the census as a lower bound on gaps, never as evidence of coverage.

## What this changes for steps 6–8

* **Step 6** (splitting) is confirmed unstarted, as expected.
* **AC1 needs an enforcement point**, not more documentation — the kernel's
  entry must refuse an unvalidated or feature-mismatched bundle, with a control
  observed failing.
* **AC9** (sandboxable execution, no inherited credentials or network) has no
  test at all and belongs in step 7's adversarial pass.
