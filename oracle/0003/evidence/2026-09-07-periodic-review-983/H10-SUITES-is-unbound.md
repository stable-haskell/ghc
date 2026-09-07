<!-- SPDX-License-Identifier: Apache-2.0 -->
# H10 — `SUITES` mirrors a directory listing and nothing binds it

`tests/foundation/test_documented_suite_counts.py:30`

```python
SUITES = ("adapter", "identity", "sentinel", "jstg")
```

The same four names are hardcoded a second time in the `CLAIM` regex at
`:34-36`. Nothing binds either to the directories that actually hold tests.

Reported by a cleared-context reviewer; **demonstrated here** in an isolated
mirror.

## Demonstrated

Added a fifth suite directory, `patches/ghc/backend/`, with 7 tests.

**Step 1 — the gate-coverage guard does its job:**

```
tests.foundation.test_gate_covers_all_suites   FAILED (failures=1)
```

Good. It forces the new directory into the Makefile loop.

**Step 2 — wire it in, which is what that failure tells a developer to do:**

```
-	for d in adapter identity sentinel jstg; do
+	for d in adapter identity sentinel jstg backend; do
```

**Step 3 — the count guard is now blind:**

```
tests.foundation.test_documented_suite_counts   OK

real per-directory:  adapter 75, identity 31, sentinel 18, jstg 215, backend 7
real total           346
make help advertises 339
```

Understated by 7, guard green. Both sides of the comparison come from the
stale tuple, so a suite that exists, runs in the gate, and passes is simply
absent from "the count a developer reads first" — which is the drift
`test_the_MAKEFILE_help_count_matches_the_tree` was written to stop, one
dimension over.

## Why it is filed rather than fixed

Deriving `SUITES` from the live directory listing (the helper `_adapter_dirs()`
already does exactly this scan in the sibling guard) is a test change, which
the standing rule reserves to the operator regardless of direction. It belongs
to decision **19**'s group — the four "may I strengthen an existing guard?"
asks answerable together.

## Note

This guard has fired correctly three times in this session, each time catching
documented counts I had left stale after adding tests. It works. The defect is
one level up: it checks that the documents agree with `SUITES`, not that
`SUITES` agrees with the tree.
