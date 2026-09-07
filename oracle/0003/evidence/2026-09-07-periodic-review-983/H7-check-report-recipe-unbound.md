<!-- SPDX-License-Identifier: Apache-2.0 -->
# H7 — check-report's recipe is bound to CHECKS by name, not by behaviour

`tests/foundation/test_gate_covers_all_suites.py::test_check_report_covers_every_check`

Reported by a cleared-context reviewer; **demonstrated here in an isolated
mirror**, which is what makes it a finding.

## The gap

The test compares two sets of *names*: `check:`'s prerequisite list, and the
`CHECKS :=` variable. `_check_report_list()` is a regex over
`^CHECKS\s*:=` — it never reads the `check-report:` recipe. Nothing asserts
the recipe's loop iterates `$(CHECKS)`.

## Demonstrated

Isolated `git clone --local --no-hardlinks` mirror. `CHECKS` left listing all
17; only the recipe's loop changed:

```
-	for t in $(CHECKS); do \
+	for t in validate; do \
```

```
baseline                    Ran 4 tests  OK
recipe gutted to one check  Ran 4 tests  OK      <- guard blind
make check-report           "0/1 passed"         <- n is 1, not 17
```

The guard cannot see it because both sides of its comparison come from the
variable, and the variable was not touched.

## Why it matters here specifically

`check-report`'s tally is what this review — and the completion record — cite
as evidence the gate is green. "17/17" is a number the recipe prints about
itself. If the loop ever narrows, the report reads clean and the guard agrees,
which is the exact failure the test's own class docstring says it exists to
prevent, one level down.

## Fix, and why it is filed

Three lines: parse the `check-report:` recipe, extract the loop's iterable,
assert it is `$(CHECKS)`. That is a test change, so it is the operator's.

**Grouping note.** Decisions 16, 17, 18b and this one are the same shape — *may
I strengthen an existing guard?* — and can be answered as one. None weakens
anything; the standing rule reserves test changes regardless of direction,
which is why they are asked rather than done.
