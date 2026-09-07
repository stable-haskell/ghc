<!-- SPDX-License-Identifier: Apache-2.0 -->
# H11 — the hiding guard uses the LAST `__main__` block, so two of them hide a class

`tests/foundation/test_no_test_hides_after_main.py:56-63`

```python
main_line = None
for n in tree.body:
    if (isinstance(n, ast.If) and ... n.test.left.id == "__name__"):
        main_line = n.lineno          # reassigned, never broken out of
```

`main_line` keeps the **last** `if __name__` block. Everything between the
first and the last is therefore "before main" as far as the guard is
concerned, and invisible to it.

Reported by a cleared-context reviewer; **demonstrated here** in an isolated
mirror.

## Demonstrated

A module with two `__main__` blocks and a **failing** TestCase between them:

```
direct run    python3 tests/foundation/test_two_main_demo.py
              Ran 1 test   OK          <- the failing test is invisible

discovery     python3 -m unittest tests.foundation.test_two_main_demo
              Ran 2 tests  FAILED      <- it runs

the guard     test_no_test_hides_after_main
              Ran 1 test   OK          <- blind
```

This is the module's own stated defect — a direct run collecting fewer tests
than the gate — reproduced with the hidden test failing, while the guard
written to prevent it passes.

## Direction of the risk

Discovery *does* catch the hidden failure, so the gate goes red. The exposure
is the other way round: a developer running the file directly sees green and
has no signal. The guard exists precisely to stop that divergence, and here it
does not.

## Fix

One word: take the **first** block (`if main_line is None:`) or `min()` over
the matches. It is a test change, so it joins decision **19**'s group as
**19c**.

## Related, lower severity, from the same reviewer and confirmed by reading

The `*test_*.py` pathspec at `:37` matches 259 of 617 tracked `.py` files;
`foo_test.py` is not matched. Benign today, because unittest's default
discovery pattern would not collect such a file either — so a test named that
way is already unrun, which is `test_ungated_provenance_pinned`'s territory
rather than this guard's.
