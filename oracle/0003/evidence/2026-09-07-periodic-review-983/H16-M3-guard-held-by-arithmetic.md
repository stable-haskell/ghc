<!-- SPDX-License-Identifier: Apache-2.0 -->
# H16 — the M3 guard passed with review 928's own bug restored

Reported by review 983's validator reviewer. **One half reproduced, one half
not**, and the difference is recorded rather than smoothed over.

## Reproduced: the guard survives the bug it was written for

`test_a_rule_span_cannot_be_truncated_by_prose_inside_it` exists because review
928's M3 found the previous version computing bounds on the *clean* spec and
slicing a *different* string, so the assertion held by arithmetic. The fix
threaded the poisoned text through `_rule_bounds`.

Reverting exactly that —

```python
-        text = self.text if text is None else text
+        text = self.text
```

— **survives the entire suite**. The guard asserts the marker is *inside* the
span (`assertIn("## 6. and more", collapsed)`), and the marker sits mid-rule,
far from the span end, so a containment check cannot see a span that ends
short.

## NOT reproduced: the second half of the claim

The reviewer also reported that reverting the round-13 section cut *as well*
survives. Applying both — `text = self.text` plus a `find("## 6.", start)`
section bound — the suite **FAILS (failures=2)** in my rendering. Either the
reviewer's rendering of that cut differed from mine, or that half of the claim
is wrong. **It is recorded as not reproduced**, not repeated as fact.

## Fixed: assert the END, which is the load-bearing edge

```python
self.assertTrue(poisoned[b:].lstrip().startswith("**R2.5**"), …)
```

With review 928's bug restored, this fires and prints where the span actually
stops:

```
R2.4's span does not end at the next rule. It ends at
  "s_rejected`.)*\n\n**R2.5** A key prefixed `x-` is optional. A "
```

— the span is cut **16 characters early**, mid-citation, leaving that remainder
unfrozen. That is exactly the defect the test is named for, and a containment
check is blind to it by construction.

```
review 928's M3 bug restored  ->  FAILED (failures=1)
clean tree                    ->  OK
```

## Instrument note against myself

My first attempt at the second defect edited a **docstring** line describing the
old behaviour, not the code, and I nearly recorded the resulting "OK" as
confirmation. The `sec = min((s for s in sections …))` line is the code; line
437 is prose about it. A mutation that edits a comment proves nothing, and the
green it produces looks identical to a real survival.

My first control run was also invalid — I re-ran it without restoring the
mirror, so it reported FAILED for the defect still in place. Re-run properly:
clean tree OK in both the mirror and the real tree.
