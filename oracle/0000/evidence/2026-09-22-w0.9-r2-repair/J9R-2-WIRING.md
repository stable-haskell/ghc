<!-- SPDX-License-Identifier: Apache-2.0 -->
# J9R-2 — escape pattern rejected; W0.3-r3 co-requisite

## Verdict

Moving `tests/jstg_reader/` out of `jvm/*/test` solely so
`tests.foundation.test_java_test_classes_are_gated` stops seeing the harness
is **not an acceptable pattern** (J9R-2 HIGH). The suite stays under
`tests/jstg_reader/` for this tip; it must **not** be moved further outside
gates.

## Integrate only with W0.3-r3

This tip must enter the same governor batch as W0.3-r3's `jstg-reader-check`
Makefile target (W0.9 does **not** edit the Makefile). Widening
`test_gate_covers_all_suites` to `tests/*` is a **W0.3 obligation**.

Example target text (owned by W0.3-r3):

```make
jstg-reader-check: ## W0.9 FE-2/3/5 Java reader/admission suite
	@$(MAKE) --no-print-directory jvm
	@$(PYTHON) -m unittest discover -s tests/jstg_reader -v
```

Until that lands, run locally:

```bash
python3 -m unittest discover -s tests/jstg_reader -v
```

## Prior note

`oracle/0000/evidence/2026-09-22-w0.9-jstg-fe235-r2/W0.3-GATE-WIRING.md`
recorded the wiring ask; this file records the **rejection of the escape**
and the batch co-requisite.
