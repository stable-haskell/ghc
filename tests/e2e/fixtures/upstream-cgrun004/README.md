# Pinned upstream cgrun004

This fixture preserves GHC testsuite case `cgrun004` from revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd` byte-for-byte:

```python
test('cgrun004', normal, compile_and_run, [''])
```

The original program computes `length` of a nine-element `[Int]` list and
prints `9`. The action has no per-test compiler options; the existing official
adapter supplies `-O0`. The unchanged `all.T` adds `g1`, so a normal-only
selector expects one normal result and one skipped `g1` case.

The next coverage hypothesis is the static list value flowing through
`length` and `print`. Static constructor definitions and generic lifted-value
application already have producer/runtime support. This source has not yet
been captured or compiled with the installed target, so readiness remains a
hypothesis. See `evidence.json` for original hash bindings and capture status.
