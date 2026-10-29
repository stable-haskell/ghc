# Pinned upstream cgrun004

This fixture preserves GHC testsuite case `cgrun004` from revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd` byte-for-byte:

```python
test('cgrun004', normal, compile_and_run, [''])
```

The original program computes `length` of a nine-element `[Int]` list and
prints `9`. The action has no per-test compiler options; the existing official
adapter supplies `-O0`. The unchanged `all.T` adds `g1`, so a normal-only
selector expects one normal result and one skipped `g1` case. The GHC license,
source, and stdout golden are retained unchanged.

The actual pinned O0 frontend capture is in `Main.jstg.json`; `capture.json`
binds it to the exact source, frontend, profile, and flags. It contains 18
nested singleton non-recursive local constructor bindings: nine `I#` literals
alternating with nine `:` cells, ending in the external `length` operation.

The official normal selector ran, but the installed compiler declined the
module with `let is outside the producer scope`. Runtime and golden comparison
did not start. `evidence.json` records the capture and compile failure; no
compatibility claim is made.
