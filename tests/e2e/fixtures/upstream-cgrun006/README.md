# Pinned upstream cgrun006

This fixture preserves GHC testsuite case `cgrun006` from revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd` byte-for-byte:

```python
test('cgrun006', normal, compile_and_run, [''])
```

The original action has no per-test compiler options. The maintained official
adapter supplies `-O0`. The unchanged `all.T` adds the `g1` way, so the
normal-only selector expects one normal result and one skipped `g1` case. The
upstream source, stdout golden, and GHC license are retained unchanged.

The source computes `length (take (13::Int) ones)` where `ones :: [Int]` is the
recursive lazy knot `ones = 1 : ones`; the upstream golden is `13\n`. The
fixture includes the actual pinned O0 `Main.jstg.json` and its sanitized
`capture.json` provenance. The captured document records `Main.ones` as an
`I# 1` static and `Main.ones1` as a recursive `:` static whose tail refers to
itself. `Main.main_sat` is a closed updatable CAF; it allocates one closed
updatable local thunk for the `take` call, whose body allocates `I# 13`.

The official harness attempt compiled the case unsuccessfully with
`envelope recursive group is outside the producer scope`. Runtime and golden
comparison did not start. This is a producer scope decline, not an unsupported
static-cycle runtime conclusion: `Linker` already admits same-module static
constructor SCCs through its link-holder protocol. No successful runtime or
compatibility claim is made.

`evidence.json` binds the source, golden, original `all.T` declaration, action,
way selection, adapter flags, captured JSTG, and license hashes. The maintained
selector is `GhcTestsuiteNextCodegenCase.test_cgrun006_normal` in
`tests/e2e/test_ghc_testsuite_next_cases.py`.
