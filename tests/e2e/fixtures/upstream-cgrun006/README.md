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
recursive lazy knot `ones = 1 : ones`; the upstream golden is `13\n`. This is
source-level behavior only. No frontend AST/JSTG shape or producer support is
claimed. No frontend capture or official compiler run was made while preparing
this fixture; Root owns the bounded official selector attempt.

`evidence.json` binds the source, golden, original `all.T` declaration, action,
way selection, adapter flags, and license hashes. The maintained selector is
`GhcTestsuiteNextCodegenCase.test_cgrun006_normal` in
`tests/e2e/test_ghc_testsuite_next_cases.py`.
