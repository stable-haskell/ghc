# Pinned upstream cgrun005

This is one prepared selector from GHC testsuite revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`:

```python
test('cgrun005', normal, compile_and_run, [''])
```

The unchanged `codeGen/should_run/all.T` also adds `g1` for this test when
the suite is not in fast mode. The maintained selector runs `normal`; the
expected denominator is one normal pass plus one `g1` skip. It retains the
original `-O0` adapter action and does not add test or compiler flags. The
upstream `cgrun005.hs`, `cgrun005.stdout`, and GHC license are copied here
byte-for-byte or unchanged.

This case is a small integer arithmetic and `print` program:

```haskell
main = print foo
foo :: Int
foo = ((1 + 2 + 32767 - 4) * 6)
```

It provides a direct arithmetic/IO integration probe without T7689's strict
`I#` bindings or nested `case` AST. The source has a single top-level `Int`
constant; whether that path is admitted by the current native producer is
unverified until the official harness attempt.

Source, expected output, and all.T SHA-256 bindings are in `evidence.json`.
`Main.jstg.json` is the actual pinned frontend `-O0` capture. It binds the
exact non-recursive let shape, including three nested ordinary local thunks.
`ModuleLocalThunkMethods` now emits source-bound owner and private methods for
that shape, with ordinary `Thunk(Info)` allocation and rooted Apply frames.
The focused emitter check passes. Fresh native-versus-installed-JAR acceptance
is maintained in `tests/e2e/test_native_closed_let_pipeline.py`; it remains
unrun until the Root-controlled execution lease is available. No runtime or
upstream-suite pass is claimed here.
