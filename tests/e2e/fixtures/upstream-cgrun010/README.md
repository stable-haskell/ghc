# Pinned upstream cgrun010

This fixture retains cgrun010 from GHC revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd` (same pinned tree as
upstream-cgrun009): the original source, stdout, and GHC license. The
testsuite declaration and `all.T` are pinned by hash in `evidence.json`.
The official declaration is `test('cgrun010', normal, compile_and_run,
[''])` (`all.T` line 14); the maintained JVM adapter supplies `-O0`. The
normal-only selector expects one normal pass.

The source binds a tuple pattern `(a, b) = (3 + 4, 5 + 6)` with `a, b ::
Int` and prints the first field (`7\n`). The source-sensitive twin
`cgrun010-twin.hs` renames the binders to `first`/`second` and selects
the SECOND field, printing `11\n`. The renamed binders plus changed
field selection defeat hardcoded results: a backend that replays the
upstream golden `7` instead of evaluating the tuple selector fails the
twin. The twin stdout is an authored Haskell-semantics expectation
(`5 + 6 = 11` on the second field), not an upstream golden.

The qualified O0 frontend capture is retained here as `Main.jstg.json`
(`frontend-inputs.json` binds the exact invocation). Its decisive fact:
GHC eliminates the source tuple pattern before JSTG export. The captured
document contains no `(,)` constructor and no `case` expression at all.
`Main.main_sat` is a closed updatable `caf` holding two `I#` INT-literal
lets (`4` then `3`, `ccs` current) under a saturated lifted-external
`(+)` tail applied to `$fNumInt` plus the two locals; `Main.main` prints
it via `$fShowInt` and `runMainIO` runs that. The native family this
fixture exercises is therefore closed literal-CAF construction plus
saturated external application, not tuple selection; the twin exercises
the same family with renamed binders and the second field. No official
attempt exists yet; that initial state is recorded separately in
`evidence.json`.
