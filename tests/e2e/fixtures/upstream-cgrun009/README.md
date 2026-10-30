# Pinned upstream cgrun009

This fixture retains cgrun009 from GHC revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`: the original source, stdout,
`all.T`, and GHC license. The official action is
`test('cgrun009', normal, compile_and_run, [''])`; the maintained JVM adapter
supplies `-O0`. The normal-only selector expects one normal result and one
skipped `g1` case.

The source applies a predicate lambda in `takeWhile` to a local list and
prints the prefix length (`5\n`). This is a small next upstream source shape
with a local list and lambda. The maintained official selector records a fresh
attempt when run. At fixture preparation no official attempt had run; that
historical state is recorded in `evidence.json` and does not assert the outcome
of a later selector invocation.
