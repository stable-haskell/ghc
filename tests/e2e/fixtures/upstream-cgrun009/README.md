# Pinned upstream cgrun009

This fixture retains cgrun009 from GHC revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`: the original source, stdout, and
GHC license. The testsuite declaration and `all.T` are pinned by hash in
`evidence.json`. The official action is
`test('cgrun009', normal, compile_and_run, [''])`; the maintained JVM adapter
supplies `-O0`. The normal-only selector expects one normal result and one
skipped `g1` case.

The source applies a predicate lambda in `takeWhile` to a local list and
prints the prefix length (`5\n`). Its qualified O0 JSTG capture is retained
in `Main.jstg.json`; `frontend-inputs.json` and `frontend-result.json` bind the
exact source, frontend, profile, argv, and output digest. The capture records a
20-binding singleton let chain under `Main.main_sat`, including a local
reentrant arity-1 predicate closure. This is a small next upstream source
shape with a local list and lambda; the capture is frontend evidence only. The maintained official selector records a fresh
attempt when run. At fixture preparation no official installed attempt had
run; that initial state is recorded separately in `evidence.json`.

The maintained official normal-way selector was then run once after its
work-root was prepared. The first controller invocation was a setup refusal
because its requested work-root did not exist; it selected no tests and has no
case counts. The second invocation reached the official harness: normal
`cgrun009` failed during compilation and the additional `g1` way was skipped.
The summary records 0 expected passes, 1 unexpected failure, and no framework
failures or warnings. JUnit records `cgrun009(normal)` with `exit code non-0`.
The compiler diagnostic says `let is outside the producer scope`; this is
classified as an official compile failure. Runtime did not start, no JAR was
published, and no golden comparison or compatibility pass is claimed.
