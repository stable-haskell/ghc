# Pinned upstream cgrun008

This fixture retains cgrun008 from GHC revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`: its original source, stdout, and
GHC license are byte-for-byte copies. The testsuite declaration is bound by
the pinned `all.T` hash in `evidence.json`: `test('cgrun008', normal,
compile_and_run, [''])`. The maintained JVM adapter adds `-O0`. The selected
normal way has one expected case; the extra `g1` way is excluded from the
normal-only denominator.

The source is a local list comprehension over two copies of `[1..9]`, filters
the first element at least 4 and the second below 3, then prints the result
length (`12\n`). An independent native GHC run passed with that output and
empty stderr. It is recorded separately from the JVM result.

The official JVM normal-way attempt on installed implementation
`92b00f346db164319cef9c3b07bee730d3ec8454` failed before runtime with
`let is outside the producer scope`. The historical installed `--save-main-jstg` source-to-JAR attempt also failed
and left no capture files. A separate qualified O0 frontend capture is now
retained as `Main.jstg.json`, with exact input/result provenance in
`frontend-inputs.json` and `frontend-result.json`. It records genuine JSTG
bindings: 18 generated list-constructor bindings, a nested closed thunk, two
recursive reentrant closures, two list cases, two boolean cases, and calls to
`>=`, `<`, and `length`. These facts are also asserted against the captured
document. This does not change the installed compiler refusal or imply a JAR
pass. The native `-ddump-stg-final` output remains diagnostic STG, not JSTG.
No JVM execution or compatibility pass is claimed.
