# Value-sensitive boxed Int case

This fixture preserves the exact source and pinned `-O0` JSTG capture used to
inspect the local constructor allocation in `Main.consume`. The closure body
contains one singleton non-recursive binding, `consume_sat = I# x`, where `x`
is an unboxed `Int#` formal. Its tail applies `print` to the dictionary and the
fresh boxed local value. The source constructor table declares `I#` with tag 1
and field layout `[int]`.

`Main.jstg.json` is captured with the pinned GHC-JVM frontend. `capture.json`
binds the source, frontend, sandbox profile, constructor layout, and observed
local binding. The capture did not execute the producer, backend, or generated
program.
