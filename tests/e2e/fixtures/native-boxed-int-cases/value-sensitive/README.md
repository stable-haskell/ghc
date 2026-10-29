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

`ModuleIntConstructorLetLower.hs` emits the bounded physical allocation
fragment from that exact closure and the exact request constructor sequence.
It allocates a fresh `Con$W1`, applies the existing 16-byte logical charge
after successful construction, stores the local reference, and roots it in
`Fiber.r[0]` before the print application can reach a safe point. The focused
check does not claim full-method validation or executable integration; the
`cons[]` read admission and generic Apply-tail join remain shared compiler
work.
