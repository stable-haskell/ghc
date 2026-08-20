# ADR 0005 — Make standard JDK FFM the ordinary native-FFI substrate

- **Status:** baseline; pinned JDK verified by Goal 0000 and prototype verified by Goal 0001
- **Date:** 2026-08-20

## Decision

Support ordinary C ABI downcalls/upcalls, native memory, and layouts through the selected standard JDK Foreign Function & Memory API. Maintain explicit pure-bytecode and native platform profiles. JNI, `Unsafe`, or private JVM APIs require a separate ADR.

Private GHC RTS ABI, handwritten Cmm, `foreign import prim`, assembly, and `StgClosure *` access remain porting boundaries.
