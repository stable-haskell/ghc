# ADR 0005 — Make standard JDK FFM the ordinary native-FFI substrate

- **Status:** ACCEPTED WITH BOUNDS; pinned JDK verified by Goal 0000, prototype verified by Goal 0001 (2026-09-05)
- **Date:** 2026-08-20

## Decision

Support ordinary C ABI downcalls/upcalls, native memory, and layouts through the selected standard JDK Foreign Function & Memory API. Maintain explicit pure-bytecode and native platform profiles. JNI, `Unsafe`, or private JVM APIs require a separate ADR.

Private GHC RTS ABI, handwritten Cmm, `foreign import prim`, assembly, and `StgClosure *` access remain porting boundaries.

## Goal 0001 disposition — ACCEPTED WITH BOUNDS

The `ffi` joint is PASS-WITH-BOUND. The FFM matrix, including the
use-after-close and callback-after-close negatives, behaves as this ADR
assumes, and S-5's platform profile (unsafe retains / safe releases /
interruptible defers to call return) was measured rather than asserted.

FFI-007 now carries a control that INDUCES the miss-the-push race rather than
asserting it cannot occur, and `Chk.control` checks WHY an assertion lapsed --
until 2026-09-05 it recorded "fired" for any reason at all twenty sites, so a
mutation that never started the second fiber still read as a fired control.

BOUNDS INHERITED. The failure-rate bound is ~3/N on a finite run count, never
zero. `make forbidden` declares `java/lang/invoke`, `MethodHandles` and
`VarHandle` as UNRESOLVED NEEDLES: they are the FFM surface itself, and no
needle covers them without false-positiving legitimate code, so that axis is
NOT SCANNED. Interruptible cancellation is deferred to call return; an in-flight
call into arbitrary native code is not cancelled, and this ADR must not be read
as promising otherwise.
