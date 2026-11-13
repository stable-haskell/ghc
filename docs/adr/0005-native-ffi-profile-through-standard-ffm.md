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

## Amendment — static binary-verified `Linker.Option.critical(false)` leaf downcalls (W16-1)

- **Status:** ACCEPTED (2026-11-13, Wave 16 track W16-1)
- **Refines:** INV-FFI-001/002. The FFI-007/`ErrnoCaptureCheck` contract below
  is unchanged; this amendment adds one narrow, mechanically verified fast
  path beside it.

### Why arbitrary `critical(false)` was (and stays) unsound

`Linker.Option.critical(false)` drops the JVM safepoint transition around
the downcall and cannot combine with
`Linker.Option.captureCallState("errno")`. Granting it to an arbitrary user
`foreign import ccall unsafe` C function would therefore:

- deadlock or starve GC if the function blocks or loops unboundedly (no
  safepoint while inside `critical`);
- crash HotSpot if the function performs an upcall back into Java (`critical`
  targets must never re-enter);
- silently lose `errno`: without `CAPTURE_ERRNO` the post-call `errno` cell
  no longer carries the C function's own error code, breaking the FFI-007
  contract (`ErrnoCaptureCheck`: a failing call must publish the native code
  to `DeviceErrno`).

INV-FFI-001/002 keep their force for every unverified symbol: the default
`unsafe` downcall stays on the safepointing transition with full
`CAPTURE_ERRNO` publish/capture.

### The sound mechanical rule

`critical(false)` — with `CAPTURE_ERRNO` omitted and `checkPostCall` elided
on the unboxed fast paths — is granted **only** to resolved C symbols
mechanically proven by `StaticCLeafVerifier` to be bounded straight-line
leaves in the companion `.dylib`/`.so`/`.o` binary that actually backs the
loaded symbol:

- The symbol resolves to a defined local/global code range inside
  `__TEXT,__text` (Mach-O) or `.text` (ELF) with bounded size (`1 <=
  insnCount <= 128` instructions, `<= 512` bytes). Mach-O `nlist_64` carries
  no size, so the upper bound is derived from the next sorted symbol address
  in the same section, capped at the section end.
- Zero syscalls (`svc`, `brk`, `hlt` on ARM64; `syscall`, `sysenter`, `int`
  on x86_64).
- Zero direct or indirect calls/tail-calls (`bl`, `blr`, `br` except exact
  `ret` `0xd65f03c0` on ARM64; `call` and indirect `jmp` on x86_64): only
  `ret` and forward in-function short/near conditional/unconditional
  branches within `[symStart, symEnd)`.
- Zero backward branches (strictly forward branches inside
  `[symStart, symEnd)`: provably terminating in `<= 128` instructions).
- Zero relocations or PC-relative page loads overlapping `[symStart,
  symEnd)`: on ARM64 `adrp`/`adr` and literal-pool/GOT/TLV loads are rejected
  outright (pure register/immediate/pointer-arg memory leaf); on x86_64
  RIP-relative operands and `%fs:`/`%gs:` segment prefixes are rejected, plus
  any relocation overlapping the range. An in-range relocation subsumes the
  symbol-table rule for `___error`/`__error`/`__errno_location`/`errno` and
  thread-local storage: every such reference needs an in-range relocation or
  a GOT/TLS access, both rejected. Any doubt or unsupported opcode falls
  back cleanly (`false`) to standard `unsafe` + `CAPTURE_ERRNO`.

### Why the amendment is safe

The verified properties are exactly the ones `critical(false)` needs: the
instruction bound plus the no-backward-branch rule is a termination proof
(no safepoint starvation); the no-call rule excludes upcalls (no re-entry
crash); the no-syscall rule excludes blocking kernel transitions; and the
no-relocation/no-errno-reference rule proves `errno` is never read or
written, so omitting `CAPTURE_ERRNO` loses no information. Verification runs
at plan-build time against the file backing the resolved symbol (embedded
image bytes or the `ghcjvm.user.libs` path that won resolution, never the
system `defaultLookup`); a shadowed, truncated, or unsupported binary fails
closed to the legacy path. Every negative keeps full `CAPTURE_ERRNO`:
`ErrnoCaptureCheck` and FFI-007 stay green by construction.

### Verify & measure

Positive/negative Mach-O and ELF binary-verifier unit tests (proving
rejection of `errno`-touching, looping, calling, syscall, and TLS C
functions), `ErrnoCaptureCheck`, and FFI-007; measure on
`ffi-downcall-upcall:unsafe-downcall` (`51.8×`).
