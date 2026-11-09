<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0022: ByteArray word/32/64 atomic storage and ordering

- **Status:** Proposed (2026-10-13, operator-directed via Root decision
  repair `31e20fb2`; formal acceptance owed before integration)
- **Date:** 2026-10-13
- **Goal:** Goal 0024 (ten-row atomic slice; launch dependency)
- **Refines:** ADR 0013 §3 (memory-order rows — one new row, no existing
  row touched); `docs/architecture/GOAL-0011-MEMORDER.md` (new rows);
  ADR 0019 §5 (pass-vs-mutator role retained; backing/owner stay
  storage leaves)
- **Repairs:** ByteArray13 atomics prep `3f10d1c4` inference + JMM review
  B2/B3/B4 BLOCKED verdicts, per Root capability repair `31e20fb2`
  (pinned-JDK correction + FFM verification; evidence retained at
  `/tmp/root-atomic-word-capability/` with BINDING.json)

## Context

Thirteen ByteArray atomics need sequentially-consistent shared
atomics on both heap and pinned representations. The prep inferred
`byte[]` int/long atomic views work; the JMM review blocked on
split storage (B2), lifecycle races (B3), and byte/short CAS (B4).
Root's pinned-JDK repair establishes as FACT (Temurin 25.0.3 public
`MethodHandles` docs + retained tiny probe): `byte[]` heap int/long
stronger modes are UNSUPPORTED (volatile/CX support=false, CX throws
UOE; heap ByteBuffer CX throws ISE), while FFM aligned `long[]` heap
AND direct int/long modes PASS (int CX at offsets 0/4, long volatile
R/W + CX/add/and/or/xor). Native full-SC remains the pinned-source
contract (no repeated native research).

## Decision

D1. Canonical heap storage is an aligned `long[]`: checked
`ceil(byteCapacity/8)` elements, exact byte capacity + shared Length,
automatic all-thread MemorySegment sliced to capacity; padding stays
inaccessible. Plain byte/unaligned LE accesses use the segment.
Ordinary JVM allocation (INV-HEAP-001 compliant). Both reps use
aligned `JAVA_INT`/`JAVA_LONG` LE handles. Direct base8: check
`alignmentOffset(0,8)`; if needed, ≤7-byte padding then an aligned
slice of EXACT capacity; checked arithmetic + physical caps;
owner/span unchanged.

D2. Pin-monitor JMM row (INV-RTS-004): Pin encloses the frozen
guard, logical bounds, representation selection, and one VarHandle
op. Plain guest R/W, set, freezeCopy, length/pin observations, and
copies are guarded too (atomics-only locking leaves migration
attacks). Distinct-array copies and comparisons acquire both Pins in canonical
`System.identityHashCode` order (with a shared tie-breaker monitor on hash
collision) for direct zero-staging transfer; same-Pin copies preserve
memmove. Explicit monitor-HB strengthening of plain paths is
recorded. Row: any-cap → any-cap aligned guest word/32/64 atomics
incl. overlap; volatile aligned FFM + Pin; SC total order / full
barrier, atomic witness + RMW; litmus BA-L1/2/3/5/6/7/8/S2/S3.

D3. `payload()` snapshot semantics AUTHORIZED: it returns a `byte[]`
whose contents agree with logical bytes at call time (taken under
Pin); writes through it are unsupported and undocumented. Verified:
all 6 in-repo callers are read-side tests/fixtures
(`ContentsCheck.java:68/80/85/161/288`,
`ByteContentsEmitRun.java:148`); no production RTS caller; RTS
surface is runtime-private. No compatibility shim.

D4. Exact ten-entry seam (descriptors frozen): `ByteArray` takes int
BYTE offsets — `atomicReadWord(int):long`,
`atomicWriteWord(int,long):void`, `casWord(int,long,long):long`,
`casInt32(int,int,int):int`, `casInt64(int,long,long):long`,
`fetchAdd/Sub/And/Or/XorWord(int,long):long`
(getVolatile/setVolatile/compareAndExchange/getAndAdd/getAndBitwise*;
Sub=getAndAdd(-operand) mod 2^64 incl MIN_VALUE; CAS returns the
witness, never a later get; no retries). `ByteArrayOps` mirrors with
Object/long lanes (`read(Object,long):long`,
`write(Object,long,long):void`, `CAS(Object,long,long,long):long`,
`fetch(Object,long,long):long`; int32 low-32 in / sign-extended
witness out). Existing negative/multiply-overflow IOBE, int-size
ArithmeticException, and logical-end IOBE preserved.

D5. Held limits (not blockers): `casInt8Array#`,
`casInt16Array#`, `fetchNandIntArray#` stay refused BOTH reps
(Nand later needs `new=~(old&operand)`, old return, one successful
volatile CX, bounded retries with RTS-visible continuation).
Native-pointer concurrent interop (plain NativeSegment/Addr
get/set incl. unaligned, bypassing Pin) is UNQUALIFIED, explicitly
not language UB; sequential/externally-synchronized sharing is
checkable; detached-Addr safety/address tests preserved.

## Consequences

- Single-copy canonical state per representation kills the B2
  split-copy attacks (A2.1–A2.5); Pin-serialized lifecycle + locked
  bounds kill B3 (A3.1–A3.3; BA-L7 accounts chronological lifecycle
  across destructive zeroing — never weaken the conservation
  requirement).
- Preserved: Pin, aliases, canonical direct buffer/nativeOwner,
  materialization/copyback/drop/replacement, detached old-Addr
  behavior (pinneds materialize under Pin; no live-pinned heap
  redirection; no native view at heap capacity — ContentsCheck
  shrink→pin→grow replacement stands).
- Verification owed: BA-L1/2/3/5/6/8 + chronological BA-L7 with
  retained plants/fixed seed/N≥1000; existing ContentsCheck+MemCheck;
  one Haskell fixture over all ten at -O0/-O1 heap/pinned with
  independent native captures + mid-run materialization + joined
  aliases; `rts-test` + `compiler-test` + bytearray conformance.

## Alternatives considered

- `byte[]` atomic views: FACTUALLY UNSUPPORTED on the pinned JDK
  (probe-confirmed); retracted.
- Dual `byte[]`+`long[]` mirrors: reintroduces B2 split-copy; rejected.
- Atomics-only locking (plain paths unguarded): leaves migration
  attacks; rejected in favor of the monitor-HB strengthening.
