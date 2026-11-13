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

## Amendment (2026-11-13): D2a SP_NO_PIN_OR_SHRINK Speculative Unpinned Fast Path

Wave 11 JFR profiling on `aarch64-darwin-3`
(`bytearray-compare-copy:{copy,eq}`) showed `ByteArray.writeInt8` +
`ByteArray.readInt8` consuming **31.4% of total runtime** solely due to
`synchronized (pin)` acquisition on every scalar access.

### Why D2 required `synchronized (pin)` on plain paths

- **B2:** concurrent `pin()` copies `words[] -> nativeView` while an
  unlocked plain `writeInt*` lands in the now-dead `words[]` (lost write).
- **B3:** `BA-L7` `shrinkMutableByteArray#` zeroes the dropped tail while a
  racing writer scribbles it back (tail-conservation break, visible after an
  in-capacity regrow).
- **B4:** narrow 8/16-bit CAS runs a 32-bit cover read-modify-write on the
  padded envelope while a plain `writeInt8`/`writeInt16` touches the same
  cover word.

### Why the amendment is sound

1. Before the **first** `pin()` on an initially-unpinned non-frozen array
   (`!frozen && !pin.pinned`), before `shrink(int)` / `resize(int)`, and
   before the first heap narrow-cover step (`caxInt8` / `caxInt16` with
   `!frozen && !pin.pinned`), `ByteArray` calls
   `RtsSwitchPoints.invalidateNoPinOrShrink()` and then drains the
   `ByteArray` epoch (`awaitFastQuiescence`) **before** entering
   `synchronized (pin)` and mutating state.
2. The epoch is the retirement mechanism. Every fast op enters a striped
   slot (volatile RMW) and only then re-checks the guard; a lifecycle op
   writes the guard false and then spins until every slot is zero. An op
   whose re-check read true entered before the guard died, so the scan
   observes its slot and the mutation waits for its exit — a preempted
   writer is resumed and drained through the same wait, never past it.
   Late entrants read the dead guard and take D2. (A bare
   `SwitchPoint.invalidateAll` does NOT retire in-flight straight-line
   stores — exhibited by the B3 stress during development — so the
   safepoint is defense-in-depth for MH-gated code, not the barrier; the
   epoch wait is. Enter/exit are volatile RMWs and a zero scan
   happens-after every drained store, so drained stores happen-before the
   mutation.)
3. Once invalidated, all subsequent accesses take D2's exact `synchronized
   (pin)` path (zero B2/B3 window). Fast paths never throw, so
   frozen/bounds/lifted precedence stays exactly D2's: any doubt (dead
   guard on entry or re-check, pinned allocation, possible lifted owner,
   frozen destination, range doubt) falls through to the D2 body.
4. Arrays allocated ALREADY pinned (`newPinned` / `newAlignedPinned`,
   `pin.pinned == true` from construction) NEVER take the fast path while
   pinned (the `!pin.pinned` check rejects them immediately). After a later
   `unpin()`-to-heap flip they may take it on the freshly migrated, stable
   heap state (`unpin()` flips no guard because no other array's
   representation changes).
5. Frozen arrays still refuse writes on both paths (`mutate()` first on the
   D2 body; the fast probe treats any frozen doubt as "take D2").
6. **B4 closure (INV-RTS-004 / BA-L1..BA-L8 / NarrowByteArrayCasCheck):**
   plain 8/16-bit fast writes are single-width segment stores (never
   `words[]` read-modify-write), so disjoint lanes stay clean; the first
   heap narrow-cover CX invalidates and drains first, and a straggler past
   the transition merely fails the cover CX and retries (atomic RMW, never
   a lost update). The ten D4 word/32/64 SC atomic methods keep their exact
   volatile `VH_I32_ATOMIC` / `VH_I64_ATOMIC` / `synchronized (pin)`
   contract, so SC total order (BA-L1..BA-L8) is untouched. `resize(int)`
   is hooked like `shrink(int)` because its in-place path carries the same
   zeroing/length mutation.

### Fallback

Any guard doubt, pinned allocation, possible lifted owner, frozen
destination, or range doubt falls through to the exact D2 `synchronized
(pin)` body. After the first invalidation the guard is permanently false
(idempotent; reset only under `RtsSwitchPoints.resetForTests` for isolated
unit tests), so steady-state post-pin/shrink behavior is bit-for-bit D2.

## Amendment (W16-3): D2b zero-fence single-capability path, pinned-at-birth isolation, loop-coalesced epoch

D2a cut scalar lock overhead to two striped `EPOCH` atomic RMWs per access,
but every scalar byte op on an unpinned array still pays them, and a single
`ByteString.createAndTrim` buffer trim permanently kills
`SP_NO_PIN_OR_SHRINK` JVM-wide. D2b adds three sound extensions; D2/D2a
semantics are otherwise unchanged (frozen/bounds/lifted precedence, the ten
D4 SC atomics, exact-width lanes, the D2 locked fallback).

### D2b-1. `SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK` zero-fence direct path

With exact-width `MemorySegment` `VarHandle` lanes (`JAVA_BYTE` /
`SHORT_UNALIGNED` / `INT_UNALIGNED` / `LONG_UNALIGNED`, zero sub-word RMWs),
scalar and bulk plain reads/writes on a monitor-virgin unpinned heap
`ByteArray` (`lengthOwner.pin == null`) take **zero** striped `EPOCH` fences
while `RtsSwitchPoints.isSingleCapability() &&
RtsSwitchPoints.isNoPinOrShrink()` both hold: reads, `length()`, `setRange`,
`compare`, `copy`, and `elemIndex` run directly on the cached `heapSeg`;
writes additionally require `!frozen`.

Why safe: a single capability thread cannot concurrently execute
`pin()`/`shrink()`/`resize()` against its own straight-line byte op, and
`SP_SINGLE_CAPABILITY` invalidates at a global JVM safepoint *before* any
second capability or foreign callback thread starts. No second actor can
therefore pin/shrink the array mid-op while the speculation holds; a late
entrant (guard dead on re-check, or a concurrently installed `Pin` observed
before the transfer) falls through to the epoch or the exact D2 body, which
keep frozen/bounds/lifted precedence. With a null pin there is also no
native owner, hence no lifted cells to scan.

### D2b-2. Pinned-at-birth `shrink`/`resize` isolation

Arrays allocated already pinned (`newPinned` / `newAlignedPinned`,
`pinnedAtBirth == true` from construction, e.g. `ByteString.createAndTrim`)
never enter the unpinned `heapSeg` fast path (`Pin.pinned` is true from
birth, so every fast probe rejects them). Therefore `shrink(int)` and
`resize(int)` on a still-pinned pinned-at-birth array safely mutate length /
reallocate under `synchronized (ensurePin())` **without** invalidating
`SP_NO_PIN_OR_SHRINK` JVM-wide and without draining the epoch: no fast store
can reference their segments while they stay pinned. Shrinking an
*unpinned* array, pinning an initially-unpinned array, or shrinking after
`unpin()` (the array now serves the heap fast path) keeps the exact D2a
invalidate-and-drain protocol before mutating state.

### D2b-3. Loop/region-coalesced `EPOCH` bracketing under `-N > 1`

`ByteArray.enterFastEpoch()` returns an epoch slot (or `-1` when the guard
is already dead) and `ByteArray.exitFastEpoch(int)` releases it, using the
same enter/re-check protocol as every per-access fast op. Non-parking
basic-block / loop regions under `-N > 1` bracket one enter/exit pair
across many `ByteArray` accesses, amortizing the two fences while
`awaitFastQuiescence()` still drains every in-flight region before
`pin()`/`shrink()` mutates state (zero `B2`/`B3` window). Per-emitter
`Codegen` regions are out of scope for the family lowering (which stays
per-primop); the API serves hand-written regions and future region-aware
emission. The speculative fast path itself stays `SwitchPoint`-free by
deliberate layering: `Loader` never names `RtsSwitchPoints`, and only RTS
helpers gate on it internally.

### Allocation shape (2-object unpinned birth)

`new ByteArray(n)` now allocates **2** heap objects (`ByteArray` +
`long[] words`): the logical length is an inline `volatile int` on the
owning allocation, and the `Pin` installs lazily via `VarHandle`
compare-and-set on the owner's slot on first `ensurePin()`. `freeze()` /
`thaw()` aliases share the owner, so frozen views still observe subsequent
`shrink()` mutations (MM-8) and always synchronize on the exact same `Pin`
(MM-13, D2 monitor-HB). Pinned births install the `Pin` eagerly with
`pinnedAtBirth == true`.

### Fallback

Any guard doubt, pinned allocation, possible lifted owner, frozen
destination, or range doubt falls through to the exact D2 `synchronized`
body. After the first invalidation the guard is permanently false
(idempotent; reset only under `RtsSwitchPoints.resetForTests` for isolated
unit tests), so steady-state post-pin/shrink behavior is bit-for-bit D2.

## Alternatives considered

- `byte[]` atomic views: FACTUALLY UNSUPPORTED on the pinned JDK
  (probe-confirmed); retracted.
- Dual `byte[]`+`long[]` mirrors: reintroduces B2 split-copy; rejected.
- Atomics-only locking (plain paths unguarded): leaves migration
  attacks; rejected in favor of the monitor-HB strengthening.
