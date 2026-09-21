# Adversarial review 05 — RTS memory substrate / Goal 0011

Read-only review. Repo `/Users/angerman/Projects/zw3rk/jvm-ghc`, tip `4b33af2d`,
active goal `0011` (`state/goal-state.json`). All execution evidence produced in
`/private/tmp/.../scratchpad/review/` against the repo's own sources compiled to a
scratch output dir; the repository was not modified.

## (a) Summary and maturity verdict

1. FACT: the whole of Goal 0011 is one commit, `258c8bd6`, 740 insertions, 12 files.
2. FACT: it adds six RTS classes plus one Java harness. `git show --stat 258c8bd6` touches **no file under `jvm/compiler/`**.
3. FACT: `grep -c "ByteArray#\|MutVar#\|StablePtr#\|StableName#\|Array#\|Addr#" jvm/compiler/src/ghcjvm/compiler/{Primops,Codegen}.java` → `0` and `0`.
4. FACT: outside `MemCheck.java`, no `.java` file in the repo names `ByteArray`, `HsArray`, `NativeSegment`, `StableTable` or `MutVar`. They are unreachable from generated code.
5. INFERENCE: no Haskell program can allocate, read or write a byte array, array, MutVar or address on this target. Goal 0011 is a standalone Java model of the intended API, not an implementation of it.
6. FACT: `oracle/0011/AC-STATUS.md` marks AC1–AC8 **PASS**. AC2 ("unaligned"), AC4 ("aliases observe storage migration"), AC5 ("misalignment ... fail safely") and AC3 ("JMM stress/litmus") have no implementing code or no test at all (MM-2).
7. FACT (verified by execution): `StableTable.mkName` keys a `ConcurrentHashMap` by `Object.equals`, so `mkName(i2).referent != i2` for equal-but-distinct referents — same-object equality (AC7) is broken by the table itself.
8. FACT (verified): `ByteArray.migrateFromPin()` has no frozen guard and overwrites a frozen array's payload; `ByteArray.pin()` copies rather than aliases, so a "pinned" address and the heap payload diverge silently.
9. FACT (verified): `NativeSegment` uses `Arena.ofConfined()`; any access or `close()` from another Java thread — including the `BoundThread` carrier this RTS already creates — throws `WrongThreadException`.
10. FACT: the two `completion-gate` evidence dirs are untracked, their 2026-09-20 logs are **name-swapped** (`make-ready-fail-ffi-spike.log` ends `GATE_DONE exit=0`; `make-ready.log` ends `GATE_DONE exit=2`, failing `d9c-attribution-probe-check` — an unrelated Goal 0020 provenance check, not a 0011 test).

**Maturity verdict: PROTOTYPE / SCAFFOLD.** The code that exists is small, clean and
FFM-only (no `Unsafe`, no JNI — INV-FFI-001 honoured). But it implements the surface of
`MutVar#` and three byte-array element widths out of the array/byte-array/`Addr#`
primop family listed in MM-11, it is
wired to nothing, and its acceptance record claims eight criteria met that the
artifacts do not support. **Goal 0011 must not be signed off.** Recommend AC1–AC8 be
reverted to PARTIAL/MISSING and the goal restarted at implementation sequence step 1.

## (b) Deliverable / acceptance-criteria status

### Deliverables

| # | Deliverable | Status | Evidence |
|---|---|---|---|
| D1 | Primitive/object array and mutable-cell runtime | **PARTIAL** | `HsArray.java` (Object[] only; no Int#/Word#/Double#/Char# arrays, no SmallArray, no offset/length clone/copy), `MutVar.java` (read/write/cas only) |
| D2 | Byte-array wrapper with length/capacity/freeze/pin/native state | **PARTIAL** | `ByteArray.java` — fields present; only Int8/Int32/Int64 accessors; pin is a copy (MM-5) |
| D3 | VarHandle access/atomic layer + JMM litmus suite | **MISSING** | No `Atomics.java` exists though `GOAL-0011-INTERFACE-MAP.md:29` lists it. Only `MutVar`'s 3 VarHandle ops. `MemCheck.atomics()` is single-threaded. `LitmusCheck.java` is Goal 0006/ADR 0013 and covers no 0011 op |
| D4 | Pinned/native segment allocator + address conversion API | **PARTIAL** | `NativeSegment.java` (confined-arena-only, MM-6); no conversion from a pinned `ByteArray` to an `Addr` at all |
| D5 | Pure-profile abstract address + diagnostics | **PARTIAL** | `Addr.pure()` / fail-closed `require()`; no arithmetic (`plusAddr#`, `minusAddr#`, `eqAddr#`, `addr2Int#`), no diagnostics |
| D6 | Stable pointer/name tables with root/admin classification | **PARTIAL** | `StableTable.java`; `WaitEdge` built and dropped, never registered (MM-9); name table broken (MM-3) |
| D7 | ABI/endian/alignment/aliasing/lifetime differential + negative corpus | **MISSING** | No differential corpus. `tests/goal0011/test_mem.py` runs one Java `main` and asserts ≥100 `ok ` lines. No compiled-Haskell case, no native-GHC comparison |
| D8 | Machine-readable memory-order/lifetime inventory | **PARTIAL** | `docs/architecture/GOAL-0011-MEMORDER.md` — 7 rows of Markdown, not machine-readable, and rows for ops that do not exist in a wired form |

### Acceptance criteria — claimed vs. observed

| AC | AC-STATUS verdict | Review verdict | Why |
|---|---|---|---|
| 1 identity / freeze / shrink, never mutate Java `.length` | PASS | **PARTIAL** | `.length` invariant genuinely holds and is tested. But `freeze()` allocates a *new* object and snapshots `logical`, diverging from `unsafeFreezeByteArray#` aliasing (MM-8); `unsafeThaw` absent; `cloneMutableArray#`'s (offset,n) absent |
| 2 aligned/unaligned/endian + bounds pos/neg | PASS | **MISSING** | `grep -rni align jvm/` returns exactly one hit, a Javadoc "aligned with" in `NioWait.java:177`. There is no alignment concept, no unaligned variant, no `byteArrayViewVarHandle`. Endian coverage is 3 asserts (MM-7) |
| 3 atomics functional + JMM stress/litmus | PASS | **MISSING** | The only atomic is `MutVar.cas`. `MemCheck.atomics()` runs a 50-iteration CAS loop on one thread — no concurrency, so nothing about the JMM is tested |
| 4 pinned/native addresses valid for owner scope; aliases observe migration consistently | PASS | **FAIL** | Verified: `pin()` copies; host writes are invisible through the pinned view; a second `pin()` orphans the first (MM-5). No test in the corpus calls `pin()` or `migrateFromPin()` |
| 5 use-after-close / wrong-profile / misalignment / overflow fail safely | PASS | **PARTIAL** | use-after-close and wrong-profile are implemented and tested. **Misalignment and overflow are not implemented or tested** (MM-2, MM-12) |
| 6 StablePtr strong roots; stale reject | PASS | **PARTIAL** | Strong Java field + stale reject: yes. "Registered root": the `WaitEdge` is constructed and never registered with anything (MM-9) |
| 7 StableName same-object equality | PASS | **FAIL** | Verified: `mkName(new Integer(1000))` and `mkName(new Integer(1000))` return the *same* name; the second call's referent is not the object passed (MM-3) |
| 8 every mutable op documented VarHandle mode + test ID | PASS | **PARTIAL** | The table covers 7 rows. `HsArray.read/write` is documented as "plain (single-cap harness)" with no litmus; `ByteArray` writes, `pin`/`migrateFromPin`/`unpin`, `StableTable.free` and `NativeSegment.close` have no row |
| 9 no unresolved CRITICAL/HIGH | PENDING | **FAIL** | This review opens 2 CRITICAL and 5 HIGH |

## (c) Findings

| ID | Sev | Location | Claim | Confidence |
|---|---|---|---|---|
| MM-1 | CRITICAL | `jvm/compiler/src/ghcjvm/compiler/Primops.java` (absence) | No GHC memory primop is admitted or emitted; all six Goal 0011 classes are unreferenced outside the test harness | CONFIRMED-BY-READING |
| MM-2 | CRITICAL | `oracle/0011/AC-STATUS.md:20-27` | AC2/AC3/AC4/AC5/AC7 marked PASS against artifacts that do not contain the behaviour | VERIFIED-BY-EXECUTION |
| MM-3 | HIGH | `StableTable.java:80` | StableName table is keyed by `Object.equals`, collapsing distinct referents and returning a name for the wrong object | VERIFIED-BY-EXECUTION |
| MM-4 | HIGH | `ByteArray.java:113-124` | `migrateFromPin()` (and `unpin()`) omit the frozen guard; a frozen ByteArray's bytes can be overwritten | VERIFIED-BY-EXECUTION |
| MM-5 | HIGH | `ByteArray.java:103-111` | `pin()` copies instead of aliasing; pinned view and heap payload diverge; second `pin()` silently orphans the first view | VERIFIED-BY-EXECUTION |
| MM-6 | HIGH | `NativeSegment.java:12-17` | `Arena.ofConfined()` makes every segment unusable from any thread but its creator, including `BoundThread` carriers; `closed` is a racy non-volatile flag | VERIFIED-BY-EXECUTION |
| MM-7 | HIGH | `ByteArray.java:60-77`, `profiles/initial-profile.json` | No byte order is pinned anywhere; the caller supplies it, Java's default is BIG_ENDIAN, the machine model is little-endian | VERIFIED-BY-EXECUTION |
| MM-8 | MEDIUM | `ByteArray.java:90-92`, `HsArray.java:63-65` | `freeze()` returns a new object with a snapshotted length; GHC's `unsafeFreeze*` aliases the same closure, so a later `shrinkMutableByteArray#` is observable through the frozen alias | VERIFIED-BY-EXECUTION + INFERENCE |
| MM-9 | MEDIUM | `StableTable.java:52-66`, `:80` | The `WaitEdge` is built and discarded; nothing registers roots. `names` is a strong map → unbounded leak of every named referent | CONFIRMED-BY-READING |
| MM-10 | MEDIUM | (absence) | No array atomics exist; `byteArrayViewVarHandle` volatile/CAS at a misaligned offset throws `UnsupportedOperationException`, an obligation with no design | VERIFIED-BY-EXECUTION |
| MM-11 | MEDIUM | `ByteArray.java`, `HsArray.java` | Large op set missing: copy/set/compare/resize, every typed accessor beyond Int8/32/64, thaw, SmallArray, `atomicModifyMutVar2#`, all `Addr#` arithmetic | CONFIRMED-BY-READING |
| MM-12 | LOW | `ByteArray.java:132` | `i + width` overflows int; the RTS bounds check is bypassed and `ByteBuffer` throws instead. Out-of-bounds surfaces as a raw `java.lang.IndexOutOfBoundsException` with no documented Haskell-visible outcome | VERIFIED-BY-EXECUTION |
| MM-13 | LOW | `ByteArray.java:90-92` | `freeze()` copies `pinned`/`nativeView`, so two ByteArrays share one direct buffer; `unpin()` on either detaches only itself | CONFIRMED-BY-READING |
| MM-14 | LOW | `MemCheck.java:15`, `docs/testing/GOAL-0011-FREEZE.md` §2 | The frozen "Case seed `0x00110011`" is used only as a literal pure-Addr token; no randomised corpus exists, so the seed pin is decorative | CONFIRMED-BY-READING |
| MM-15 | LOW | `oracle/0011/evidence/2026-09-20-completion-gate/` | The two logs' names are swapped relative to their outcomes; the dir is untracked; the 2026-09-21 log lacks the `INDEX=/START=/CMD=` provenance header the others carry | CONFIRMED-BY-READING |

---

### MM-1 — CRITICAL — Goal 0011 has no compiler integration; every class is dead code

`jvm/compiler/src/ghcjvm/compiler/Primops.java` (18 106 bytes) defines the primop
table. Its entries are arithmetic and comparison only:

```java
    binary("plusWord#", CodeBuilder::ladd);
    binary("minusWord#", CodeBuilder::lsub);
    binary("timesWord#", CodeBuilder::lmul);
    binary("quotWord#", cb -> cb.invokestatic(CD_Long, "divideUnsigned", JJ_J));
    binary("remWord#", cb -> cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J));
```

FACT: `grep -c "ByteArray#\|MutVar#\|StablePtr#\|StableName#\|Array#\|Addr#"` over
`Primops.java` and `Codegen.java` returns `0` in both. The only `Addr#` mention on the
compiler side is a refusal:

```java
      return new Verdict(s.binder().id(), "top-level string literal (Addr#) is not supported", Set.of());
```
(`Admission.java:117`)

FACT: `git show --stat 258c8bd6` (the sole Goal 0011 implementation commit) lists
`MANIFEST.json`, `Makefile`, `SHA256SUMS`, six `jvm/rts/src/` files, `WaitEdge.java`,
`MemCheck.java`, `tests/goal0011/test_mem.py`. No compiler file.

FACT: a repo-wide grep for `ByteArray`, `HsArray`, `NativeSegment`, `StableTable`,
`MutVar` outside `MemCheck.java` returns only their own definitions and the Markdown
docs.

**Failure scenario.** A Haskell program using `Data.Array` / `Data.ByteString` /
`IORef` cannot be compiled or run. Any downstream goal (0012 reachability of
MutableArray/Weak, 0013 `base` bootstrap) that assumes a working memory substrate is
blocked on work not done. Because AC-STATUS records AC1–AC8 PASS, the roadmap would
advance on a substrate that executes nothing.

**Fix.** Restart at the goal's own implementation sequence step 1: generate the primop
inventory from the pinned GHC, then admit and codegen entries that call into these
classes. Until then AC1–AC8 must not read PASS.

**Regression tests.** (−) a Haskell case that allocates a `MutableByteArray#`, writes
and reads back, compiled through the real pipeline and diffed against native GHC —
currently fails to compile. (+) the existing arithmetic e2e cases must keep passing.

---

### MM-2 — CRITICAL — AC-STATUS records PASS for criteria with no implementing code

`oracle/0011/AC-STATUS.md`:

```
| 2 | Aligned/unaligned/endian + bounds pos/neg | **PASS** | MemCheck endian/bounds cases in same artifact |
| 3 | Atomics functional + JMM modes | **PASS** | MutVar VarHandle CAS; MemOrder table; MemCheck atomic cases |
| 4 | Pinned/native addresses valid for owner scope | **PASS** | NativeSegment + Addr native profile cases |
| 5 | Use-after-close / wrong-profile / misalign fail closed | **PASS** | MemCheck negative cases |
```

Observed against those exact artifacts:

- **AC2 "unaligned"/"aligned":** `grep -rni "align" jvm/` yields one hit, a Javadoc
  phrase `"(aligned with {@link TimerService#cancel})"` in `NioWait.java:177`.
  There is no alignment concept in the runtime. The "endian" evidence is four asserts
  (`be-i32`, `le-i32`, `be-i64`, `bounds-i32`) in `MemCheck.endianBounds()`.
- **AC3 "JMM modes":** the entire atomic corpus is
  ```java
      MutVar m = new MutVar(0);
      boolean ok = true;
      for (int t = 0; t < 50; t++) {
        Object cur = m.read();
        ok &= m.cas(cur, (Integer) cur + 1);
      }
  ```
  (`MemCheck.java:111-118`) — one thread. Nothing here can observe a memory-ordering
  bug; the loop would pass identically with `read`/`write` as plain field accesses.
- **AC4 "aliases observe storage migration consistently":** `MemCheck` never calls
  `pin()`, `migrateFromPin()` or `unpin()` (verified by grep). See MM-5 for what those
  methods actually do.
- **AC5 "misalign":** no misalignment case exists to pass or fail.

This is an INV-TEST-002/INV-TEST-003 problem: the verdicts are not distinguishable
from "source present", which the goal file explicitly forbids
("A criterion is not satisfied by source presence or an agent assertion").

**Fix.** Re-grade AC2→MISSING, AC3→MISSING, AC4→FAIL, AC5→PARTIAL, AC7→FAIL in a
separately committed correction, with the failing evidence retained.

---

### MM-3 — HIGH — StableName table keys on `.equals`, not identity

`jvm/rts/src/ghcjvm/rts/StableTable.java:80-82`:

```java
  public StableName mkName(Object referent) {
    return names.computeIfAbsent(referent, r -> new StableName(next.getAndIncrement(), r));
  }
```

with `private final ConcurrentHashMap<Object, StableName> names = ...` (line 49).
`ConcurrentHashMap` keys by `hashCode`/`equals`. The nested `StableName` correctly uses
identity in its own `equals`/`hashCode` — but the *table* does not, so the two
disagree.

Observed (`Repro.java`, run under Temurin 25.0.3):

```
R1 distinct objects? true equal? true
R1 mkName(i1)==mkName(i2) ? true  ids 1/1  n1.equals(n2)=true  referent-identity=false
R1b String collapse: true
```

`referent-identity=false` means `mkName(i2).referent != i2`: the table handed back a
name whose referent is a *different* object than the one asked about.

**Failure scenario.** GHC's `makeStableName#` is defined on the heap object. Two
distinct `Integer`/`String`/boxed values that compare equal — and `MemCheck.mutVars()`
already stores `java.lang.Integer` values inside `MutVar` — receive one name, so
`eqStableName#` reports `True` for different objects. The inverse is worse: a mutable
runtime object used as a key (a `Thunk` whose `value` field changes under update)
whose `hashCode` is derived from mutable state becomes unreachable in the map, so
`makeStableName#` on the same object twice can return two names. Either direction
breaks the memo-table use that is `StableName`'s reason to exist.

MemCheck cannot see this because every referent it names is `new Object()`, whose
`equals` *is* identity:
```java
    StableTable.StableName a = t.mkName(o);
    StableTable.StableName b = t.mkName(o);
    StableTable.StableName c = t.mkName(new Object());
```

**Fix.** Key the table on an identity wrapper, or use a
`Collections.newSetFromMap(new IdentityHashMap<>())`-style structure behind a lock, or
(preferred, and needed for Goal 0012 anyway) an identity-keyed weak table. Do not use
`ConcurrentHashMap<Object,…>` with runtime closures as keys under any circumstances.

**Regression tests.** (−) `sname-equal-not-identical`: `mkName(new Integer(1000))` and
`mkName(new Integer(1000))` must produce different ids, and each returned name's
`referent` must be `==` the argument. (+) `sname-same-object`: the existing
`sname-same` case must keep passing. (+) `sname-mutable-key`: name an object, mutate a
field it hashes on, name it again, assert the same name.

---

### MM-4 — HIGH — a frozen ByteArray can be mutated through `migrateFromPin()`

`jvm/rts/src/ghcjvm/rts/ByteArray.java:113-124`:

```java
  public void migrateFromPin() {
    if (!pinned || nativeView == null) {
      throw new IllegalStateException("not pinned");
    }
    nativeView.rewind();
    nativeView.get(payload, 0, Math.min(logical, nativeView.remaining()));
  }

  public void unpin() {
    pinned = false;
    nativeView = null;
  }
```

Every other mutator calls `mutate()` first; these two do not. `freeze()` propagates
both `pinned` and `nativeView` to the frozen view (line 91), so the frozen alias owns a
working `migrateFromPin()` into the shared `payload`.

Observed:

```
R2 frozen reads 17 frozen? true
R2 direct write on frozen rejected: frozen
R2 after frozen.migrateFromPin(): frozen.readInt8(0)=119  original b.readInt8(0)=119  (was 0x11=17)
```

**Failure scenario.** A `ByteArray#` that Haskell has frozen — and that the compiler
and any future optimiser may treat as immutable, CSE'd, hoisted out of a loop, or
shared as a literal — has its contents changed under it. Once native code writes
through the address and a migration runs, an immutable value silently changes. This is
the exact failure the freeze document's "Freeze | produces immutable view" pin exists
to prevent.

**Fix.** Call `mutate()` at the top of `migrateFromPin()`; decide explicitly whether
`unpin()` is legal on a frozen array and guard or document it. Better: make the pin
state immutable once frozen, so a frozen pinned array is read-only on both sides.

**Regression tests.** (−) `ba-frozen-migrate-rejected`: pin, freeze, write through the
direct buffer, call `migrateFromPin()` on the frozen view, assert
`IllegalStateException` and an unchanged payload. (+) `ba-mutable-migrate`: the same
sequence on the unfrozen array must migrate the byte.

---

### MM-5 — HIGH — `pin()` copies instead of aliasing; AC4's "aliases observe migration" is false

`jvm/rts/src/ghcjvm/rts/ByteArray.java:97-111`:

```java
  /**
   * Pin: expose a direct {@link ByteBuffer} copy for native address profiles.
   * Aliases observe the copied storage; further host writes do not migrate
   * automatically (explicit {@link #migrateFromPin()}).
   */
  public ByteBuffer pin() {
    mutate();
    ByteBuffer direct = ByteBuffer.allocateDirect(logical);
    direct.put(payload, 0, logical);
    direct.flip();
    nativeView = direct;
    pinned = true;
    return direct;
  }
```

Observed:

```
R2b host wrote 0x42; pinned view sees 0 (expect 66 if aliased)
R2c second pin returns a different buffer: true
```

Three distinct problems:

1. **It is not a pin.** After `pin()`, `writeWord8Array#` on the Haskell side updates
   `payload`; native code reading the address it was given sees the pre-pin snapshot.
   GHC's contract for `newPinnedByteArray#` + `byteArrayContents#` is that the two
   *are the same storage*. The Javadoc is honest about the design, but the design
   contradicts AC4 and the primop.
2. **Double pin orphans an address.** A second `pin()` overwrites `nativeView` and
   returns a different buffer. The first address is now a live pointer into memory
   nothing will migrate to or from. `withForeignPtr`-shaped code nests naturally, so
   this is reachable.
3. **No `Addr` can be made from it.** `Addr.nativeAddr` takes a `NativeSegment`
   (`Addr.java:28`), and `NativeSegment` wraps an FFM `MemorySegment`, not a
   `ByteBuffer`. There is no path from a pinned `ByteArray` to an `Addr#`, so
   `byteArrayContents#` cannot be implemented on the current types at all.
   Separately, `allocateDirect` is not an `Arena`, so the pinned buffer's lifetime is
   GC-determined — ADR 0005's "FFM `MemorySegment` / Arena" pin is not honoured on
   this path.

**Failure scenario.** `unsafeUseAsCString bs $ \p -> c_strlen p` — the canonical
`bytestring` call — hands C a stale copy. Every write the Haskell side made after
pinning is invisible; every write C makes is invisible to Haskell until an explicit
`migrateFromPin()` that no primop will ever emit. A fourth problem makes it worse:
`pin()` calls `mutate()`, so it **throws on a frozen array**, and `byteArrayContents#`
takes an *immutable* `ByteArray#` — the primary use case is rejected outright.

**Fix.** Allocate pinned byte arrays as FFM `MemorySegment`s from the start (a
`MemorySegment` backed by an on-heap `byte[]`, or a native-allocated one with all
accessors routed through it), so there is one storage and no migration. If the
one-way-migration design is kept, it needs an ADR, because it changes an observable
primop contract; and `pin()` must be legal on a frozen array.

**Regression tests.** (−) `ba-pin-alias`: pin, write via the host accessor, read the
same offset through the returned view, assert equal. (−) `ba-pin-frozen`: pin a frozen
array, assert success. (−) `ba-pin-twice`: assert the second pin returns the same view
or is refused. (+) `ba-unpinned-write`: unpinned read/write unchanged.

---

### MM-6 — HIGH — `Arena.ofConfined()` makes native segments unusable off the creating thread

`jvm/rts/src/ghcjvm/rts/NativeSegment.java:12-19`, `:49-61`:

```java
  private final Arena arena;
  private final MemorySegment segment;
  private boolean closed;

  public NativeSegment(long bytes) {
    this.arena = Arena.ofConfined();
    this.segment = arena.allocate(bytes);
  }
```
```java
  private void requireOpen() {
    if (closed) {
      throw new IllegalStateException("use-after-close");
    }
  }

  @Override
  public void close() {
    if (!closed) {
      closed = true;
      arena.close();
    }
  }
```

Observed:

```
R3 other-thread THREW java.lang.WrongThreadException
R3b close from other thread: THREW java.lang.WrongThreadException
```

**Failure scenario.** The RTS already runs code on threads other than the one that
allocates. `BoundThread.runBound` (`BoundThread.java:38-41`) starts a dedicated platform
thread named `ghcjvm-bound` and runs the action there; `TimerService` and `NioWait`
have their own ingress. A `Ptr` allocated on a capability thread and dereferenced
inside a bound `foreign import ccall` — the normal shape for `forkOS` + FFI — throws
`WrongThreadException`, which is neither a Haskell exception nor a documented
target-defined behaviour. A finalizer or an exception-path `close()` from a different
thread cannot free the arena at all, so the segment leaks and the close silently
fails from the caller's point of view only if the exception is swallowed.

Secondary: `closed` is a plain non-volatile field and `close()` is not atomic, so two
threads can both pass the `if (!closed)` test. `Arena.close()` would then throw from
the loser rather than being idempotent, and `requireOpen()` can read a stale `false`
indefinitely.

**Fix.** Use `Arena.ofShared()` (or an explicitly lifetime-managed arena) for any
segment reachable from Haskell, and record the choice in `GOAL-0011-MEMORDER.md` with
its cost. Make `closed` an `AtomicBoolean`, or drop the field and let
`MemorySegment.scope().isAlive()` be the single source of truth.

**Regression tests.** (−) `seg-cross-thread-read`: allocate on thread A, read on
thread B, assert success. (−) `seg-cross-thread-close`: close from B, assert success
and that A then sees use-after-close. (−) `seg-double-close-race`: two threads close
concurrently, assert exactly one frees and neither throws `WrongThreadException`.
(+) `seg-rw`, `seg-uaf` unchanged.

---

### MM-7 — HIGH — byte order is not pinned anywhere

`jvm/rts/src/ghcjvm/rts/ByteArray.java:60-69`:

```java
  public int readInt32(int i, ByteOrder order) {
    bounds(i, 4);
    return ByteBuffer.wrap(payload, i, 4).order(order).getInt();
  }

  public void writeInt32(int i, int v, ByteOrder order) {
    mutate();
    bounds(i, 4);
    ByteBuffer.wrap(payload, i, 4).order(order).putInt(v);
  }
```

Observed:

```
R6 ByteBuffer.wrap default order = BIG_ENDIAN ; host native = LITTLE_ENDIAN
```

FACT: `profiles/initial-profile.json` pins `"machine_model": "jvm64"`,
`"word_bits": 64`, `"platform_profile": "pure+ffm-darwin-aarch64"` — and **no byte
order**. FACT: `grep -rni endian` over `profiles/`, `schemas/` and
`docs/architecture/*.md` returns only the `GOAL-0011-MEMORDER.md` row
`"plain + explicit endian"` and the `MemCheck` case names.

**Failure scenario.** GHC's `indexWord8ArrayAsWord32#` and the whole
`Data.Byte*`/`Foreign.Storable` layer read and write in the platform's *native* order,
little-endian on the pinned aarch64/x86-64 profile. This API makes byte order a
per-call argument with no default, and the language's default (`ByteBuffer`'s
`BIG_ENDIAN`) is the wrong one. Every future call site must remember to pass
`LITTLE_ENDIAN`; the first one that forgets produces a `Word32` with reversed bytes
that no test catches, because `MemCheck` only ever round-trips through the *same*
order it wrote with — `be-i32` and `le-i32` both pass with a completely broken
implementation, since the write and the read agree by construction.

**Fix.** Pin the byte order in `profiles/initial-profile.json` (INV-COMP-003 requires
the 64-bit machine model to be named in any compatibility claim; byte order belongs
there). Give `ByteArray` native-order accessors with no `ByteOrder` parameter for the
primop path, and keep explicit-order accessors only where GHC has explicit-order
primops. Then replace the per-call `ByteBuffer.wrap` with a
`MethodHandles.byteArrayViewVarHandle(int[].class, ByteOrder.LITTLE_ENDIAN)` created
once as a static, which is also the only way to reach the atomic access modes AC3
needs.

**Regression tests.** (−) `le-i32-bytes`: write `0x01020304` in native order, assert
`payload[0] == 0x04` — a cross-order bug fails this where a round-trip does not.
(−) the same for i16/i64/Float/Double. (+) explicit big-endian accessors round-trip
and produce `payload[0] == 0x01`.

---

### MM-8 — MEDIUM — `freeze()` breaks `unsafeFreeze*` aliasing identity

`jvm/rts/src/ghcjvm/rts/ByteArray.java:90-92`:

```java
  public ByteArray freeze() {
    return new ByteArray(payload, logical, true, pinned, nativeView);
  }
```

Observed:

```
R7 frozen view observes later write: 90
R7b frozen length 8 after original shrink to 2
R8 frozen HsArray reads mutated-after-freeze
```

Payload aliasing is right (R7, R8 match `unsafeFreezeByteArray#`/`unsafeFreezeArray#`).
Two things are not:

- **Length is snapshotted.** INFERENCE from GHC semantics: `unsafeFreezeByteArray#`
  returns the identical closure (`unsafeCoerce#`), and `shrinkMutableByteArray#`
  rewrites that closure's size field in place, so in GHC `sizeofByteArray#` of the
  frozen alias reports the *shrunk* size. Here it reports the size at freeze time (8
  vs 2). The `shrink`-then-freeze order that real code uses (`unsafePackLenBytes`)
  happens to work; the reverse order diverges silently.
- **Object identity is lost.** The frozen array is a different Java object, so any
  future `sameByteArray#`/`reallyUnsafePtrEquality#` over the pair is wrong, and there
  is no `unsafeThaw` to invert it.

**Fix.** Represent mutability as a flag on one object rather than as two objects, so
freeze/thaw are state transitions and `logical` stays shared. If two objects are kept
for type-safety reasons, share a mutable length holder.

**Regression tests.** (−) `ba-freeze-then-shrink`: freeze, shrink the mutable side,
assert the frozen view's `length()` follows. (+) `ba-shrink-then-freeze`: existing
behaviour unchanged. (−) `ba-thaw-roundtrip` once `unsafeThaw` exists.

---

### MM-9 — MEDIUM — StablePtr roots are not registered; the name table leaks

`jvm/rts/src/ghcjvm/rts/StableTable.java:52-66`:

```java
  public StablePtr mkPtr(Object referent) {
    long id = next.getAndIncrement();
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.STABLE_PTR, // placeholder kind; Goal 0012 may refine
            WaitEdge.EdgeClass.ADMIN_ONLY,
            this,
            null,
            id);
    StablePtr sp = new StablePtr(id, referent, edge);
    ptrs.put(id, sp);
    return sp;
  }
```

The `WaitEdge` is constructed, stored on the `StablePtr`, and never handed to any
registry — `WaitEdge.java` has no registration API, and no reachability pass consumes
`Kind.STABLE_PTR` (grep: the only other `STABLE_PTR` occurrence is the enum
declaration). AC6's "strong **registered** root" reduces to "the `StablePtr` object
holds a Java field". That happens to keep the referent alive under the JVM collector
(INV-HEAP-001), so it is not wrong — but it is not a registered root, and Goal 0012's
HRP fixed point has nothing to enumerate. Note `EdgeClass.ADMIN_ONLY` is documented as
"must not justify semantic liveness alone" (`WaitEdge.java:22-23`), which is the opposite
of what a StablePtr root is.

Separately, `names` is a strong `ConcurrentHashMap` with no removal path, so every
object ever passed to `makeStableName#` is retained forever. The freeze defers
*semantic-death cleanup* to Goal 0012, which is a fair deferral of the `Weak#`
interaction; an unbounded strong leak in the meantime is a different thing and should
be recorded as a known defect rather than left implicit.

**Fix.** Add an explicit root registry that Goal 0012 can enumerate, and classify the
StablePtr edge as a semantic root, not `ADMIN_ONLY`. Record the name-table leak in the
goal's target-defined-behaviour list.

**Regression tests.** (+) `sptr-root-enumerable`: a registered StablePtr appears in the
root enumeration. (−) `sptr-freed-not-enumerable`: after `free`, it does not.

---

### MM-10 — MEDIUM — no array atomics exist, and the alignment obligation is unaddressed

`docs/architecture/GOAL-0011-INTERFACE-MAP.md:29` lists a surface that does not exist:

```
| `Atomics` | VarHandle CAS/getAndAdd/… with documented modes (`MutVar` / array cells) |
```

FACT: there is no `Atomics.java` in `jvm/rts/src/ghcjvm/rts/`. FACT: no
`casArray#`, `casSmallArray#`, `casIntArray#`, `fetchAddIntArray#`,
`fetchSubIntArray#`, `fetchAndIntArray#`, `atomicReadIntArray#` or
`atomicWriteIntArray#` equivalent exists anywhere.

The design constraint that makes this hard is measurable today:

```
R4 misaligned plain get ok
R4 misaligned VOLATILE get THREW java.lang.UnsupportedOperationException: getVolatile
R4 misaligned CAS THREW java.lang.UnsupportedOperationException
```

`MethodHandles.byteArrayViewVarHandle` permits plain access at any offset but refuses
every ordered access mode at a misaligned one. GHC's `casIntArray#` takes an element
index into a `MutableByteArray#`, and `newByteArray#` gives no alignment guarantee
beyond the heap's — so an implementation must either (a) allocate all byte arrays that
may see atomics with 8-byte alignment inside the `byte[]`, or (b) fall back to a lock
for misaligned offsets, or (c) refuse. None of these is chosen or documented.

**Fix.** Pick one and put it in `GOAL-0011-MEMORDER.md` with the litmus IDs AC8
requires, then implement. (a) is the only option that keeps the primop's performance
and is what `newAlignedPinnedByteArray#` is for.

**Regression tests.** (−) `casIntArray-misaligned`: assert the chosen behaviour at a
non-8-aligned index. (+) `casIntArray-aligned` functional case, plus a multi-threaded
increment-contention case that fails under a plain (non-atomic) implementation.

---

### MM-11 — MEDIUM — the operation set is a small fraction of what the goal names

Present: `newByteArray#`-shaped construction, Int8/Int32/Int64 read/write,
shrink, freeze, freezeCopy, pin/unpin/migrate; Object array new/read/write/shrink/
freeze/freezeCopy/clone; MutVar read/write/cas; native segment byte get/set; pure and
native Addr construction and profile rejection; StablePtr make/deref/free; StableName
make.

Absent, with the goal text that requires each:

| Missing | Required by |
|---|---|
| `newPinnedByteArray#`, `newAlignedPinnedByteArray#`, `isByteArrayPinned#`, `byteArrayContents#` | Deliverable D2, AC4 |
| `resizeMutableByteArray#`, `getSizeofMutableByteArray#` | D2, AC1 |
| `copyByteArray#`, `copyMutableByteArray#` (overlap!), `copyAddrToByteArray#`, `setByteArray#`, `compareByteArrays#` | D7 "aliasing", AC1 |
| every typed accessor: Word8/16/32/64, Int16, Float#, Double#, Char# (4-byte), Addr#, and the whole `indexWord8ArrayAs*` unaligned family | D2, AC2 |
| `unsafeThawByteArray#`, `unsafeThawArray#`, `thawArray#`, `freezeArray#` with (offset,n) | AC1 |
| `cloneArray#`/`cloneMutableArray#` with (offset,n) — `HsArray.cloneArray()` takes none and clones *capacity*, not `logical` | AC1 |
| SmallArray# / SmallMutableArray# as a distinct type | D1 (interface map maps all three to `HsArray`) |
| `atomicModifyMutVar2#`, `atomicModifyMutVar_#`, `atomicSwapMutVar#` | D1, D3 |
| all `Addr#` arithmetic: `plusAddr#`, `minusAddr#`, `remAddr#`, `addr2Int#`, `int2Addr#`, `eqAddr#`, `ltAddr#`…; `read*OffAddr#`/`write*OffAddr#` | D5 |
| `eqStablePtr#`, `stableNameToInt#` | D6 |

`HsArray.cloneArray()` is the one that is actively wrong rather than merely absent:

```java
  public HsArray cloneArray() {
    return new HsArray(Arrays.copyOf(payload, payload.length), logical, false);
  }
```
(`HsArray.java:72-74`) — it copies `payload.length` (capacity) into an array whose
`logical` is smaller, so the clone carries slots past its own logical end. Harmless
today because nothing calls it; a latent information-retention bug once it is wired
(a shrunk array's dropped tail survives into the clone and stays reachable).

**Fix.** Drive the list from the frozen primop inventory the goal's implementation
sequence step 1 calls for, rather than from a hand-written surface.

---

### MM-12 — LOW — bounds check overflows; out-of-bounds behaviour is undefined at the Haskell level

`jvm/rts/src/ghcjvm/rts/ByteArray.java:132-136`:

```java
  private void bounds(int i, int width) {
    if (i < 0 || i + width > logical) {
      throw new IndexOutOfBoundsException(i + "+" + width + " of " + logical);
    }
  }
```

`i + width` overflows for `i > Integer.MAX_VALUE - width`, making the comparison
negative and letting the check pass. Observed:

```
R5 index MAX-1: java.lang.IndexOutOfBoundsException null
```

— it fails safe, but via `ByteBuffer`'s own check with a `null` message, not the RTS
check, and for `readInt8` the fall-through is to a raw `payload[i]` access. Two further
notes:

- Indices are `int` throughout, so `logical`/`capacity` cap at 2 GiB. GHC's
  `newByteArray# :: Int# -> …` accepts a 64-bit size. A `>2 GiB` allocation must fail
  with something defined; today it is a `NegativeArraySizeException` or a silently
  truncated `int` at whatever call site eventually exists.
- GHC's array accesses are **unchecked**; here they throw a `java.lang.RuntimeException`
  subclass. That is a defensible target-defined choice (INV-TEST-002 requires labelling
  it as such), but it is nowhere recorded, and nothing defines how the exception
  becomes visible to Haskell — an uncaught Java exception crossing the dispatcher is a
  distinct failure mode from a Haskell `ArrayException`.

**Fix.** Use `Objects.checkFromIndexSize(i, width, logical)`, which is overflow-safe and
intrinsified. Record the checked-vs-unchecked divergence in the goal's
target-defined-behaviour list and decide the Haskell-visible outcome.

**Regression tests.** (−) `bounds-overflow`: `readInt32(Integer.MAX_VALUE - 1, …)`
throws from `bounds()` with a message naming the index. (−) `bounds-negative`.
(+) `bounds-last-valid`: `readInt32(logical - 4, …)` succeeds.

---

### MM-13 — LOW — frozen and mutable views share one pin slot

`freeze()` (line 91) passes `pinned` and `nativeView` into the new object. Both
`ByteArray`s now reference one `ByteBuffer`; `unpin()` on one clears only its own
fields, leaving the other believing it is pinned to a buffer nobody else tracks. With
MM-4 fixed this becomes benign; without an owner concept it is a second aliasing
divergence.

**Fix.** Give the pin state a single owner (see MM-5's fix), so freeze cannot fork it.

---

### MM-14 — LOW — the frozen "case seed" does not seed anything

`docs/testing/GOAL-0011-FREEZE.md` §2 pins `| Case seed | 0x00110011 |`. In
`MemCheck.java:16` `SEED` is used exactly once:

```java
    Addr p = Addr.pure(SEED);
    check("pure-token", p.asPureToken() == SEED, "");
```

There is no PRNG and no randomised corpus, so the pin records a decision that was never
taken. Either drop the pin or make the corpus generate cases from it — a frozen seed is
worth having precisely because it lets a failing case be reproduced, and there is no
such case to reproduce.

---

### MM-15 — LOW — the completion-gate evidence is mislabelled and partly untracked

`oracle/0011/evidence/2026-09-20-completion-gate/` contains two logs. Their names are
the reverse of their outcomes:

- `make-ready-fail-ffi-spike.log` — header `INDEX=258c8bd6…`, `START=2026-09-20T17:15:28Z`;
  last line `GATE_DONE exit=0`.
- `make-ready.log` — header `INDEX=258c8bd6…`, `START=2026-09-20T17:16:50Z`;
  last lines `make: *** [Makefile:39: d9c-attribution-probe-check] Error 1` /
  `GATE_DONE exit=2`.

So **the gate did fail**, but on `d9c-attribution-probe-check` — a Goal 0020 provenance
probe unrelated to Goal 0011 — and the artifact whose name says "fail" is the green
one. `sidecar.txt` is two runs concatenated (`exit=2` at line 21, `exit=0` at line 60),
with the second run's records starting mid-line (`97 size=215636`).

`oracle/0011/evidence/2026-09-21-completion-gate/make-ready.log` is the clean re-run
(`GATE_DONE exit=0`, and `test_at_least_one_hundred_mem_cases … ok` at line 3756) but
it **lacks the `INDEX=` / `START=` / `CMD=` provenance header** every other gate log in
this goal carries, so the commit it ran at cannot be read off the artifact.

`git ls-files oracle/0011` lists only `AC-STATUS.md`, the two reconciliation-gate dirs
and `2026-09-21-memcheck/`. **Both completion-gate dirs are untracked**, so the
evidence the AC table will cite is not under version control.

**Fix.** Rename the 2026-09-20 logs to match their outcomes, split the sidecar per run,
re-run the 2026-09-21 gate under the wrapper that writes the provenance header, and
commit the evidence before citing it.

## (d) Coverage gaps

- **No differential testing against native GHC anywhere in Goal 0011.** FACT: the
  entire suite is `tests/goal0011/test_mem.py`, which spawns
  `java -cp … ghcjvm.rts.MemCheck` and asserts `returncode == 0`, `≥100` lines starting
  `ok `, and one line starting `mem-cases `. It never compiles Haskell and never
  consults the oracle. The goal's test matrix demands an "Array/bytearray
  positive/negative/**differential** matrix"; INV-TEST-001 assumes native-GHC oracles
  exist for the behaviour being graded. None do here.
- **The corpus is inflated by repetition, not spread.** 163 cases decompose as
  20×3 MutVar + 15×2 array + 10×2 byte array + 4 endian/bounds + 15 CAS loops +
  (8×2 + 1) segment + 3 profile + 14 stable. The loops vary only the value written;
  `mut-read 0` … `mut-read 19` test one code path twenty times. The freeze's
  "Minimum corpus cases | 100" is met by multiplication. Unique behaviours covered:
  roughly 14.
- **Zero concurrency.** No test in `MemCheck` starts a second thread. AC3's "JMM
  stress/litmus" and AC8's "happens-before rationale and test ID" have no executable
  backing; the `GOAL-0011-MEMORDER.md` "Test ID" column points at single-threaded
  cases.
- **Never-executed methods.** `ByteArray.pin`, `migrateFromPin`, `unpin`, `freezeCopy`,
  `capacity` (in the pinned path), `HsArray.freezeCopy`, `cloneArray`,
  `NativeSegment.segment`, `byteSize`, `Addr.owner` — no test calls them. Three of them
  carry defects (MM-4, MM-5, MM-11).
- **No negative corpus for the things AC5 names.** No misalignment case, no overflow
  case, no >2 GiB case, no negative-size case, no overlapping-copy case.
- **`LiveExtentScan.java`** (named in the review brief) is Goal 0005 finding F7 work on
  stack live extents; it has no Goal 0011 content and does not cover array or byte-array
  reachability.

## (e) What remains, and how it parallelises

Ordered by dependency. The goal's own "implementation sequence" is sound; the work
below is what it actually costs.

**Blocking, must be serial, coordinator-owned:**

- **S1. Freeze the primop inventory from the pinned GHC** (implementation sequence
  step 1 — not done). Everything else keys off it.
- **S2. Pin the byte order and the index model** in `profiles/initial-profile.json`
  (MM-7, MM-12) and decide the atomics/alignment policy (MM-10). These are protected
  surfaces; one owner, one commit.
- **S3. Re-grade `oracle/0011/AC-STATUS.md`** (MM-2) before any further implementation,
  so the record stops asserting what the artifacts do not show.

**Then four file-disjoint tracks.** Each touches a distinct set of files, so two
writers plus the read-only reviewer (the AGENTS.md cap) can rotate through them:

| Track | Files owned | Work | Depends on |
|---|---|---|---|
| **A — byte arrays** | `jvm/rts/src/ghcjvm/rts/ByteArray.java` | MM-4, MM-5, MM-7, MM-8, MM-12; typed accessors for every width incl. Float/Double raw bits and 4-byte Char#; copy/set/compare/resize with overlap; unaligned `…AsWord*` family | S1, S2 |
| **B — object arrays + cells** | `HsArray.java`, `MutVar.java`, new `SmallArray`/`Atomics` | MM-11's clone/thaw/freeze with (offset,n), SmallArray as a distinct type, `atomicModifyMutVar2#`, `casArray#`, the `Atomics` surface the interface map already promises | S1, S2 |
| **C — native + handles** | `NativeSegment.java`, `Addr.java`, `StableTable.java` | MM-3, MM-6, MM-9; Addr arithmetic and `read*OffAddr#`; a root registry Goal 0012 can enumerate | S1, S2 |
| **D — compiler wiring** | `jvm/compiler/src/ghcjvm/compiler/{Primops,Admission,Codegen}.java` | MM-1: admit and emit the inventory's entries against A/B/C's signatures | A/B/C interfaces frozen |

Track D cannot start until A–C publish signatures, which is exactly the goal's
"Writer B … after interfaces freeze" note. A and B are fully file-disjoint and are the
natural two-writer pair. C is disjoint from both and can take the second slot once A
or B lands.

**Test work, disjoint from all of the above:** `jvm/rts/test/ghcjvm/rts/MemCheck.java`
plus new files under `tests/goal0011/`. This is the largest gap and the one that
decides whether the goal can be signed: a differential corpus that compiles Haskell
through the real pipeline and diffs against the native-GHC oracle (D7, and the
"differential" entry in the test matrix). It needs the compiler wiring (track D) to
exist first, which makes it the critical path — so S1 should start now.

**A reviewer can proceed in parallel throughout** on the JMM/litmus suite for AC3/AC8,
since it depends on the memory-order table (S2) rather than on the primop work.

## (f) Open questions

1. **Was the one-way storage migration design ever decided, or inherited from the goal
   text?** The goal says "one-way storage migration on address exposure **where
   selected**". `ByteArray.pin()` implements copy-and-migrate. Nothing records the
   selection, its cost, or why aliasing was rejected. If it is a decision it needs an
   ADR, because it changes `byteArrayContents#`'s observable contract (MM-5).
2. **What is the Haskell-visible outcome of an out-of-bounds access?** GHC is
   unchecked. This RTS throws. Neither the freeze nor the memorder table says what a
   generated method does with a `java.lang.IndexOutOfBoundsException`, and no test
   crosses the dispatcher with one (MM-12).
3. **Is `Arena.ofConfined()` a considered choice or a default?** Confinement is cheaper
   but incompatible with the `BoundThread` carrier this RTS already starts (MM-6). The
   answer determines whether `Goal 0015`'s FFI work starts from a usable base.
4. **Which object identity does the JVM profile use for `reallyUnsafePtrEquality#` and
   `StableName`?** `StableName.hashCode` returns `System.identityHashCode(referent)`,
   which is per-object stable but **not unique** — two live objects can share one
   identity hash. `StableName.equals` corrects for that by comparing referents with
   `==`, so the class is self-consistent; the table's `.equals` keying (MM-3) is the
   live bug. But `stableNameToInt#` has no implementation yet, and GHC's contract for
   it is a hash rather than an identity — whether it should return `id` or
   `identityHashCode` is undecided.
5. **Does the "single-cap harness" in `GOAL-0011-MEMORDER.md` still hold?** FACT:
   `Scheduler.java:8-9` documents "One thread steps the capabilities", so today it
   does. FACT: the same comment says "Multi-capability stress is a separate mode".
   `HsArray` array-slot access is documented as *plain*. If multi-capability stress
   ever runs Haskell on two Java threads, plain `Object[]` stores give no safe
   publication, and the row becomes wrong silently. Is there a gate that fails when
   that mode is enabled?
6. **Why is `2026-09-21-completion-gate` missing its provenance header, and which
   commit did it run at?** (MM-15) The AC table cannot cite an artifact that does not
   name its index.
