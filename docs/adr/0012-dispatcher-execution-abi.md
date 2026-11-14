# ADR 0012 — Run generated code through a dispatcher with explicit frames, before any direct call

- **Status:** accepted (2026-09-14, by the operator)
- **Date:** 2026-09-14
- **Goal:** 0022
- **Refines:** ADR 0002. For executable code it replaces the bank ABI of
  `docs/architecture/GOAL-0004-JVM-IR-AND-BLOCK-ABI.md` §3.

## Context

Facts at `3d0c92bc`:

- Goal 0004 emits one `static void` method per binding with the descriptor
  `(Lghcjvm/runtime/Bank;)V`. Slot indices are class-wide (`SLOTS`), shards
  chain by nested `invokestatic` (`backend/emit/Emit.java:390-419`), and the IR
  has six operations, none of them a call (`backend/lowering/ir.py:196`). This
  cannot express a call, recursion, or a suspension.
- The architecture plan fixes what any ABI must refine: a block machine that
  returns a status (§6.1); the call hierarchy, with direct calls forbidden
  until their proof obligations hold (§6.2); per-fiber result banks (§6.3);
  typed, inspectable frames (§8.1 and `RTS-SEMANTICS.md` §3); and the semantic
  safe-point invariant (§8.2).
- `docs/architecture/REACHABILITY-AND-GC.md:29` counts a runnable fiber's
  explicit live state as a semantic root.
- Goal 0001's stack spike confirmed the explicit stack with trampolining
  (ADR 0002, PASS-WITH-BOUND). The verdict is conditioned on `-Xss1m` with the
  JIT on. Its thresholds are experiment parameters: direct-call fuel 64,
  accelerator cap 256 frames, logical stack limit 10000
  (`spikes/stack/src/jvmghc/spike/stack/Thresholds.java:22-24`).
- Native GHC's default maximum stack is 80 % of physical memory
  (`rts/RtsFlags.c:141` at the pinned `ghc_rev`).
- Goal 0005 needs recursion deeper than the Java stack without
  `StackOverflowError`, unboxed results without an ABI tuple, and reproducible
  cross-module linking (`goals/0005-strict-end-to-end-subset.md:89-91`).
- Every corpus module carries `$trModule…` Typeable bindings built on `Addr#`
  string literals. Modules that define types also carry `$tc…` and `$krep…`
  bindings, which refer to bindings of other units
  (`oracle/0022/evidence/2026-09-14-stg-hook-probe/probe.out`).
- The checked loader delegates to the application class loader
  (`backend/runtime/Loader.java:33`), so it does not by itself confine what a
  generated class may resolve.

## Decision

### 1. Code and descriptors

- A module compiles to one final class that extends `ghcjvm.rts.Code`. When
  size limits require it, the module also has shard classes; each is a final
  `Code` subclass with its own labels. The RTS linker creates one instance of
  the module class, whose constructor creates its shard instances.
- Every entry point, return point, join-point block and constructor has an
  immutable descriptor, `ghcjvm.rts.Info`: the `Code` instance that holds its
  block, a block label, a kind, the arity, the argument and result
  representations, the frame layout (word and reference slot counts), the
  constructor tag, and a diagnostic name.
- `Code.run(int label, Fiber f)` selects a block method with a `tableswitch`.
  Block methods are instance methods of their `Code` class. Code outside a
  `Code` class reaches its blocks only through an `Info`.
- A `Code` constructor builds its own `Info` table from constants and receives
  its resolved import and static tables from the linker. It runs no Haskell
  code. No generated class has a `<clinit>` (INV-RTS-003).
- A generated class may reference only its own module's classes, `ghcjvm.rts`
  classes, and the `java.lang` classes that the profile allowlists (for example
  `java.lang.Object`). The loader checks class entries and descriptors and
  refuses any other reference.

### 1a. `BootstrapMethods` sandboxing and `invokedynamic` `Apply` PIC (amendment)

- Unknown generic application leaves `Codegen` as `invokedynamic` call sites
  (`applyVoid` / `applyRef` / `applyWord` / `apply2Ref` (`applyRR`) /
  `applyWordRef` (`applyWR`) / `apply2Word` (`applyWW`) / `applyRefWord`
  (`applyRW`) shapes) bootstrapped by `ghcjvm.rts.ApplyBootstrap`. The call-site
  descriptor is the identical stack signature as the matching `Apply.apply*`
  entrypoint (for example `(Fiber, Object, Object) int` for `applyRef`); the
  fallback and every fast path return the same status with identical
  stack/register/exception semantics as `Apply.apply*`.
- Load-time confinement (`Loader.check`, strict on every profile): `RTS_ALLOWLIST`
  gains `ghcjvm/rts/ApplyBootstrap`, and additionally
  - every `CONSTANT_Dynamic` (`DynamicConstantPoolEntry`) is refused;
  - every `MethodHandleEntry` is refused unless it is `REF_invokeStatic` (6) on
    owner `ghcjvm/rts/ApplyBootstrap` with a method name in
    `ApplyBootstrap.ALLOWED_BOOTSTRAPS` and one of the two exact bootstrap
    descriptors `(Lookup, String, MethodType) CallSite` /
    `(Lookup, String, MethodType, int) CallSite`;
  - every `InvokeDynamicEntry` has its `NameAndType` call-site descriptor checked
    by `descriptor(...)`, the class must carry a `BootstrapMethods` attribute,
    and its bootstrap index must name a valid `BootstrapMethodEntry`;
  - every `BootstrapMethodEntry` must name the same
    `REF_invokeStatic`-on-`ApplyBootstrap` bootstrap with an allowed name and
    exact descriptor, and every static argument must be an `IntegerEntry`
    (`CONSTANT_Integer`). `MethodHandle`, `MethodType`, `Class`, `String` and
    `Dynamic` bootstrap arguments are refused. The two exact bootstrap
    descriptors are exempt from the generic `descriptor()` class check (they name
    only linkage types and grant nothing without an allowlisted handle entry).
    Guest code can therefore never resolve `LambdaMetafactory`, JDK/RTS methods
    outside `RTS_ALLOWLIST`, or its own methods through a bootstrap or handle.
- `ApplyBootstrap` returns a `MutableCallSite` implementing a bounded depth-4
  polymorphic inline cache per unknown-application shape: guards test
  `(target instanceof Pap p && p.fun == cachedFun && p.wordCount() == cw &&
  p.refCount() == cr)`; exact saturation installs the captured plus new lanes
  and returns `CONTINUE` (register path, no `Thunk`/`Con`/shape dispatch),
  under-saturation extends the `Pap`; misses with depth < 4 prepend a
  `guardWithTest` entry (plain `setTarget`, no global safepoint: a stale target
  falls back to `Apply.apply*` with identical semantics); the fifth distinct
  shape transitions permanently to the megamorphic `Apply.apply*` handle so
  megamorphic sites never churn C2. Unevaluated `Thunk`, over-saturated `Pap`
  and blackhole targets always fall through to `Apply.apply*`.
- The `invokedynamic` linkage is a bounded accelerator under INV-STACK-004: no
  unique live Haskell state sits only in JVM arguments at the transfer, and the
  `Rejected alternatives` entry (`MethodHandle`/`invokedynamic` code pointers
  hide transfers) is superseded for these `Apply` sites only — every transfer
  remains an `Apply`-semantics status consumed by the dispatcher.

### 1b. `BootstrapMethods` sandboxing for `invokedynamic` FFI downcalls (amendment, 2026-11-13)

- FFM downcall call sites may use `invokedynamic` bootstrapped by
  `ghcjvm.rts.FfiDowncallBootstrap` (`bootstrapPlan0..6`, one per unboxed
  arity). The call-site descriptor is the unboxed downcall signature (for
  example `(long, long) long`); the static bootstrap argument is the FFI
  signature string (for example `"int64,int64->int64"`).
- Load-time confinement (`Loader.check`, strict on every profile):
  `RTS_ALLOWLIST` gains `ghcjvm/rts/FfiDowncallBootstrap`, and additionally
  - every `MethodHandleEntry` naming `FfiDowncallBootstrap` must be
    `REF_invokeStatic` (6) with a name in
    `FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS` and the one exact bootstrap
    descriptor `(Lookup, String, MethodType, String) CallSite`;
  - every `BootstrapMethodEntry` on `FfiDowncallBootstrap` must carry
    exactly one static argument, a `CONSTANT_String` (`StringEntry`); zero,
    multiple, or non-string arguments are refused;
  - `MethodHandle`, `MethodType`, `Class`, and `Dynamic` bootstrap
    arguments are refused on both allowlisted owners: no guest-supplied
    handle constant can ever reach a bootstrap.
- `FfiDowncallBootstrap` links through the same cached `DowncallPlan` the
  per-call path uses (`MallocOps.resolveDowncallPlan`): a statically
  binary-verified errno-free leaf whose unboxed handle matches the call-site
  type exactly binds a `ConstantCallSite` directly to that handle (the
  downcall inlines with no carrier lookup, no errno segment, and no
  `checkPostCall`); every other symbol binds a bound adapter to
  `MallocOps.invokeForeignPlan` with `(plan, symbol, sig)` fixed, keeping
  the exact boxed-plan errno and borrow semantics. Linking never resolves a
  guest `MethodHandle` constant: all targets come from `Loader`-validated
  RTS code, preserving 100% static load-time confinement.

### 1c. `BootstrapMethods` sandboxing for `invokedynamic` cross-module `$direct` calls (amendment, 2026-11-13)

- Cross-module known saturated `FUNCTION` calls from `2.3-draft` callers may
  use `invokedynamic` bootstrapped by `ghcjvm.rts.ImportBootstrap`
  (`bootstrap`, one per call site). The call-site descriptor is the scalar
  lane signature (`(Fiber, words.., refs..) int`), identical to the matching
  `Info.invokeDirect*` trampoline; the four static bootstrap arguments are
  the callee coordinates `(unit, module, symbol, arity)` as three
  `CONSTANT_String` entries plus one `CONSTANT_Integer` entry.
- Load-time confinement (`Loader.check`, strict on every profile):
  `RTS_ALLOWLIST` gains `ghcjvm/rts/ImportBootstrap`, and additionally
  - every `MethodHandleEntry` naming `ImportBootstrap` must be
    `REF_invokeStatic` (6) with the name `bootstrap` and the one exact
    bootstrap descriptor
    `(Lookup, String, MethodType, String, String, String, int) CallSite`;
  - every `BootstrapMethodEntry` on `ImportBootstrap` must carry exactly
    four static arguments — `String, String, String, Integer` in order;
    zero, missing, extra, misordered, or mistyped arguments are refused;
  - `MethodHandle`, `MethodType`, `Class`, and `Dynamic` bootstrap
    arguments are refused on all three allowlisted owners: no guest-supplied
    handle constant can ever reach a bootstrap.
- `ImportBootstrap` resolves `$direct` targets exclusively through the
  RTS-validated module export registration (`Linker` publishes every linked
  reachable `FUNCTION` binding's `Info`, keyed by `(unit, module, symbol)`;
  registration never trusts the guest `caller` lookup for class access).
  When the target `Info` is already registered and exposes a matching
  `b<label>$direct` handle whose type equals the call-site type, the site
  binds a `ConstantCallSite` to that handle (`asType`-exact): C2/Graal
  inlines straight across separately compiled JARs with zero `Info`
  indirection and zero `switch(label)` dispatch.
- Targets registered after the caller links, and targets without a
  compatible `$direct` entry, link a `MutableCallSite` whose fallback
  transitions at most once to a frozen handle: direct when the `Info`
  initializes with a compatible `$direct` method, otherwise a bound
  `Info.invokeDirect*` trampoline of the same lane shape (which runs the
  callee's `Code.runDirect*` override, falling back to register
  materialization plus `run` exactly like the legacy path). Non-`FUNCTION`
  targets and lane mismatches refuse fail-closed at link or first call.
  The fallback keeps INV-STACK-001/002/003: no unique live Haskell state
  ever sits only in JVM arguments at the transfer.

### 2. The fiber machine

- A `Fiber` holds:
  - argument and result registers, as a `long[]` word lane and an `Object[]`
    reference lane;
  - an explicit stack in the same two lanes, with one stack pointer per lane;
  - `next`, the `Info` to run next;
  - poll fuel and a stack limit.
- `Float#` and `Double#` travel in the word lane as raw bits.
- **Live extent.** At every safe point, reference slots outside the live extent
  are null: stack slots above the stack pointers, and registers that do not hold
  the current transfer's arguments or results. Arrays left behind by stack
  growth are dropped. No stale reference stays reachable from a fiber.
- A block returns an `int` status from the set in the architecture plan §6.1.
  This ABI version uses CONTINUE, RETURN, YIELD, DONE and FAULT. The dispatcher
  treats any other status as FAULT until the goal that implements it.
- The dispatcher is a loop in the RTS:
  - On CONTINUE it runs `f.next.code.run(f.next.label, f)`.
  - On RETURN it sets `f.next` to the `Info` on top of the stack and continues.
  - On YIELD it asks the scheduler, which in this version resumes the same
    fiber.
  - DONE and FAULT end the loop.
- The launcher pushes a STOP frame before the first transfer. Its block copies
  the results out and returns DONE.

### 3. Calls and returns

- **Frame layout.** A frame holds its live word and reference slots, then its
  return `Info`, which is always on top of the reference lane. The `Info` gives
  the slot counts.
- **Known saturated tail call.** Write the arguments to the registers, set
  `f.next` to the callee's `Info`, return CONTINUE.
- **Non-tail call.** First push the frame: the live slots, then the return
  `Info`. Then make a tail call. The continuation is explicit before control
  leaves the block (§6.2 item 7).
- **Return.** Write the results to the registers and return RETURN. The return
  block pops its `Info` and slots, and clears the popped reference slots.
- **Jumps.** A jump is a JVM `goto` only when its source and target are in the
  same block method: self tail recursion and join points reached from the same
  method (§6.2 item 1). Otherwise — for example a join point or a self tail call
  reached from a return block — the target is a block with its own `Info`, its
  free variables travel in the registers, and the transfer is a tail call
  through the dispatcher.
- **Multiple results.** An unboxed tuple returns in the registers, in unarised
  order. No tuple object exists for the ABI.
- **Out of this version, refused by the compiler:** unknown calls, partial and
  over-saturated application (Goal 0006), and `Addr#` values (plan §6.3
  reserves address results).
- **No direct JVM call from one block to another**, in any `Code` class.
  Direct-call accelerators stay forbidden until a later goal meets the §6.2
  obligations. Fuel 64 and the 256-frame cap stay protected inputs for that
  goal.

### 3a. Slim Addr carrier and 2-lane (Object owner, long offset) `Addr#` passing (amendment, 2026-11-13)

§3 reserves address results; this amendment admits `Addr#` arguments and
results in both lanes of the ABI. It does not change frames, jumps, fuel,
safe points, or the dispatcher loop: a 2-lane transfer carries the same
Haskell value as the boxed transfer, only split across two JVM lanes.

- **Slim carrier.** An `Addr` is 16–24 bytes: the stable `(owner, token)`
  pair plus lazily computed views (no eager `MemorySegment`, no per-read
  wrapper). `Addr.profile()` is a bijection on the owner: `null` →
  `PURE`, a static marker → `STATIC`, an `Addr.Anchor` → `MANAGED`, a
  `NativeSegment` → `NATIVE`. The profile decides validation, reachability
  and storage selection; no other field participates.
- **`NULL_ADDR` singleton.** The null address is one shared `PURE` instance
  with a zero token. Zero words load as null without registration, and the
  singleton keeps the null test a reference comparison on every path.
- **Closed flag.** `NativeSegment` close state is a plain `volatile int`
  (0 open, 1 closed) closed with a static `VarHandle` CAS, replacing the
  separate `AtomicBoolean` heap object. One volatile read sits on the hot
  path; no extra object or pointer chase per byte read/write.
- **`WeakTrace` leaves.** Reachability never traverses into an owner:
  `Addr.Anchor` is administrative and non-semantic (an address-only
  reference keeps nothing alive); a `NATIVE` `Addr` offers only its
  `NativeSegment`; `MANAGED`/`PURE`/`STATIC` stop by construction. Raw
  `byte[]` words behind an address are value storage, never object graphs,
  so the tracer treats them as leaves as well.
- **2-lane call discipline.** An `Addr#` argument may travel unboxed as
  `(Object owner, long offset)`: generated `b<N>$addr2` workers take the
  lane pairs, box each once via `Addr.box` (whose null/pure singleton fast
  path keeps the steady state allocation-free), and tail-call the entry's
  own `b<N>$direct`, so the Haskell body is shared verbatim with the boxed
  paths. `Code.runDirectAddr*` overrides switch on the label into the
  matching `$addr2` worker with zero register traffic; labels without a
  2-lane entry fall back to `super` (lane staging plus `run`). Standard
  `b<N>`, `$direct` and the `Info` entrypoints are byte-identical for
  `Pap` and boot-archive callers.
- **2-lane return discipline.** An `Addr#` result may travel back unboxed in
  the `(retAddrOwner, retAddrOffset)` fiber scratch triple, which is also
  staged into the canonical `r[0]`/`w[0]` registers so the live extent and
  `WeakTrace` observe the owner through the ordinary register scan. The
  scratch never survives a safe point unless the `$addr2` consumer already
  moved it; `clearResultBank` drops it with the registers.
- **Hot primops.** Intraprocedural `plusAddr#` chains keep the Wave 10
  scalarization (fused base plus folded delta, no intermediate box), and
  the single-fused `read`/`write`/`compare`/`minus` rows keep the
  `Addr.*Plus` helpers, which already avoid the transient box with no
  unbox traffic at all. Unfused operands keep the boxed emitters: their
  locals are boxed `Addr` objects with no lanes available, so neither
  helper applies. (A two-sided 2-lane emitter for doubly plus-bound
  compares was probed and reverted: the case/block machinery never
  delivers both transients to one primop block, so the single-fused path
  always sees at most one fused operand and the walk keeps refusing two.)
- **Single-carrier lane (Tier-0).** `RtsSwitchPoints` holds the one
  registered single-carrier thread, claimed when capability 0 binds under
  the single-capability speculation and released when it unbinds (also
  dropped before `SwitchPoint.invalidateAll` when speculation ends, and on
  `resetForTests`). On that thread, with both speculations live,
  `ByteArray` scalar ops skip the epoch barriers: no other thread can run
  guest lifecycle ops mid-op. Everywhere else the epoch applies unchanged.

### 4. Java stack depth

- At every block entry, the Java stack holds the dispatcher, `Code.run`, the
  block and at most a fixed set of non-reentrant RTS helpers. Its depth is a
  constant. It does not grow with Haskell recursion.
- A shard boundary is a tail transfer through the dispatcher, with the live
  variables in registers. It is never a nested call.

### 5. Safe points and polling

- The dispatcher loop, between two blocks, is the only semantic safe point in
  this version. There, no Haskell state is in Java locals: it is in the
  registers, the explicit stack, `f.next`, or heap objects reachable from them
  (INV-STACK-003).
- Every loop head is the entry of a block, so a backedge is a `goto` to the
  start of the same block method.
- Each backedge decrements the fuel. At zero, the block writes every live
  variable of the loop head to the registers, sets `f.next` to the loop head's
  `Info`, and returns YIELD. Scheduling semantics stay with Goals 0008 and 0009.

### 6. The explicit stack limit

- The stack grows by copying into larger arrays, up to a configured limit.
  Segmented stacks and underflow frames stay with Goal 0007.
- Past the limit, the block returns FAULT with a typed stack-limit diagnostic
  and a defined exit status. Goal 0007 turns this into Haskell's
  `StackOverflow` exception.
- The limit is configurable. The profile records its default. The default must
  not refuse any corpus program that native GHC runs with default RTS flags. The
  spike's 10000-frame limit does not carry forward as a default.

### 7. Values

- Evaluated constructors are RTS objects with a final `Info` and final fields,
  drawn from a small fixed family of field-shape classes. The constructor tag is
  `Info.tag`.
- A constructor defined in another unit, for example `I#` or `True`, needs no
  compiled code. JSTG v2 describes every referenced constructor: qualified name,
  tag, arity and field representations (ADR 0010). The linker creates one
  `Info` per constructor identity and refuses two descriptions of it that
  disagree.
- The linker builds top-level constructor bindings from their JSTG
  description, after the reachability pass (§8), and only those that are
  reachable and accepted, in dependency order. A cycle among them is refused in
  this version; Goal 0006 owns static closures and CAFs.
- Thunks, function values, PAPs, black holes and indirections are not part of
  this version. `Info` reserves kinds for them.

### 8. Linking

- Each module has a link manifest. It lists every exported and imported
  identity with its kind, arity and representations, and, for each binding, the
  identities that binding refers to.
- The compiler refuses unsupported bindings one at a time. A refused binding
  emits no code; the manifest records it with its reason. A module-wide refusal
  would refuse every program, because every module carries Typeable bindings
  built on `Addr#` literals.
- The RTS linker loads modules in dependency order through the checked loader.
  It computes the bindings reachable from the program entry. It resolves each
  import that a reachable binding uses, and checks kind, arity and
  representations. Imports that no reachable binding uses may stay unresolved.
- A missing identity, a mismatch, or a reachable refused binding stops the link,
  with the recorded reason, before any block runs.
- Module import cycles (`hs-boot`) are refused in this version.

## Why

- Each choice is the plainest form of §6.1 that meets Goal 0005. Later goals
  refine it instead of replacing it: thunks add `Info` kinds and UPDATE frames;
  exceptions add CATCH frames and RAISE; the scheduler uses YIELD and BLOCK at
  the same safe point; accelerators add direct calls that must bounce back to
  this dispatcher.
- A constant Java stack depth makes Goal 0005's stack criterion a property of
  the ABI. It no longer depends on `-Xss` or on the JIT, which removes the
  condition that bounds ADR 0002's Goal 0001 verdict.
- Every transfer is an `invokevirtual` of `Code.run` or a `goto` inside a
  method, so static inspection of emitted classes sees every transfer.
- A clear live extent keeps the fiber's semantic roots exact for the
  reachability work of Goal 0012.

Performance is not decided here. Dispatcher cost is measured before any
accelerator work.

## Rejected alternatives

- **Direct JVM calls with fuel now.** Correct only with every §6.2 obligation
  implemented and tested, plus a way to capture Java frames at a bounce. That is
  more machinery before the first program runs.
- **One heap continuation object per call, with a class per return point.** The
  class count grows with the number of return points, and RTS stack inspection
  would need reflection or a walker per class.
- **`MethodHandle` or `invokedynamic` code pointers.** They hide transfers from
  static inspection — ADR 0002 already records that `javap -c` cannot see
  constants reachable only through a bootstrap — and make correctness depend on
  bootstrap linkage.
- **Global integer block IDs with a link-time switch.** Needs whole-program
  numbering and breaks separate compilation of modules.
- **Keep the Goal 0004 bank ABI.** It has no call, no frame and no status.

## Consequences

- A transfer costs one virtual call and one `tableswitch`. A loop that stays
  inside one block pays only the backedge fuel check.
- Join points reached from another block cost a dispatcher transfer.
- The registers have a fixed capacity, recorded in the profile. A call that
  needs more slots is refused until overflow onto the stack is designed.
- The RTS kernel — `Fiber`, `Info`, `Code`, dispatcher, linker, constructor
  shapes — is a Goal 0022 deliverable. `backend/runtime/Bank.java` and
  `Launch.java` do not carry forward. The checked loader's verification steps
  do.
- Goal 0022 must test these obligations:
  - constant Java depth: deep recursion passes under `-Xss256k` and under
    `-Xint`;
  - frame layout: RETURN finds the `Info` on top, and STOP ends the run;
  - no mutable state in generated classes outside their constructors;
  - the live extent: no stale reference slot at a safe point;
  - a join point reached from a return block;
  - no allocation on the unboxed-tuple return path;
  - link refusal on a missing identity, a mismatch, or a reachable refused
    binding, and a successful link when a refused binding is unreachable;
  - a backedge poll in a non-allocating loop.
