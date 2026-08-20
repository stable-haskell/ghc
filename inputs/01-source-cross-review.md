This is a fun one to think through properly, because the answer isn't "tail calls" and done — the real limits are scattered across the RTS semantics that programs silently depend on. Let me go layer by layer.

## Where you cut the pipeline

"All of modern GHC Haskell" makes the frontend decision for you: nobody reimplements GHC's typechecker (type families + GADTs + linear types + TypeAbstractions + the constraint solver) and lives. So practically you keep GHC through Core → STG → unarise, and replace everything after `CoreToStg`. Post-unarise STG is the right seam: unboxed sums are already lowered to tuples, representation polymorphism is already monomorphized by the RuntimeRep checks, and laziness/strictness decisions are explicit. Cmm is actively hostile — it bakes in tables-next-to-code, raw pointers, and the register convention. The JS and WASM backends are your existence proof that this seam works in-tree; GHCJS proved it out-of-tree via the API. Eta did exactly this (STG → JVM) on a 7.10 fork, which is also your existence proof that the *target* works.

Notably, the JS backend already solved most of your list once for an even worse platform: green threads without tail calls, weak refs, stable names, TH via iserv, base shims. JVM is easier than JS in several ways (real threads, 64-bit ints, VarHandles, a real GC you can reason about) and harder in a few (bytecode verifier, 64KB method limit, class-per-closure metaspace pressure).

## The three fundamental mismatches

**Control flow.** STG's operational model is "everything is a jump." The JVM has no tail calls and no computed goto. The standard resolution: compile self-tail-calls and local SCC-internal recursion into loops (one method, dispatch switch on a state variable), and trampoline everything else — every cross-closure jump returns a continuation object to a driver loop. This is where most of your performance disappears relative to native GHC, because the trampoline's dispatch site is megamorphic and the JIT can't inline through it. The saving grace is GHC's own call-site analysis: the overwhelming majority of calls are *known saturated calls*, which you compile as direct static `invokestatic`s that the JIT eats happily. Only unknown calls go through the generic `apply` path (virtual `apply1..applyN` on a `Closure` superclass, à la Eta / `stg_ap_*`). Loom does not help here — virtual threads solve blocking, not tail calls, and the old JVM tail-call proposals died.

**The evaluation stack.** This is the decision that determines whether you can be *semantically faithful* or merely *mostly right*. If you use the Java stack for evaluation, you get JIT-friendly code but you cannot implement: catchable `StackOverflow` with configurable limits, `cloneMyStack#`/IPE backtraces, and — critically — `raiseAsync`. When an async exception hits a thread mid-evaluation, GHC freezes the partial computation into AP\_STACK closures so the suspended thunk work isn't lost and blackholes don't wedge. With the Java stack you can't walk or capture frames, so your options degrade to "revert the blackhole and re-evaluate from scratch," which is fine for pure thunks but observably wrong for `unsafePerformIO`-protected ones (`noDuplicate#` exists precisely because re-execution there is visible — and real code, from `Debug.Trace` to global-IORef initializers, sits in that corner). An explicit heap-allocated frame stack (defunctionalized continuations) gives you faithful raiseAsync, update frames, catch frames, and stack snapshots — at the cost of being slower and more alien to the JIT. Eta-style hybrids exist, but if the goal is "all of GHC Haskell," I'd bite the bullet on the explicit stack and claw performance back elsewhere.

**The memory model.** Actually mostly good news. Haskell constructor fields become `final` fields — JMM final-field semantics give you safe publication through data races for free, which is exactly the guarantee GHC sweats to provide with write barriers on ARM. The thunk indirectee field needs release/acquire (VarHandle), so every thunk force pays an acquire-load; that's your per-laziness tax. Blackholing is a CAS claim on the thunk header plus a wait queue for losers — same algorithm as the threaded RTS, expressible directly with VarHandles. `MutVar#` plain reads/writes can be plain or opaque; being slightly stronger than GHC's relaxed semantics is safe. One thing the JVM GC won't do for you: indirection shortcutting. GHC's GC collapses `IND` chains; you'll short-circuit on read and eat some float.

## Data representation

Pointer tagging is gone — no low bits to steal. Substitute a tag field (or class-based dispatch) on constructor closures; you lose "know the constructor without dereferencing" but a header-adjacent field load is cheap and `tableswitch` on it is fine. `dataToTag#`/`tagToEnum#` are trivial.

`Int#`/`Word#` → `long` (declare yourself a 64-bit platform; unsigned ops via `divideUnsigned` and friends). `Float#`/`Double#` map exactly, including `doubleToRawLongBits` for the cast primops and `Math.fma` for the FMA primops. Unboxed tuples as multiple returns: one value in the return slot, the rest in per-thread scratch slots on the context object (the Eta trick), since the JVM returns one value. It's ugly but the JIT scalarizes it acceptably.

`ByteArray#` is `byte[]` behind a thin wrapper (you need a separate length field anyway, because `shrinkMutableByteArray#` must be in-place and identity-preserving). Multi-byte and atomic access via `byteArrayViewVarHandle`. Here's the genuinely nice consequence of *dropping the C FFI*: `Addr#` no longer needs to be a machine address. Make it an abstract `(base, offset)` pair — exactly a `MemorySegment`-shaped thing — and `byteArrayContents#` works *without pinning*, because no C code will ever dereference it. Pinned allocation becomes a no-op flag. The residue: `addr2Int#`/`int2Addr#` round-trips and code that hashes pointers break or get identity-hash fakes; that's rare and auditable.

SIMD primops (`FloatX4#` etc.): scalarize now, Vector API later (still incubating pending Valhalla). `prefetch*` → no-op. `keepAlive#`/`touch#` → `Reference.reachabilityFence`, which exists for precisely this.

## RTS: concurrency is reimplementable, and you know exactly how

Scheduler: capabilities become carrier threads; Haskell threads are your own green threads multiplexed over them, because you need control Loom doesn't give you — the trampoline bounce is your safe point, and safe points are where you deliver async exceptions, honor masking state, check the preemption flag, and account allocation. Note GHC has the same non-allocating-loop preemption hole (`-fno-omit-yields`); on JVM you can optionally poll a flag on loop back-edges.

The fiddly-but-doable list: MVar with FIFO single-wakeup fairness; `throwTo`'s *synchronous rendezvous* semantics (it blocks until delivered — needs real scheduler cooperation); interruptible operations under `mask`; STM with per-TVar locks, validation, and `retry`/`orElse` wakeup lists (a library-level algorithm — GHC's own implementation is your spec); sparks as a work-stealing deque; `forkOS` as a real thread. None of this is novel; it's a faithful reimplementation of `Schedule.c`/`STM.c` in Java, and arguably *easier* there.

The IO manager is a clean cut: `Handle` sits on the `IODevice`/`RawIO` classes, which were designed to be swapped. Replace `GHC.IO.FD` with an NIO-backed device, the event manager with a `Selector` (or Loom-blocking carrier threads), encodings with `java.nio.charset` instead of iconv. Code that reaches into `GHC.Event` for raw fds breaks; that's a small, weird population.

## GC-adjacent semantics — the first real wall

You inherit JVM GC, which is mostly a gift (ZGC's pauses embarrass even the nonmoving collector, TLAB allocation is competitive with the nursery). But:

**Ephemerons.** GHC's `Weak#` has ephemeron semantics: the value stays alive only while the *key* does, even under key↔value cycles. The JVM famously does not expose ephemerons — `WeakHashMap`'s documented value→key leak *is* this gap. `ForeignPtr` finalizers (key≈value) work fine via `PhantomReference` + reference queues, and that covers most real usage, but `mkWeak` with a value referencing its key will leak. This is a genuine semantic limit with no clean fix; you document it.

**StableName#**: identity-weak map with the iff-same-object equality guarantee — implementable. **StablePtr#**: a global table, trivial. **Compact regions**: shim as ordinary deep copies — semantics preserved, the O(1)-GC and serialization benefits gone. `performGC` is a hint; `GHC.Stats` approximated via MXBeans.

## The ecosystem is the actual limit

You already called it: the C boundary. But it's worth being concrete about how deep the cbits go in "any contemporary Haskell code": `bytestring` (some cbits), `text` ≥2.0 (simdutf, C++ — needs a patched validation path), `hashable`, `zlib`, `network`, `unix`, `process`, `time`, most of cryptography (`crypton`), anything `c2hs`/`hsc2hs`-generated, and every `foreign import capi`. Nothing here is *impossible* — it's a shim campaign: reimplement the cbits of \~30 foundational packages against Java (NIO, `ProcessBuilder`, JCA for crypto, `Deflater` for zlib) and get the patches into a package-set overlay, exactly as GHCJS/ghc-wasm maintain theirs. `foreign import prim` and hand-written Cmm in libraries are the only hard stops. This shim set, not the compiler, is where most of the multi-engineer-year cost lives, and it's a permanent maintenance treadmill against Hackage.

Template Haskell: solved problem shape — a JVM-side iserv (load freshly compiled classes, run splices, marshal over pipes), same as THRunner/wasm-iserv. GHCi actually gets *easier*: per-statement codegen is just defining hidden classes at runtime. `addForeignFilePath` with C sources breaks, obviously. Compiler plugins run in the native frontend, unaffected.

## JVM-specific ceilings

The 64KB method limit will bite on TH-generated and aggressively-inlined STG — you need a splitting pass. Class-per-closure explodes metaspace and startup; `invokedynamic`/hidden classes and merging small closures per module mitigate. Startup time will never be native-GHC-binary fast. Megamorphic apply and the trampoline are the throughput tax. Realistic expectation, judging from Eta and from GHCJS-vs-native numbers: tight unboxed numeric loops reach near parity (longs in locals JIT beautifully — sometimes *better* than GHC's NCG), allocation-heavy lazy code lands around 2–5×, pathological CPS/unknown-call code worse. Valhalla value classes would meaningfully help closures and unboxed tuples if it ever ships.

## The honest tally

Genuinely lost: ephemeron `Weak` semantics under cycles; stable machine addresses (`addr2Int#` identity games); `foreign import prim`/custom Cmm; byte-for-byte RTS tooling (eventlog, `-prof` cost-centre parity — though an explicit stack lets you rebuild both, and JFR gives you something native GHC doesn't have).

Faithful but expensive: async exceptions with AP\_STACK semantics (requires the explicit stack — this is the design decision I'd fight hardest for); laziness (acquire per force); unknown calls; preemption.

Free wins: safe publication via `final`, a world-class GC, `reachabilityFence`, no segfaults (OOB throws), trivially safe `unsafeCoerce#` through a universal supertype, and — counterintuitively — dropping the C FFI *simplifies* `Addr#` into something sane.

So: no showstopper for "compile any contemporary Haskell," provided you accept the ephemeron caveat, the re-shimmed package set, and that the deepest engineering commitment isn't codegen at all — it's a faithful Java reimplementation of `Schedule.c`, `RaiseAsync.c`, and `STM.c` plus an explicit-stack evaluator to hang them on. Eta died of ecosystem drift on a 7.10 fork, not of technical impossibility; tracking GHC head as a proper backend (the JS/WASM pattern) is what would make this version survivable.

Happy to go a level deeper on any of these — the explicit-stack frame layout and its JIT implications, the apply/trampoline codegen scheme, or a concrete triage of the base/text/bytestring shim surface would each be worth their own session.