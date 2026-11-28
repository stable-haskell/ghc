The JVM backend (`temurin-jar` on Eclipse Temurin 25 and `graal-jar` on GraalVM 25) compiles Haskell `.hs` modules directly through `MSTG 3.0` into verified `.class` bytecode and deterministic `.jar` executables (`src:native-hs/codegen/ClassFileWriter.hs`, `src:native-hs/codegen/ExecutableJarAssembler.hs`, `src:jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `src:jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`) running on the pure-Java/FFM **`ghcjvm.rts.*`** runtime system.

### 6.1 Explicit Semantic `Fiber` Stack & Bounded Accelerators (`INV-STACK-001..005`)

In stock GHC, the RTS manages an explicit heap-allocated STG stack (`Sp`) so threads can suspend on MVars, capture delimited continuations (`cloneMyStack#`), grow stacks dynamically, and unwind cleanly under asynchronous exceptions. A naive JVM compiler that maps Haskell calls onto the Java call stack breaks all of these and turns Haskell recursion into unrecoverable `StackOverflowError`.

Per `src:docs/adr/0002-explicit-semantic-stack.md` and `src:docs/adr/0012-dispatcher-execution-abi.md`:

- **Explicit `Fiber` Stack (`src:jvm/rts/src/ghcjvm/rts/Fiber.java`, `src:jvm/rts/src/ghcjvm/rts/Dispatcher.java`):** All semantic frames — `ThunkUpdate`, `CatchFrame`, `MaskFrame`, `ApplyFrame`, `AtomicallyFrame`, `PromptFrame`/`CaptureFrame` (`src:jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`), and underflow frames — live on `Fiber`'s explicit stack arrays. At every semantic safe point, zero unique live Haskell state resides exclusively in Java locals or Java call frames (`INV-STACK-003`).
- **Bounded Direct-Call Accelerators (`INV-STACK-004`):** To achieve near-native JIT performance without sacrificing stack safety, eligible functions emit `$direct`, `$sdirect`, and `$jvmDirect` sibling entry points that execute directly on the JVM stack up to a strict static/dynamic bound (`MAX_JVM_DIRECT_DEPTH = 64` and `Capability.tailBudget` in `src:jvm/rts/src/ghcjvm/rts/Capability.java`). When depth or fuel expires, or on a lazy thunk / allocation slow path / pending async exception, execution materializes its continuation onto `Fiber` and bounces cleanly to `Dispatcher`'s trampoline loop.

### 6.2 Heap Layout, Lock-Free `VarHandle` Thunks & `throwTo` Revert (`ADR-0013`)

Instead of generating a Java class per Haskell constructor (which explodes Metaspace and kills JIT inlining), `ghcjvm.rts.*` uses compact, sealed generic heap carriers:

- **Generic `Con.*` Carriers (`src:jvm/rts/src/ghcjvm/rts/Con.java`):** `Con.W1`, `Con.W2`, `Con.R1`, `Con.R2`, `Con.W1R1`, plus array fallback (16–24 B under `-XX:+UseCompactObjectHeaders`), paired with a shared static `Info` descriptor (`src:jvm/rts/src/ghcjvm/rts/Info.java`) carrying constructor tag, layout metadata, and zero-per-object `lexicalCostCenterId`.
- **Lock-Free `VarHandle` Thunk/Blackhole Protocol (`src:jvm/rts/src/ghcjvm/rts/Thunk.java`, `src:jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `src:docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`):** Every multi-entry `Thunk` transitions atomically via `VarHandle` (`L1–L6` JMM ordering): `UNENTERED -> BLACKHOLE(ownerFiber)` on entry (publishing owner confinement), parking contending `Fiber`s on the RTS waiter queue (never `LockSupport.park` on carrier threads, preserving `INV-RTS-001`), detecting self-reentry as deterministic `<<loop>>`, publishing the evaluated WHNF via `setRelease` + clearing free variables to prevent space leaks, and **reverting the blackhole cleanly back to `UNENTERED`** when an asynchronous `throwTo` unwinds the evaluating `Fiber` (`INV-RTS-002`).
- **RTS-Owned CAFs (`src:jvm/rts/src/ghcjvm/rts/CafRegistry.java`):** Constant Applicative Forms are registered and updated by the RTS (`INV-RTS-003`), never via JVM `<clinit>`, eliminating sticky `ExceptionInInitializerError` poisoning if a CAF throws.

### 6.3 Explicit `Fiber` Stack, `Thunk` JMM & Hidden-Class State Architecture

{{SVG:jvm-fiber-thunk}}

### 6.4 Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation (`ADR-0031`)

For `ghcd --eval-cas`, REPL/eval lenses, and incremental verification, `src:jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `src:jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, and `src:jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java` implement `src:docs/adr/0031-cas-condy-hidden-class-linking.md`:

1. Every candidate SCC `.class` passes `src:jvm/rts/src/ghcjvm/rts/Loader.java` (`Loader.check`) deterministic bytecode verification and sandbox allowlist checks before loading (`ADR-0012 §1a`, `INV-COMP-005`, `INV-HEAP-005`).
2. Verified bytes are loaded via `MethodHandles.Lookup.defineHiddenClassWithClassData(bytes, verifiedDeps, true)` **omitting `ClassOption.STRONG`**.
3. Cross-SCC calls bind through `CONSTANT_Dynamic` (`CasLinkBootstrap`), allowing HotSpot C2 and Graal JIT to constant-fold direct calls across content-addressed SCCs at full compiled speed while discarded candidate classes unload automatically under GC with zero Metaspace growth.

### 6.5 Standard JDK 25 FFM Native Boundary & Nix-Only Provisioning (`INV-FFI-001..004`)

Per `src:docs/adr/0005-native-ffi-profile-through-standard-ffm.md`, ordinary C FFI uses standard JDK 25 Foreign Function & Memory (`java.lang.foreign`) via `src:jvm/rts/src/ghcjvm/rts/NativeBootstrap.java` and `src:jvm/rts/src/ghcjvm/rts/NativeSegment.java` — zero JNI or `sun.misc.Unsafe` on ordinary downcalls/upcalls. Every native pointer carries an explicit owner/lifetime classification (use-after-close fails deterministically), callbacks register semantic roots and bound-thread state (`INV-FFI-002`), and private GHC RTS headers / `foreign import prim` / Cmm are explicitly classified rather than silently treated as ordinary C FFI (`INV-FFI-003`).

Under `INV-FFI-004`, all native C/C++ libraries (`zlib`, `gmp`, `libffi`, `sqlite`, and `cardano-node`'s `blst`, `secp256k1`, and VRF `libsodium` from `input-output-hk/iohk-nix` `iohkNix.overlays.crypto`) are provisioned exclusively via pinned Nix flakes (`src:flake.nix`), never ad-hoc system/Homebrew installs.

### 6.6 Stock GHC Cmm/RTS vs `ghc-ng` JVM Runtime + Temurin 25 vs GraalVM 25

| Dimension | Stock GHC 9.14 (Native Cmm/RTS) | `ghc-ng` JVM (`temurin-jar` / `graal-jar`) |
|---|---|---|
| **Physical Heap & GC** | Custom generational copying/non-moving C RTS GC (`Hp` bump nursery) | Host JVM GC (G1/ZGC/Generational) + RTS semantic reachability (`ADR-0019`) |
| **Haskell Stack** | Heap-allocated `StgTSO` stack (`Sp`) | Explicit `Fiber` stack + bounded `$jvmDirect` (`MAX_JVM_DIRECT_DEPTH=64`) |
| **Concurrency** | M:N green threads (`Capability` + `StgTSO`) | M:N RTS `Fiber`s on `Capability`s (`INV-RTS-001`, zero `Thread.interrupt` semantics) |
| **Native Interop** | Direct C ABI / `libffi` | Standard JDK 25 FFM (`Linker`/`MemorySegment`) + Nix-flake libraries (`INV-FFI-004`) |
| **JIT Tier Comparison** | Ahead-of-time NCG (`-fasm`) / LLVM | **Temurin 25 (HotSpot C2):** `1.46×` Tier 1–3 warm geomean (`0.72×` Tier 1), `11.00×` NoFib norm; **GraalVM 25:** `1.47×` Tier 1–3 warm geomean, `13.62×` NoFib norm (Post-Wave 43, `src:docs/reports/perf-history.json`) |
