The JVM backend (`temurin-jar` on Eclipse Temurin 25 and `graal-jar` on GraalVM 25) compiles Haskell `.hs` modules directly through `MSTG 3.0` into verified `.class` bytecode and deterministic `.jar` executables (`src:native-hs/codegen/ClassFileWriter.hs`, `src:native-hs/codegen/ExecutableJarAssembler.hs`, `src:jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `src:jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`) running on the pure-Java/FFM **`ghcjvm.rts.*`** runtime system.

### 6.1 Explicit Semantic `Fiber` Stack & Bounded Accelerators (`INV-STACK-001..005`)

In stock GHC, the RTS manages an explicit heap-allocated STG stack (`Sp`) so threads can suspend on MVars, capture delimited continuations (`cloneMyStack#`), grow stacks dynamically, and unwind cleanly under asynchronous exceptions. A naive JVM compiler that maps Haskell calls onto the Java call stack breaks all of these and turns Haskell recursion into unrecoverable `StackOverflowError`.

Per `src:docs/adr/0002-explicit-semantic-stack.md` and `src:docs/adr/0012-dispatcher-execution-abi.md`:

- **Explicit `Fiber` Stack (`src:jvm/rts/src/ghcjvm/rts/Fiber.java`, `src:jvm/rts/src/ghcjvm/rts/Dispatcher.java`):** All semantic frames — `ThunkUpdate`, `CatchFrame`, `MaskFrame`, `ApplyFrame`, `AtomicallyFrame`, `PromptFrame`/`CaptureFrame` (`src:jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`), and underflow frames — live on `Fiber`'s explicit stack arrays. At every semantic safe point, zero unique live Haskell state resides exclusively in Java locals or Java call frames (`INV-STACK-003`).
- **Bounded Direct-Call Accelerators (`INV-STACK-004`):** To achieve near-native JIT performance without sacrificing stack safety, eligible functions emit `$direct`, `$sdirect`, and `$jvmDirect` sibling entry points guarded by explicit per-kind Java-frame depth bounds:
  - `$jvmDirect` speculation: `MAX_JVM_DIRECT_DEPTH = 1024` and `JVM_DIRECT_QUANTUM = 4096` (`src:jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`), keeping worker frames under 64 KB on a 1 MB carrier stack.
  - Per-kind `Fiber` direct bounds (`src:jvm/rts/src/ghcjvm/rts/Fiber.java`): `MAX_DIRECT_DEPTH = 24` (same-module direct calls), `MAX_APPLY_DIRECT_DEPTH = 256` (`Apply` direct-IO saturation chains), and `MAX_THUNK_DIRECT_DEPTH = 640` (inline `Thunk` force chains).
  - Direct tail-call budget: `TAIL_BUDGET = 24` default (`-Dghcjvm.codegen.tailBudget`, clamped to `16..32` in `src:jvm/rts/src/ghcjvm/rts/Capability.java`).
  - Whenever depth or fuel expires — or on a lazy thunk / allocation slow path / pending async exception — execution materializes its continuation onto `Fiber` and bounces cleanly to `Dispatcher`'s trampoline loop.

### 6.2 Heap Layout, `VarHandle` + `RtsLock` Thunk Protocol & `L4` Revert (`ADR-0013`)

Instead of generating a Java class per Haskell constructor (which explodes Metaspace and kills JIT inlining), `ghcjvm.rts.*` uses compact, sealed generic heap carriers:

- **Generic `Con.*` Carriers (`src:jvm/rts/src/ghcjvm/rts/Con.java`):** `Con.W1`, `Con.W2`, `Con.R1`, `Con.R2`, `Con.W1R1`, plus array fallback (`[Design Target: 16–24 B under -XX:+UseCompactObjectHeaders]`), paired with a shared static `Info` descriptor (`src:jvm/rts/src/ghcjvm/rts/Info.java`) carrying constructor tag, layout metadata, and zero-per-object `lexicalCostCenterId`.
- **`ADR-0013` Thunk & Blackhole Protocol (`src:jvm/rts/src/ghcjvm/rts/Thunk.java`, `src:jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `src:docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`):** Every multi-entry `Thunk` transitions through three explicit states — **`UNEVALUATED = 0` -> `BLACKHOLE = 1` -> `INDIRECTION = 2`** — governed by **`ADR-0013` laws `L1–L5` (`L6` optional)**:
  - **Lock-free uncontended claim & fast publish:** Entering an `UNEVALUATED` thunk claims it with a single `VarHandle` CAS (installing the owning `Fiber`), and uncontended publish completes via a single `setRelease` CAS while the slot still holds the bare claiming `Fiber` (structurally proving zero waiters exist), clearing captured free variables to prevent space leaks.
  - **`RtsLock`-serialized contended slow path:** On contention, a `ContendedBlackhole` is installed lazily and every waiter-affecting mutation (slow-path publish, waiter link/unlink, waiter drain, and revert) runs under `RtsLock.LOCK` so a publish can never orphan a concurrently parked waiter (`INV-RTS-004`, zero lost wakeups). Contending `Fiber`s park through `Fiber.park` (`WaitEdge.Kind.BLACK_HOLE`), never `LockSupport.park` on carrier threads (`INV-RTS-001`); self-reentry raises deterministic `<<loop>>`.
  - **Token-checked owner-death revert (`L4`):** When an asynchronous `throwTo` unwinds the evaluating `Fiber`, `ADR-0013` `L4` performs a token-checked revert under `RtsLock` back to `UNEVALUATED` and wakes parked waiters to re-enter (`INV-RTS-002`).
- **RTS-Owned CAFs (`src:jvm/rts/src/ghcjvm/rts/CafRegistry.java`):** Constant Applicative Forms are registered and updated by the RTS (`INV-RTS-003`), never via JVM `<clinit>`, eliminating sticky `ExceptionInInitializerError` poisoning if a CAF throws.

### 6.3 Explicit `Fiber` Stack, `Thunk` JMM & Hidden-Class State Architecture

{{SVG:jvm-fiber-thunk}}

### 6.4 Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation (`ADR-0031`)

For `ghcd --eval-cas`, REPL/eval lenses, and incremental verification, `src:jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `src:jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, and `src:jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java` implement `src:docs/adr/0031-cas-condy-hidden-class-linking.md`:

1. Every candidate SCC `.class` passes `src:jvm/rts/src/ghcjvm/rts/Loader.java` (`Loader.check`) deterministic bytecode verification and sandbox allowlist checks before loading (`ADR-0012 §1a`, `INV-COMP-005`, `INV-HEAP-005`).
2. Verified bytes are defined via `lookup.defineHiddenClassWithClassData(bytes, casClassData, false)` (`initialize = false`, **omitting `ClassOption.STRONG`**).
3. Cross-SCC calls bind through `CONSTANT_Dynamic` (`CasLinkBootstrap`), allowing HotSpot C2 and Graal JIT to constant-fold direct calls across content-addressed SCCs at full compiled speed while discarded candidate classes unload automatically under GC with zero Metaspace growth.

### 6.5 Standard JDK 25 FFM Native Boundary & Nix-Only Provisioning (`INV-FFI-001..004`)

Per `src:docs/adr/0005-native-ffi-profile-through-standard-ffm.md`, ordinary C FFI uses standard JDK 25 Foreign Function & Memory (`java.lang.foreign`) via `src:jvm/rts/src/ghcjvm/rts/NativeBootstrap.java` and `src:jvm/rts/src/ghcjvm/rts/NativeSegment.java` — zero JNI or `sun.misc.Unsafe` on ordinary downcalls/upcalls. Every native pointer carries an explicit owner/lifetime classification (use-after-close fails deterministically), callbacks register semantic roots and bound-thread state (`INV-FFI-002`), and private GHC RTS headers / `foreign import prim` / Cmm are explicitly classified rather than silently treated as ordinary C FFI (`INV-FFI-003`).

Under `INV-FFI-004`, all native C/C++ libraries (`zlib`, `gmp`, `libffi`, `sqlite`, and `cardano-node`'s `blst`, `secp256k1`, and VRF `libsodium` from `input-output-hk/iohk-nix` `iohkNix.overlays.crypto`) are provisioned exclusively via pinned Nix flakes (`src:flake.nix`), never ad-hoc system/Homebrew installs.

### 6.6 Stock GHC Cmm/RTS vs `ghc-ng` JVM Runtime + Temurin 25 vs GraalVM 25

{{LIVE_JVM_JIT_COMPARISON}}
