The JVM backend (`temurin-jar` on Eclipse Temurin 25 and `graal-jar` on GraalVM 25) compiles Haskell `.hs` modules directly through `MSTG 3.0` into verified `.class` bytecode and deterministic `.jar` executables running on the pure-Java/FFM **`ghcjvm.rts.*`** runtime system.[^1]

### 6.1 Explicit Semantic `Fiber` Stack & Bounded Accelerators

In stock GHC, the RTS manages an explicit heap-allocated STG stack (`Sp`) so threads can suspend on MVars, capture delimited continuations (`cloneMyStack#`), grow stacks dynamically, and unwind cleanly under asynchronous exceptions. Mapping Haskell calls directly onto the Java call stack breaks all of these and turns Haskell recursion into unrecoverable `StackOverflowError`.

Instead, `ghc-ng` separates semantic control flow from host call frames[^2]:

- **Explicit `Fiber` Stack:** All semantic frames — `ThunkUpdate`, `CatchFrame`, `MaskFrame`, `ApplyFrame`, `AtomicallyFrame`, `PromptFrame`/`CaptureFrame`, and underflow frames — live on `Fiber`'s explicit stack arrays. At every semantic safe point, zero unique live Haskell state resides exclusively in Java locals or Java call frames.
- **Bounded Direct-Call Accelerators:** Eligible functions emit `$direct`, `$sdirect`, and `$jvmDirect` sibling entry points guarded by explicit per-kind Java-frame depth bounds:
  - `$jvmDirect` speculation: `MAX_JVM_DIRECT_DEPTH = 1024` and `JVM_DIRECT_QUANTUM = 4096` (`JvmDirectSupport`), keeping worker frames under 64 KB on a 1 MB carrier stack.
  - Per-kind `Fiber` direct bounds: `MAX_DIRECT_DEPTH = 24` (same-module direct calls), `MAX_APPLY_DIRECT_DEPTH = 256` (`Apply` direct-IO saturation chains), and `MAX_THUNK_DIRECT_DEPTH = 640` (inline `Thunk` force chains).
  - Direct tail-call budget: `TAIL_BUDGET = 24` default (`-Dghcjvm.codegen.tailBudget`, clamped to `16..32` in `Capability`).
  - Whenever depth or fuel expires — or on a lazy thunk, allocation slow path, or pending async exception — execution materializes its continuation onto `Fiber` and bounces cleanly to `Dispatcher`'s trampoline loop.

### 6.2 Heap Layout, `VarHandle` + `RtsLock` Thunk Protocol & `L4` Revert

Instead of generating a Java class per Haskell constructor (which explodes Metaspace and hurts JIT inlining), `ghcjvm.rts.*` uses compact, sealed generic heap carriers[^3]:

- **Generic `Con.*` Carriers:** `Con.W1`, `Con.W2`, `Con.R1`, `Con.R2`, `Con.W1R1`, plus array fallback (`[Design Target: 16–24 B under -XX:+UseCompactObjectHeaders]`), paired with a shared static `Info` descriptor carrying constructor tag, layout metadata, and zero-per-object `lexicalCostCenterId`.
- **Thunk & Blackhole Protocol (`ADR-0013` laws `L1–L5`, `L6` optional):** Every multi-entry `Thunk` transitions through three explicit states — **`UNEVALUATED = 0` -> `BLACKHOLE = 1` -> `INDIRECTION = 2`**:
  - **Lock-free uncontended claim & fast publish:** Entering an `UNEVALUATED` thunk claims it with a single `VarHandle` CAS (installing the owning `Fiber`), and uncontended publish completes via a single `setRelease` CAS while the slot still holds the bare claiming `Fiber` (structurally proving zero waiters exist), clearing captured free variables to prevent space leaks.
  - **`RtsLock`-serialized contended slow path:** On contention, a `ContendedBlackhole` is installed lazily and every waiter-affecting mutation (slow-path publish, waiter link/unlink, waiter drain, and revert) runs under `RtsLock.LOCK` so a publish can never orphan a concurrently parked waiter (zero lost wakeups). Contending `Fiber`s park through `Fiber.park` (`WaitEdge.Kind.BLACK_HOLE`), never `LockSupport.park` on carrier threads; self-reentry raises deterministic `<<loop>>`.
  - **Token-checked owner-death revert (`L4`):** When an asynchronous `throwTo` unwinds the evaluating `Fiber`, `L4` performs a token-checked revert under `RtsLock` back to `UNEVALUATED` and wakes parked waiters to re-enter.
- **RTS-Owned CAFs:** Constant Applicative Forms are registered and updated by `CafRegistry`, never via JVM `<clinit>`, eliminating sticky `ExceptionInInitializerError` poisoning if a CAF throws.

### 6.3 Explicit `Fiber` Stack, `Thunk` JMM & Hidden-Class State Architecture

{{SVG:jvm-fiber-thunk}}

### 6.4 Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation

For `ghcd --eval-cas`, REPL/eval lenses, and incremental verification, `CasHiddenLoader`, `CasLinkBootstrap`, and `CasHotEvalWorker` load transient SCCs without Metaspace leaks[^4]:

1. Every candidate SCC `.class` passes `Loader.check` deterministic bytecode verification and sandbox allowlist checks before loading.
2. Verified bytes are defined via `lookup.defineHiddenClassWithClassData(bytes, casClassData, false)` (`initialize = false`, **omitting `ClassOption.STRONG`**).
3. Cross-SCC calls bind through `CONSTANT_Dynamic` (`CasLinkBootstrap`), allowing HotSpot C2 and Graal JIT to constant-fold direct calls across content-addressed SCCs at full compiled speed while discarded candidate classes unload automatically under GC.

### 6.5 Standard JDK 25 FFM Native Boundary & Nix-Only Provisioning

Ordinary C FFI uses standard JDK 25 Foreign Function & Memory (`java.lang.foreign`) via `NativeBootstrap` and `NativeSegment` — zero JNI or `sun.misc.Unsafe` on ordinary downcalls/upcalls.[^5] Every native pointer carries an explicit owner/lifetime classification (use-after-close fails deterministically), callbacks register semantic roots and bound-thread state, and private GHC RTS headers, `foreign import prim`, and Cmm are classified explicitly rather than treated as ordinary C FFI.

All native C/C++ libraries (`zlib`, `gmp`, `libffi`, `sqlite`, and `cardano-node`'s `blst`, `secp256k1`, and VRF `libsodium` from `input-output-hk/iohk-nix` `iohkNix.overlays.crypto`) are provisioned exclusively via the pinned [Nix flake](flake.nix)[^5], never ad-hoc system or Homebrew installs.

### 6.6 Stock GHC Cmm/RTS vs. `ghc-ng` JVM Runtime + Temurin 25 vs. GraalVM 25

{{LIVE_JVM_JIT_COMPARISON}}

[^1]: Pure-Haskell & JDK 25 bytecode emitters: `src:native-hs/codegen/ClassFileWriter.hs`, `src:native-hs/codegen/ExecutableJarAssembler.hs`, `src:jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `src:jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`.
[^2]: Explicit `Fiber` stack, dispatcher ABI, and direct-call bounds (ADR-0002, ADR-0012): `src:jvm/rts/src/ghcjvm/rts/Fiber.java`, `src:jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`, `src:jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `src:jvm/rts/src/ghcjvm/rts/Capability.java`, `src:jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`, `src:docs/adr/0002-explicit-semantic-stack.md`, `src:docs/adr/0012-dispatcher-execution-abi.md`.
[^3]: Generic carriers, `VarHandle`/`RtsLock` thunk protocol, and CAF registry (ADR-0013): `src:jvm/rts/src/ghcjvm/rts/Con.java`, `src:jvm/rts/src/ghcjvm/rts/Info.java`, `src:jvm/rts/src/ghcjvm/rts/Thunk.java`, `src:jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `src:jvm/rts/src/ghcjvm/rts/CafRegistry.java`, `src:docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`.
[^4]: Weak hidden-class CAS linking & bytecode verifier (ADR-0031): `src:jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `src:jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, `src:jvm/rts/src/ghcjvm/rts/Loader.java`, `src:jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java`, `src:docs/adr/0031-cas-condy-hidden-class-linking.md`.
[^5]: Standard JDK 25 FFM boundary & Nix flake provisioning (ADR-0005): `src:jvm/rts/src/ghcjvm/rts/NativeBootstrap.java`, `src:jvm/rts/src/ghcjvm/rts/NativeSegment.java`, `src:docs/adr/0005-native-ffi-profile-through-standard-ffm.md`, `src:flake.nix`.
