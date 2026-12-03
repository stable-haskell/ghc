# Prior Art: Systems & Functional Compilers Targeting Managed VMs (JVM / CLR / Wasm)

Notes on notable external compiler backends targeting the JVM and other managed runtimes, tracked for architectural comparison and ideas (memory models, unwinding, bytecode layout, interop, and verification).

## Rust → JVM Compilers

### Direct `rustc` Codegen Backends
- **[`IntegralPilot/rustc_codegen_jvm`](https://github.com/IntegralPilot/rustc_codegen_jvm)** — The primary direct Rust-to-JVM bytecode compiler backend for `rustc`:
  - Hooks into `rustc`'s codegen backend interface (like `rustc_codegen_cranelift` / `rustc_codegen_gcc` / `rustc_codegen_clr`) to emit `.class` files and runnable `.jar` archives directly (Java 8+ target, plus legacy JVM modes).
  - Implements a **virtual MMU / heap-simulation layer** on the JVM to support raw pointer arithmetic, `unsafe`, unions, and `transmute`, while mapping Rust structs/enums/control flow and stdlib subsystems (`std::thread`, `std::net`, `async/await`, unwinding, allocations) onto the JVM.
  - Passes a large share of upstream Rust/stdlib tests and explores idiomatic Rust↔Java/Kotlin interop without JNI.
  - *Contrast with `jvm-ghc` (`INV-HEAP-001`..`004`):* `rustc_codegen_jvm` must simulate linear memory (virtual MMU) for Rust's raw pointers, whereas `jvm-ghc` keeps ordinary JVM objects for the Haskell heap and an explicit Haskell stack (`INV-STACK-001`..`005`) while using JDK 25 FFM (`INV-FFI-001`) for native/C boundaries.

### Indirect Rust → JVM Pipelines
- **Rust → WebAssembly → JVM bytecode (`Chicory` + `wasm2class`):**
  - Compile Rust via standard `wasm32-unknown-unknown` / `wasm32-wasip1`, then run on the JVM with **[Chicory](https://github.com/dylibso/chicory)** (pure-Java zero-JNI Wasm runtime) or AOT-compile `.wasm` into `.class` files via **`wasm2class`** (`wasm2class-gradle-plugin`) so HotSpot C2/Graal JIT-compiles the resulting JVM bytecode.
- **Rust → LLVM bitcode / Wasm → GraalVM (`Sulong` / `GraalWasm`):**
  - GraalVM's LLVM runtime (`lli` / Sulong) executes LLVM bitcode on Truffle/Graal; **GraalWasm** executes Rust-compiled Wasm binaries with Truffle JIT optimization.
- **Historical / experimental LLVM-to-JVM & MIR-to-JVM efforts:**
  - `lljvm` / `nestedvm` (historical LLVM/MIPS-to-JVM bytecode translators) and smaller educational MIR/Rust-to-JVM experiments, none of which approached stdlib coverage on par with `rustc_codegen_jvm`.

## Related Managed-VM Codegen Backends (Non-JVM)
- **`FractalFir/rustc_codegen_clr`** — Direct `rustc` codegen backend targeting .NET CIL (CoreCLR / Mono), closely analogous in architecture to `rustc_codegen_jvm` and relevant to our `mstg-multibackend` CoreCLR (`mb-dotnet`) work.

## Published Performance Reference Points
- **`rustc_codegen_jvm`:** Rewriting JVM `StackMapTable` generation natively (replacing external `r8` invocations) yielded a **~37× compile-time speedup** (`< 1s` per test) and **0.5×–0.7× native Rust cold build times** (bypassing LLVM). No standardized full-suite native-vs-JVM runtime benchmark table is published yet; runtime perf trades virtual-MMU overhead on raw pointers against C2 JIT optimization and early GC release via MIR `StorageDead`.
- **Rust → Wasm → JVM (JMH steady-state, Rust JPEG decoder on `wasm32-wasip1`, native Wasmtime via FFM = `1.00×`):**
  - Wasmtime (FFM): **`1.00×`** · GraalWasm (Truffle JIT): **`~1.30×`** · Wasmtime4j (JNI): **`~1.40×`** · Chicory (Cranelift SPI): **`~1.75×`** · Chicory AOT (`wasm2class` → `.class`): **`~9.44×`** · GraalWasm (interpreter): **`~71.8×`** · Chicory (pure interpreter): **`~248×`**.
- **`rustc_codegen_clr`:** Correctness/interop-first today; CPU-bound code runs slower than LLVM-compiled native Rust due to conservative CIL lowering and .NET exception-based unwinding emulation.

## Concrete Engineering Takeaways for `jvm-ghc`

### Active `alpha.1` (`perf-parity-100pct` & `mstg-multibackend`)
1. **Eager slot nulling from STG/MSTG liveness (`StorageDead` analog):** Emit `aconst_null; astore <slot>` on last use of references in long-lived loops / before safe points and eagerly null popped `Fiber.refStack` slots so HotSpot's OopMap never retains dead Haskell thunks/CAFs.
2. **Systematic HotSpot C2 bytecode-shape profiling (`-XX:+PrintInlining` / `FreqInlineSize`):** Profile C2 inlining bailouts on remaining `> 2×` warm cells (`bernoulli`, `bignum-arith-show`, `exception-catch-unwind`, `stm-contended-bank`, `wheel-sieve1`) and split cold slow-paths into separate `static` helpers so hot blocks stay below C2's `325`-byte `FreqInlineSize` threshold (`INV-QUAL-006` general).
3. **First-class CLR `struct` value types (`mb-dotnet`):** Lower unboxed tuples (`(# a, b #)`), multi-value returns, and small strict constructors to zero-allocation .NET `struct`s / `ref` returns / `Span<T>`.

### Post-`alpha.1` (`alpha.2` / `alpha.3`)
4. **Native in-process Haskell `StackMapTable` emission (`alpha.2`, Goal 0037 `INV-COMP-007`):** Emit JVM `StackMapTable` frames directly from MSTG CFG register `Rep`s inside `GHC.Driver.Backend.JVM` with zero external Java/Class-File-API subprocess — targeting compile times faster than native NCG/LLVM.
5. **Scoped virtual `Addr#` table for the pure-JVM profile only (`alpha.2`):** Keep ordinary JVM objects for the Haskell heap (`INV-HEAP-001`, avoiding `~9.4×` linear-memory emulation), while offering a scoped virtual `Addr#` → `byte[]` slice table strictly in the pure-JVM profile (`INV-COMP-003`) so `Storable`/`Ptr`/`alloca`/`bytestring` work with zero FFM/JNI.
6. **Zero-native-dependency pure-JVM `.jar` distribution (`alpha.2`):** Keep the pure-JVM `.jar` output profile strictly single-JAR / zero-`.so`/`.dylib` for frictionless Java/Kotlin/Android/sandbox adoption.
