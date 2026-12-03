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
