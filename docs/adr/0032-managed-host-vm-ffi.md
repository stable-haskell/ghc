<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0032 — Unified Managed Host-VM FFI (`foreign import jvm`, `foreign import dotnet`, `foreign import javascript`)

- **Status:** Accepted
- **Date:** 2026-11-23
- **Amends:** `INV-COMP-005` scope boundary (*"Java interop is out of scope until a later explicit goal"* — explicitly authorized as a dedicated multi-backend goal while keeping internal `Closure` objects strictly runtime-private); extends [`0012-classfile-sandboxing.md`](0012-classfile-sandboxing.md) and [`0019-ffi-ffm-capabilities.md`](0019-ffi-ffm-capabilities.md)
- **Preserves:** `INV-COMP-005` (runtime-private `Closure` hierarchy), `INV-COMP-006` (zero Python), `INV-STACK-001..005` (explicit Haskell stack & safe points), `INV-RTS-001..004` (RTS-owned fibers/capabilities/CAFs/JMM), `INV-HEAP-002` (semantic vs non-semantic reachability), and `INV-HEAP-005` (registered roots/handles; zero raw `Closure` escape)

## Context

`jvm-ghc` now compiles Haskell through `MSTG 3.0` (`GHC.StgToMstg`) to three garbage-collected host virtual machines alongside native targets:

1. **JVM (`jvm-unknown-java25-ghc`):** Temurin 25 / GraalVM 25 (`ClassFile v69`).
2. **`.NET` CLR (`clr-unknown-net10-ghc` / `clr-unknown-net10-aot-ghc`):** CoreCLR `.NET 10` / NativeAOT (`ECMA-335` PE32/CIL).
3. **WebAssembly 3.0 GC (`wasm32-wasi-wasmgc-ghc` / `wasm32-js-wasmgc-ghc`):** V8 / Node.js 24+ / Wasmtime 47+.

Native C FFI (`foreign import ccall`) is already supported via JDK 25 FFM (`MallocOps.java`) and `.NET 10` P/Invoke (`[SuppressGCTransition]` / `[UnmanagedCallersOnly]` in `CilDllWriter.hs`), and Cabal host-source bundling already exists (`CabalJvmSources.hs`, `CabalClrSources.hs`). However, direct **managed host-object interop** (`Haskell ↔ Java`, `Haskell ↔ .NET`, `Haskell ↔ JavaScript`) was intentionally deferred under `INV-COMP-005` until an explicit architectural design ensured:

- Raw Haskell `Closure` / `Thunk` / `Pap` / `Con` / `Fiber` references **never** escape into arbitrary Java, C#, or JavaScript code (`INV-HEAP-005`, `INV-COMP-005`).
- Host object references inside Haskell closures require **zero side handle tables or finalizer plumbing**, exploiting the shared host garbage collector.
- Default guest bytecode sandboxing (`Loader.check`, `PeCliVerifier`, `WasmGcVerifier`) remains **100% fail-closed** unless host interop is explicitly authorized.

## Decision

### 1. Asymmetric Two-Direction Object Boundary (`HostRef` Inward, Registered `HsHandle` Outward)

All three managed targets enforce the exact same two-direction invariant across the Haskell ↔ Host boundary:

1. **Direction A — Host Object → Haskell (`HostRef`, Zero Handle Table):**
   - Host VM objects enter Haskell wrapped in a dedicated, final, runtime-owned box:
     - **JVM:** `HostRef` (`final Object target`) surfacing in Haskell as `JObject (sym :: Symbol)` / `Object# tag`.
     - **`.NET` CLR:** `ClrHostRef` (`initonly object Target`) surfacing in Haskell as `ClrObject (sym :: Symbol)`.
     - **WasmGC:** `(ref null extern)` (`0x6F` `HT_Extern`) / `any.convert_extern` (`0xFB 0x1A`) surfacing in Haskell as `JSVal`.
   - **Zero side tables:** Because Haskell closures and host objects reside on the same managed GC heap, `HostRef` holds a direct GC-traced reference. Cross-heap reference graphs (and reference cycles when paired with weak/disposable host listeners) are traced natively by HotSpot/Graal, CoreCLR, and V8 without integer slot tables.
   - **`INV-HEAP-002` Reachability Classification:** `WeakTrace` (JVM) and `DependentHandle` reachability tracing (CLR) classify `HostRef.target` as a **non-Haskell-semantic foreign payload** (analogous to `ByteArray#` backing arrays), never traversing arbitrary Java/`.NET` object fields during Haskell `Weak#` key reachability scans.

2. **Direction B — Haskell Closure → Host (`HsHandle<T>`, Registered Root per `INV-HEAP-005`):**
   - **Unconditional `INV-HEAP-005` Prohibition:** Internal Haskell runtime types (`Closure`, `Thunk`, `Pap`, `Con`, `Fiber`, `Info`) are **never** valid parameter or return types on any host method descriptor, field signature, constructor, or exported stub. Both the `MSTG 3.0` host-FFI verifier and target bytecode verifiers reject any signature mentioning runtime-private closure types fail-closed.
   - **Registered Root Handle:** When Haskell exports a function or value to Java (`foreign export jvm`), `.NET` (`foreign export dotnet`), or JS (`foreign export javascript`), the runtime allocates an opaque **`HsHandle`** (`AutoCloseable` on JVM, `IDisposable` on `.NET`) holding an `int64` root ID in an RTS-owned concurrent root table (`ConcurrentHashMap<Long, Closure>` / `GCHandle`-backed registry), never exposing the `Closure` reference itself.
   - **Typed Host Entry Trampoline:** Invoking an exported method on `HsHandle` (or generated typed host adapter class):
     1. Looks up the live `Closure` inside the RTS root table (failing cleanly with `IllegalStateException` / `ObjectDisposedException` if `close()`/`Dispose()` was already called);
     2. Acquires an RTS `Capability` and runs on an explicit Haskell `Fiber` (`INV-STACK-001..005`, `INV-RTS-001..002`), never using the Java/CLR call stack as the Haskell evaluation stack;
     3. Marshals host arguments (`primitives`, `String`, or `HostRef`) into Haskell boxes, forces evaluation to WHNF/normal form, converts any uncaught Haskell exception into a structured `HaskellRuntimeException` without corrupting CAF or blackhole state (`INV-RTS-002..003`), and returns only marshaled primitives or unwrapped `HostRef.target` objects.

### 2. Unified `MSTG 3.0` Host-Interop Operations & Calling Modes

`MSTG 3.0` introduces target-neutral host interop primitives lowered uniformly by `MstgToJvmHostFfi`, `MstgToCilHostFfi`, and `MstgToWasmGcJsFfi`:

- **Operations:**
  - `MHostNew classDesc argTys` — construct host instance (`new + invokespecial <init>` on JVM; `newobj` on CLR; `new C(...)` import thunk on WasmGC/JS).
  - `MHostCallStatic ownerDesc memberName sig safety` — static method invocation (`invokestatic` on JVM; `call` on CLR; module function import on WasmGC/JS).
  - `MHostCallVirtual ownerDesc memberName sig safety` / `MHostCallInterface ...` — virtual or interface dispatch (`invokevirtual` / `invokeinterface` on JVM; `callvirt` on CLR; receiver snippet `$1.m(...)` on WasmGC/JS).
  - `MHostGetField` / `MHostSetField` — static and instance field access (`getfield`/`putfield`/`getstatic`/`putstatic` on JVM; `ldfld`/`stfld`/`ldsfld`/`stsfld` on CLR; property getter/setter import on WasmGC/JS).
  - `MHostNull` / `MHostIsNull` / `MHostCast` — explicit nullability and checked narrowings (`Maybe (JObject c)` / `Maybe (ClrObject c)` at the safe high-level surface).
  - `MHostExportHandle exportSpec` — register a Haskell closure behind `HsHandle` and emit a typed host wrapper class/method.

- **Three Calling Safety Modes (`INV-STACK-003`, `INV-RTS-001..002`):**
  1. **`unsafe`:** Fast-path inline call inside `$jvmDirect` / `$clrDirect` / WasmGC direct import for non-blocking, non-callback leaf operations (e.g., `Math.fma`, `StringBuilder.append`, `Utf8.IsValid`). Must not block or re-enter Haskell.
  2. **`safe`:** Saves all live Haskell state to the explicit `Fiber` stack (`INV-STACK-003`), releases the `Capability` (`enterSafeForeignCall` / `leaveSafeForeignCall`) before invoking blocking host I/O, catches any host `Throwable` / `System.Exception` / JS `Error` (except fatal JVM `VirtualMachineError` / CLR `StackOverflowException`), wraps it in `HostException HostRef` for standard Haskell `catch`, and re-acquires a `Capability` on return.
  3. **`async`:** Awaits `java.util.concurrent.CompletableFuture<T>` (JVM), `System.Threading.Tasks.Task<T>` (`.NET`), or `Promise<T>` (WasmGC JSPI `WebAssembly.Suspending` or explicit `Fiber` continuation parking) by attaching a non-blocking completion callback (`whenComplete` / `ContinueWith` / `.then`) that parks the Haskell `Fiber` (`0` OS threads blocked!) and re-schedules it onto a `Capability` run-queue when settled.

### 3. Default-Closed Capability Sandboxing (`-fallow-java-ffi`, `-fallow-clr-ffi`, `-fallow-js-ffi`)

Host-VM interop is **strictly opt-in** at both compile time and load time:

- **Default (`fail-closed`):** Without `-fallow-java-ffi` / `-fallow-clr-ffi`, the compiler rejects `foreign import jvm` / `foreign import dotnet` at compile time, `Loader.check` enforces `JAVA_ALLOWLIST` + `RTS_ALLOWLIST` (`ADR 0012`), and `PeCliVerifier` enforces the minimal 4-assembly core runtime allowlist (`System.Runtime`, `System.Console`, `System.Runtime.Numerics`, `mscorlib`).
- **Authorized Host-FFI Mode:**
  - Compiling with `-fallow-java-ffi` or `-fallow-clr-ffi` emits an audited `HostFfiManifest` recording exact referenced host classes/assemblies and exported `HsHandle` entrypoints.
  - At load time on JVM, guest classes referencing host descriptors outside `JAVA_ALLOWLIST` are admitted **only** when `-Dghcjvm.ffi.allowJavaFfi=true` is explicitly enabled (optionally scoped further by `-Dghcjvm.ffi.javaAllowlist=<glob,...>`).
  - At load/verify time on CLR, `PeCliVerifier` admits external `AssemblyRef`s outside the 4 core assemblies **only** under `VerifyPolicy { vpAllowClrHostFfi = True, vpAllowedAssemblies = ... }`.
  - In **all** modes (even with `-fallow-java-ffi` / `-fallow-clr-ffi` enabled), `HostVmFfiVerifier` unconditionally rejects any host signature that leaks an internal Haskell `Closure`, `Thunk`, `Pap`, `Con`, or `Fiber` type (`INV-HEAP-005`), and rejects `<clinit>` / `.cctor` mutable CAF state (`INV-RTS-003`).

## Consequences

- **Positive:**
  - Unifies `foreign import jvm`, `foreign import dotnet`, and `foreign import javascript` behind one small `MSTG 3.0` host-interop algebra with **zero handle-table overhead** for host objects held by Haskell closures and **strictly registered `HsHandle` roots** (`INV-HEAP-005`) for Haskell callbacks held by the host.
  - Preserves 100% default `ADR 0012` guest bytecode sandboxing when `-fallow-java-ffi` / `-fallow-clr-ffi` are absent.
  - Bridges `CompletableFuture<T>`, `Task<T>`, and `Promise<T>` directly onto green Haskell `Fiber`s without tying up OS carrier threads.
- **Guardrails & Non-Goals:**
  - Subclassing arbitrary stateful concrete Java/C# classes with virtual field overrides is out of scope for v1; host interface implementation and static/virtual/constructor/field interop + typed `HsHandle` wrapper classes cover standard library and framework integration cleanly.
  - Raw `Closure` sharing with Java/C#/JS remains permanently prohibited (`INV-COMP-005`, `INV-HEAP-005`).
