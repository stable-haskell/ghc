Separating `MSTG 3.0` and pure-Haskell binary emitters from stock GHC's `Cmm`/subprocess pipeline lets **one compiler tree** target native LLVM bitcode, direct native machine code across six ISAs, CoreCLR 10 / NativeAOT, and WasmGC — with zero external `opt`/`llc` text-IR round-trips, zero `as`/`ld` subprocesses on the direct native path, and zero `dotnet`/`csc` compile-time dependencies.

### 7.1 Pure-Haskell Binary LLVM Bitcode (`.bc`, Zero `.ll` Text)

Upstream `GHC.CmmToLlvm` suffers from three compounding flaws[^1]: (1) streaming tens of megabytes of unstable ASCII `.ll` text via `SDoc` for `opt` to re-parse (`2×–4×` compile-time tax and constant LLVM version churn); (2) single-pass streaming placeholder prototypes producing `ptrtoint`/`inttoptr`/`bitcast` cast soup that blinds LLVM `BasicAA`, `SROA`, and `Inliner`; and (3) lowering from `Cmm` after CPS shredding has destroyed loops and SSA structure.

`ghc-ng` addresses all three in pure Haskell[^2]:

- **Direct binary `.bc` bitstream emission:** Emits LLVM 19+ opaque-pointer (`ptr`) binary bitcode streams directly with zero C++ `libLLVM` FFI link dependency and full `BitcodeReader` forward auto-upgrade compatibility.
- **Whole-module canonical prototype table & zero-cast discipline:** `LlvmProtoTable` and `LlvmCastEliminator` unify every symbol's `TyFun` signature across the module and imported interfaces before emitting bodies, gated by `LlvmIrQualityAudit` (`0` spurious `ptrtoint`/`inttoptr` casts, `100%` call-site prototype agreement) and external `llvm-bcanalyzer` + `opt -passes=verify`.
- **Phase-B structured `fastcc` SSA lowering:** Lowers `MSTG-Opt` workers directly to structured LLVM SSA loops with `phi` headers, aggregate returns, `noalias nonnull` fresh allocations, and post-freeze `!invariant.load` constructor field reads, spilling live GC pointers to `Sp` strictly along cold slow-path edges — unlocking LLVM `SCEV`, `LoopVectorize` (NEON/AVX), `SLPVectorizer`, and ThinLTO.

### 7.2 Abolishing `TNTC`: Post-`TNTC` Split Info Tables & GOT Dispatch

Stock GHC's Tables-Next-To-Code (`TNTC`) glues `StgInfoTable` data words inside `.text` immediately before entry labels (`((StgInfoTable*)entry_ptr)[-1]`). On modern hardware this pollutes L1 I-cache, violates Execute-Only Memory (`XOM`), faults on ARM64 `PAC`-signed pointers, misaligns 32-bit Thumb-2 (`bit 0 = 1`) addresses, and breaks Mach-O `-dead_strip` and ThinLTO.

`ghc-ng` replaces `TNTC` with **`GotInfoLayout`**[^3]:

- **Packed 64-bit closure header:** `(u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)` — zero memory indirection on evaluated constructor `case` dispatch.
- **Pure-instruction `.text` + `__ghc_entry_got[infoId]`:** Indirect entry indexes a dense GOT table (`__DATA_CONST` in static builds, or mutable `__DATA,__got` in `ghcd`), keeping `.text` 100% `XOM`/`PAC`/`BTI`/`CFG`/Thumb-2 clean and enabling **`< 0.5 ms` atomic 8-byte GOT hot-swap** (`[Verified Outcome: GotSplitInfoTableCheck 218/218 on aarch64-darwin / Design SLO S7]`) and native DAP breakpoints without touching `.text` or scanning the heap.
- **Cold `.rodata` `__ghc_info_table[infoId]`:** GC layout bitmaps, SRTs, and unwind metadata live in cold read-only descriptors outside the instruction stream.

### 7.3 Direct Native NCG & Mach-O / ELF64 / PE32+ / ELF32 Image Writers

Instead of emitting textual `.s` assembly and shelling out to external `as` and `ld`, `ghc-ng`'s direct native backend encodes machine instructions directly into content-addressed `CodeAtom`s, performs reachable-DAG dead-code elimination (`CodeAtom.linkReachable`), and writes executable and object images directly[^4]:

- **Binary image & debug writers:** Direct Mach-O (including ad-hoc codesigning), ELF64, PE32+, ELF32, and DWARFv5 debug/unwind emission.
- **Six-ISA native codegen coverage:** AArch64 (with PAC/BTI and frame/unwind), x86_64, RISC-V 64, ARM32/Thumb-2, PowerPC64 ELFv2, and s390x.

### 7.4 CoreCLR 10 / NativeAOT & Zero-Table WasmGC

Both additional managed backends consume the exact same `MSTG 3.0` middle-end:

- **CoreCLR 10 & NativeAOT (`QUALIFYING`):** Emits verified ECMA-335 `.dll` assemblies directly from Haskell (zero `dotnet`/`csc` compile-time dependency), honoring `MSTG`'s ARM64 `PublishSharedRelease` -> `Volatile.Write` publication barriers and `ConTmcR2` destination-passing TMC (`ilverify` clean).[^5]
- **WasmGC & Unified Host-VM FFI (`QUALIFYING`):** Emits WasmGC struct/array GC bytecode verified by `wasmtime compile`, paired with unified managed Host-VM FFI providing zero-table `externref` JavaScript interop.[^6]

### 7.5 Backend Architecture Comparison: Stock GHC vs. `ghc-ng`

| Backend Dimension | Stock GHC 9.14 | `ghc-ng` (`stable-ghc-ng-9.14`) |
|---|---|---|
| **IR Hub** | `Cmm` only (unmanaged CPS) | `MSTG 3.0` (managed + Phase-B SSA) & `CodeAtom` |
| **LLVM Pipeline** | Textual `.ll` -> `opt` -> `llc` -> `as` -> `ld` | Pure-Haskell binary `.bc` (`0` `.ll`, `0` spurious casts, `fastcc`) |
| **Native Info Tables** | Mandatory `TNTC` inside `.text` | Post-`TNTC` packed `InfoId` + `__ghc_entry_got` + `.rodata` `__ghc_info_table` |
| **Native Object/Link** | Textual `.s` -> external `as` -> external `ld` | Direct `MachOWriter` / `ElfWriter` / `PeCoffWriter` / `Elf32Writer` |
| **Managed Targets** | None upstream (JS/Wasm via Cmm/Stg) | JVM 25 (`.class`/`.jar`), CoreCLR 10 / NativeAOT (`.dll`), WasmGC (`.wasm`) |

### 7.6 Decoupling the Runtime, Linker & Toolchain (`liblink`, Minimal `.h` Contract & Declarative Toolchains)

Code generation is only half of a clean cross-compiler: the boundary between the compiler, its runtime system (RTS), its dynamic object linker, and the target platform's C/C++ toolchain must also be cleanly factored. Stock GHC entangles all four layers in ways that make independent testing, alternative runtimes, and reliable cross-compilation unnecessarily fragile.

{{SVG:rts-toolchain-decoupling}}

#### 7.6.1 Why the `liblink` Split Is the Right Approach to a Terrible Architecture — and the Clean RTS ↔ Compiler `.h` Contract

In stock GHC, the runtime linker (`rts/linker/`) is wired directly into the monolithic RTS: it allocates via `stgMallocBytes`, includes `Rts.h`, and reaches into capability, scheduler, and GC internals. That monolithic coupling is a terrible architecture: you cannot compile, unit-test, swap, or reason about the dynamic linker — or the RTS itself — independently of the entire compiler and Haskell heap.

The right target architecture is a **clean, versioned RTS ↔ compiler contract defined by a minimal `.h` header interface**, cleanly decoupling the two sides. Any RTS implementation — the native C RTS, the JVM RTS (`ghcjvm.rts.*`), or a future linear/custom RTS — can then be developed, tested, and evolved in complete isolation and simply **plugged into the compiler** so long as it satisfies the `.h` contract.

Extracting standalone **`liblink`**[^7] is the first concrete step along this boundary:
- **Minimal C header surface (`LibLink.h`):** Exposes three narrow, plain-ISO-C entry points over an opaque `LibLinkHandle`: `liblink_load(path, errbuf, errlen)` (preserving `dlopen(path, RTLD_NOW | RTLD_LOCAL)` eager relocation and handle-local symbol isolation), `liblink_resolve(handle, symbol)`, and `liblink_unload(handle)`.
- **Zero RTS coupling:** Plain `malloc`/`free` and POSIX `dlfcn.h` only — zero `Rts.h`, zero `stgMallocBytes`, and zero Haskell GC root entanglement. `nm -u` on `LibLink.o` shows only libc/`libdyld` undefined symbols, whereas an RTS-coupled translation unit calling `stgMallocBytes` fails standalone linking immediately.
- **Honest scope boundary:** Host dynamic shared-object loading (`dlopen`) is extracted cleanly, while static `.o` relocation (`Elf.c`/`MachO.c`) and archive loading (`LoadArchive.c`) that genuinely require RTS code-range/GC machinery stay in-tree until replaced by direct image writers and the full `.h` RTS ABI.

#### 7.6.2 Why `system-cxx-std-lib` Is Terrible

Stock GHC smuggles the target's C++ standard library (`-lc++` on Darwin, `-lstdc++` on GNU/Linux) through the Haskell package database as a fake virtual Haskell package called **`system-cxx-std-lib`**. That design is an architectural hack for three compounding reasons:

1. **Wrong abstraction layer:** C++ runtime link flags are a target-platform ABI property, not a Haskell library with modules, interfaces, or package-version semantics.
2. **Breaks relocatable and cross-compilation package databases:** Recording host-probed C++ link flags inside a package-db unit bakes build-machine assumptions into package metadata that must travel across targets and Nix stores.
3. **Pollutes dependency resolution:** Every C++-backed Haskell package has to declare a spurious Cabal dependency on a non-existent Haskell package just to pass one linker flag.

#### 7.6.3 Why `ghc-toolchain` Solves the Wrong Problem at the Wrong Layer

Stock GHC's configure step invokes **`ghc-toolchain`**, a probing executable that spawns C/C++ compiler and linker subprocesses to guess tool paths, `merge-objs` behavior, and C++ standard-library flags, baking those opaque host-probed observations into `settings`. That solves the wrong problem at the wrong layer:

- **Target toolchain capabilities are a declarative platform contract, not a heuristic runtime discovery problem.** Under cross-compilation, the build host's probe compiler and the cross-target linker routinely disagree, producing fragile configure-time failures and leaking host facts into cross-target `settings`.
- **Declarative, fail-closed replacement:** `ghc-ng` replaces both `ghc-toolchain` probing and `system-cxx-std-lib` with a **declarative per-target platform-toolchain plan** (`PlatformToolchain.hs` and `alpha1_toolchain_plan.py`)[^8]. Every supported target triple (`aarch64-darwin`, `x86_64-darwin`, `aarch64-linux`, `x86_64-linux`, `armv6-linux-gnueabihf`, `s390x-linux-gnu`, `ppc64-linux-gnu`) resolves `CC`/`CXX`/`LD`/`AR`/`NM`/`RANLIB`/`readelf`, `merge-objs` (`YES`/`NO`), and C++ runtime link words from a closed vocabulary (`-lc++`, `-lstdc++`, `-lm`, `-lc`) with **zero subprocess probing**. Unknown triples, conflicting overrides, or abolished `system-cxx-std-lib` / `ghc-toolchain` markers fail closed deterministically.

| Architectural Concern | Stock GHC 9.14 | `ghc-ng` Decoupled Target Design |
|---|---|---|
| **RTS ↔ Compiler Boundary** | Monolithic `Rts.h` + `stgMallocBytes` + `rts/linker/` coupling | Minimal versioned `.h` contract; pluggable RTSs + standalone ISO-C `liblink` |
| **C++ Runtime Linking** | Fake virtual Haskell unit `system-cxx-std-lib` in package DB | Explicit target link words (`-lc++` / `-lstdc++ -lm`) in declarative `settings` |
| **Toolchain Configuration** | Configure-time `ghc-toolchain` subprocess probing | Total, fail-closed target-triple table (`PlatformToolchain.hs`), zero probing |

[^1]: Binary LLVM bitcode & post-STG lowering plan: `src:docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` and `src:docs/adr/0033-llvm-fastcc-without-ghccc.md`.
[^2]: Pure-Haskell LLVM bitcode emitter, prototype table, cast eliminator, and drivers: `src:native-hs/llvm/LlvmBitcodeWriter.hs`, `src:native-hs/llvm/LlvmProtoTable.hs`, `src:native-hs/llvm/LlvmCastEliminator.hs`, `src:native-hs/llvm/LlvmIrQualityAudit.hs`, `src:native-hs/llvm/CmmLlvmToBitcode.hs`, `src:native-hs/llvm/MstgLlvmDriver.hs`.
[^3]: Post-`TNTC` GOT info tables & hot-swap patcher: `src:native-hs/codegen/GotInfoLayout.hs`, `src:native-hs/codegen/GotInfoLlvmEmitter.hs`, `src:native-hs/codegen/GotInfoMachOPatcher.hs`.
[^4]: Direct native `CodeAtom` linker, image writers, and 6-ISA codegen: `src:native-hs/codegen/CodeAtom.hs`, `src:native-hs/codegen/DirectNativeCasStore.hs`, `src:native-hs/codegen/MachOWriter.hs`, `src:native-hs/codegen/ImageWriterCodesign.hs`, `src:native-hs/codegen/ElfWriter.hs`, `src:native-hs/codegen/PeCoffWriter.hs`, `src:native-hs/codegen/Elf32Writer.hs`, `src:native-hs/codegen/ImageWriterDwarfDebug.hs`, `src:native-hs/codegen/AArch64NcgPacBti.hs`, `src:native-hs/codegen/AArch64NcgFrame.hs`, `src:native-hs/codegen/X86_64ImageEmit.hs`, `src:native-hs/codegen/Rv64ElfEmit.hs`, `src:native-hs/codegen/Arm32CodeGen.hs`, `src:native-hs/codegen/Ppc64Elf64Writer.hs`, `src:native-hs/codegen/S390xElf64Writer.hs`.
[^5]: CoreCLR 10 & NativeAOT pipeline: `src:native-hs/clr/JstgToCil.hs`, `src:native-hs/clr/CilDllWriter.hs`, `src:native-hs/clr/GhcClrRtsGen.hs`, `src:native-hs/clr/PeCliVerifier.hs`, `src:native-hs/clr/ClrIlcPipeline.hs`.
[^6]: WasmGC & managed Host-VM FFI (ADR-0032): `src:native-hs/wasmgc/MstgToWasmGc.hs`, `src:native-hs/wasmgc/WasmGcBinaryWriter.hs`, `src:native-hs/wasmgc/WasmGcJsFfiLower.hs`, `src:native-hs/wasmgc/WasmGcExnDispatch.hs`, `src:native-hs/codegen/HostVmFfiAst.hs`, `src:docs/adr/0032-managed-host-vm-ffi.md`.
[^7]: Standalone `liblink` extraction, C contract, upstream patch, and verification triad: `src:docs/architecture/ALPHA1-LIBLINK-TIMERMANAGER.md`, `src:native-hs/driver/liblink/LibLink.h`, `src:native-hs/driver/liblink/LibLink.c`, `src:patches/stable-ghc-alpha1/pr202-liblink-standalone.patch`, `src:tests/foundation/test_alpha1_liblink_timermanager_triad.py`.
[^8]: Declarative platform-toolchain plan, Haskell mirror, upstream patch, and verification triad: `src:docs/architecture/ALPHA1-ABOLISH-GHC-TOOLCHAIN.md`, `src:scripts/alpha1_toolchain_plan.py`, `src:native-hs/driver/toolchain/PlatformToolchain.hs`, `src:patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch`, `src:tests/foundation/test_alpha1_abolish_ghc_toolchain_triad.py`.
