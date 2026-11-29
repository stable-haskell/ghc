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

[^1]: Binary LLVM bitcode & post-STG lowering plan: `src:docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` and `src:docs/adr/0033-llvm-fastcc-without-ghccc.md`.
[^2]: Pure-Haskell LLVM bitcode emitter, prototype table, cast eliminator, and drivers: `src:native-hs/llvm/LlvmBitcodeWriter.hs`, `src:native-hs/llvm/LlvmProtoTable.hs`, `src:native-hs/llvm/LlvmCastEliminator.hs`, `src:native-hs/llvm/LlvmIrQualityAudit.hs`, `src:native-hs/llvm/CmmLlvmToBitcode.hs`, `src:native-hs/llvm/MstgLlvmDriver.hs`.
[^3]: Post-`TNTC` GOT info tables & hot-swap patcher: `src:native-hs/codegen/GotInfoLayout.hs`, `src:native-hs/codegen/GotInfoLlvmEmitter.hs`, `src:native-hs/codegen/GotInfoMachOPatcher.hs`.
[^4]: Direct native `CodeAtom` linker, image writers, and 6-ISA codegen: `src:native-hs/codegen/CodeAtom.hs`, `src:native-hs/codegen/DirectNativeCasStore.hs`, `src:native-hs/codegen/MachOWriter.hs`, `src:native-hs/codegen/ImageWriterCodesign.hs`, `src:native-hs/codegen/ElfWriter.hs`, `src:native-hs/codegen/PeCoffWriter.hs`, `src:native-hs/codegen/Elf32Writer.hs`, `src:native-hs/codegen/ImageWriterDwarfDebug.hs`, `src:native-hs/codegen/AArch64NcgPacBti.hs`, `src:native-hs/codegen/AArch64NcgFrame.hs`, `src:native-hs/codegen/X86_64ImageEmit.hs`, `src:native-hs/codegen/Rv64ElfEmit.hs`, `src:native-hs/codegen/Arm32CodeGen.hs`, `src:native-hs/codegen/Ppc64Elf64Writer.hs`, `src:native-hs/codegen/S390xElf64Writer.hs`.
[^5]: CoreCLR 10 & NativeAOT pipeline: `src:native-hs/clr/JstgToCil.hs`, `src:native-hs/clr/CilDllWriter.hs`, `src:native-hs/clr/GhcClrRtsGen.hs`, `src:native-hs/clr/PeCliVerifier.hs`, `src:native-hs/clr/ClrIlcPipeline.hs`.
[^6]: WasmGC & managed Host-VM FFI (ADR-0032): `src:native-hs/wasmgc/MstgToWasmGc.hs`, `src:native-hs/wasmgc/WasmGcBinaryWriter.hs`, `src:native-hs/wasmgc/WasmGcJsFfiLower.hs`, `src:native-hs/wasmgc/WasmGcExnDispatch.hs`, `src:native-hs/codegen/HostVmFfiAst.hs`, `src:docs/adr/0032-managed-host-vm-ffi.md`.
