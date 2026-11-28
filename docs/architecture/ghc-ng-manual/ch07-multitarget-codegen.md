A central payoff of separating `MSTG 3.0` and pure-Haskell binary emitters from stock GHC's `Cmm`/subprocess pipeline is that **one compiler tree** targets native LLVM bitcode, direct native machine code across six ISAs, CoreCLR 10 / NativeAOT, and WasmGC — with zero external `opt`/`llc` text-IR round-trips, zero `as`/`ld` subprocesses on the direct native path, and zero `dotnet`/`csc` compile-time dependencies.

### 7.1 Pure-Haskell Binary LLVM Bitcode (`.bc`, Zero `.ll` Text)

As analyzed in `src:docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`, upstream `GHC.CmmToLlvm` suffers from three compounding flaws: (1) streaming tens of megabytes of unstable ASCII `.ll` text via `SDoc` for `opt` to re-parse (`2×–4×` compile-time tax and constant LLVM version churn); (2) single-pass streaming placeholder prototypes producing `ptrtoint`/`inttoptr`/`bitcast` cast soup that blinds LLVM `BasicAA`, `SROA`, and `Inliner`; and (3) lowering from `Cmm` after CPS shredding has destroyed loops and SSA structure.

`ghc-ng` addresses all three in pure Haskell (`src:native-hs/llvm/LlvmBitcodeWriter.hs`, `src:native-hs/llvm/CmmLlvmToBitcode.hs`, `src:native-hs/llvm/MstgLlvmDriver.hs`):

- **Direct binary `.bc` bitstream emission:** Emits LLVM 19+ opaque-pointer (`ptr`) binary bitcode streams directly with zero C++ `libLLVM` FFI link dependency and full `BitcodeReader` forward auto-upgrade compatibility.
- **Whole-module canonical prototype table & zero-cast discipline:** `src:native-hs/llvm/LlvmProtoTable.hs` and `src:native-hs/llvm/LlvmCastEliminator.hs` unify every symbol's `TyFun` signature across the module and imported interfaces before emitting bodies, gated by `src:native-hs/llvm/LlvmIrQualityAudit.hs` (`0` spurious `ptrtoint`/`inttoptr` casts, `100%` call-site prototype agreement) and external `llvm-bcanalyzer` + `opt -passes=verify` (`INV-QUAL-002`).
- **Phase-B structured `fastcc` SSA lowering (`src:docs/adr/0033-llvm-fastcc-without-ghccc.md`):** Lowers `MSTG-Opt` workers directly to structured LLVM SSA loops with `phi` headers, aggregate returns, `noalias nonnull` fresh allocations, and post-freeze `!invariant.load` constructor field reads, spilling live GC pointers to `Sp` strictly along cold slow-path edges — unlocking LLVM `SCEV`, `LoopVectorize` (NEON/AVX), `SLPVectorizer`, and ThinLTO.

### 7.2 Abolishing `TNTC`: Post-`TNTC` Split Info Tables & GOT Dispatch

Stock GHC's Tables-Next-To-Code (`TNTC`) glues `StgInfoTable` data words inside `.text` immediately before entry labels (`((StgInfoTable*)entry_ptr)[-1]`). On modern hardware this pollutes L1 I-cache, violates Execute-Only Memory (`XOM`), faults on ARM64 `PAC`-signed pointers, misaligns 32-bit Thumb-2 (`bit 0 = 1`) addresses, and breaks Mach-O `-dead_strip` / ThinLTO.

`ghc-ng` replaces `TNTC` with **`GotInfoLayout`** (`src:native-hs/codegen/GotInfoLayout.hs`, `src:native-hs/codegen/GotInfoLlvmEmitter.hs`, `src:native-hs/codegen/GotInfoMachOPatcher.hs`):

- **Packed 64-bit closure header:** `(u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)` — zero memory indirection on evaluated constructor `case` dispatch.
- **Pure-instruction `.text` + `__ghc_entry_got[infoId]`:** Indirect entry indexes a dense GOT table (`__DATA_CONST` in static builds, or mutable `__DATA,__got` in `ghcd`), keeping `.text` 100% `XOM`/`PAC`/`BTI`/`CFG`/Thumb-2 clean and enabling **`< 0.5 ms` atomic 8-byte GOT hot-swap** (`[Verified Outcome: GotSplitInfoTableCheck 218/218 on aarch64-darwin / Design SLO S7]`) and native DAP breakpoints without touching `.text` or scanning the heap.
- **Cold `.rodata` `__ghc_info_table[infoId]`:** GC layout bitmaps, SRTs, and unwind metadata live in cold read-only descriptors outside the instruction stream.

### 7.3 Direct Native NCG & Mach-O / ELF64 / PE32+ / ELF32 Image Writers

Instead of emitting textual `.s` assembly and shelling out to external `as` and `ld`, `ghc-ng`'s direct native backend encodes machine instructions directly into content-addressed `CodeAtom`s (`src:native-hs/codegen/CodeAtom.hs`, `src:native-hs/codegen/DirectNativeCasStore.hs`), performs reachable-DAG dead-code elimination (`CodeAtom.linkReachable`), and writes executable/object images directly:

- **Binary image & debug writers:** `src:native-hs/codegen/MachOWriter.hs` (including ad-hoc codesigning via `src:native-hs/codegen/ImageWriterCodesign.hs`), `src:native-hs/codegen/ElfWriter.hs`, `src:native-hs/codegen/PeCoffWriter.hs`, `src:native-hs/codegen/Elf32Writer.hs`, and DWARFv5 debug/unwind emission (`src:native-hs/codegen/ImageWriterDwarfDebug.hs`).
- **Six-ISA native codegen coverage:** AArch64 with PAC/BTI and frame/unwind (`src:native-hs/codegen/AArch64NcgPacBti.hs`, `src:native-hs/codegen/AArch64NcgFrame.hs`), x86_64 (`src:native-hs/codegen/X86_64ImageEmit.hs`), RISC-V 64 (`src:native-hs/codegen/Rv64ElfEmit.hs`), ARM32/Thumb-2 (`src:native-hs/codegen/Arm32CodeGen.hs`), PowerPC64 ELFv2 (`src:native-hs/codegen/Ppc64Elf64Writer.hs`), and s390x (`src:native-hs/codegen/S390xElf64Writer.hs`).

### 7.4 CoreCLR 10 / NativeAOT & Zero-Table WasmGC (`ADR-0032`)

Both additional managed backends consume the exact same `MSTG 3.0` middle-end:

- **CoreCLR 10 & NativeAOT (`QUALIFYING`):** `src:native-hs/clr/JstgToCil.hs`, `src:native-hs/clr/CilDllWriter.hs`, `src:native-hs/clr/GhcClrRtsGen.hs`, `src:native-hs/clr/PeCliVerifier.hs`, and `src:native-hs/clr/ClrIlcPipeline.hs` emit verified ECMA-335 `.dll` assemblies directly from Haskell (zero `dotnet`/`csc` compile-time dependency), honoring `MSTG`'s ARM64 `PublishSharedRelease` -> `Volatile.Write` publication barriers and `ConTmcR2` destination-passing TMC (`ilverify` clean).
- **WasmGC & Unified Host-VM FFI (`QUALIFYING`):** `src:native-hs/wasmgc/MstgToWasmGc.hs`, `src:native-hs/wasmgc/WasmGcBinaryWriter.hs`, `src:native-hs/wasmgc/WasmGcJsFfiLower.hs`, and `src:native-hs/wasmgc/WasmGcExnDispatch.hs` emit WasmGC struct/array GC bytecode verified by `wasmtime compile`, paired with unified managed Host-VM FFI (`src:native-hs/codegen/HostVmFfiAst.hs`, `src:docs/adr/0032-managed-host-vm-ffi.md`) providing zero-table `externref` JavaScript interop.

### 7.5 Backend Architecture Comparison: Stock GHC vs `ghc-ng`

| Backend Dimension | Stock GHC 9.14 | `ghc-ng` (`stable-ghc-ng-9.14`) |
|---|---|---|
| **IR Hub** | `Cmm` only (unmanaged CPS) | `MSTG 3.0` (managed + Phase-B SSA) & `CodeAtom` |
| **LLVM Pipeline** | Textual `.ll` -> `opt` -> `llc` -> `as` -> `ld` | Pure-Haskell binary `.bc` (`0` `.ll`, `0` spurious casts, `fastcc`) |
| **Native Info Tables** | Mandatory `TNTC` inside `.text` | Post-`TNTC` packed `InfoId` + `__ghc_entry_got` + `.rodata` `__ghc_info_table` |
| **Native Object/Link** | Textual `.s` -> external `as` -> external `ld` | Direct `MachOWriter` / `ElfWriter` / `PeCoffWriter` / `Elf32Writer` |
| **Managed Targets** | None upstream (JS/Wasm via Cmm/Stg) | JVM 25 (`.class`/`.jar`), CoreCLR 10 / NativeAOT (`.dll`), WasmGC (`.wasm`) |
