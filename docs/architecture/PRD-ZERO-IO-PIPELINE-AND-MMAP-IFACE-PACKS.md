<!-- SPDX-License-Identifier: Apache-2.0 -->
# PRD: Zero-I/O Pipeline & `mmap` Interface/Atom Packs (`.pkg-cas`)

- **Status:** PRD / Architecture & Implementation Plan
- **Date:** 2026-11-25
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Related documents:**
  - [`AGENTS.md`](../../AGENTS.md) — `INV-COMP-001..006`, `INV-FFI-001..003`, `INV-TEST-001..003`
  - [`RESUMABLE-ROUNDTRIPPABLE-IRS.md`](RESUMABLE-ROUNDTRIPPABLE-IRS.md) — `Freeze`/`Thaw`, `opt :: IR -> IR`, Law 1–3
  - [`CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md`](CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md) — `H_sem`/`H_mstg`, `CasHotEvalWorker`, `ghcd --eval-cas`
  - [`LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`](LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md) — `LlvmBitcodeWriter.hs`, post-`TNTC` split info tables, GOT-indexed `InfoId`
  - [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md) — `MSTG-Core` / `MSTG-Opt` contracts
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — driver phase pipeline, `ghcd` daemon, packaging
  - Codebase contracts: `native-hs/artifact-abi/ArtifactAbi.hs`, `native-hs/artifact-abi/AbiReusePlanner.hs`,
    `native-hs/core-sem-cas/CoreSemHasher.hs`, `native-hs/core-sem-cas/CoreSemCache.hs`,
    `native-hs/declscc-multitarget/DeclSccAbiCasStore.hs`, `native-hs/declscc-multitarget/DeclSccTargets.hs`,
    `native-hs/image-writer/CodeAtom.hs`, `native-hs/image-writer/MachOWriter.hs`,
    `native-hs/image-writer/ElfWriter.hs`, `native-hs/image-writer/PeCoffWriter.hs`,
    `native-hs/image-writer/DirectNativeCasStore.hs`, `native-hs/llvm-bitcode/LlvmBitcodeWriter.hs`,
    `native-hs/classfile-writer/` (`ClassFileWriter.hs`, `PureCompilerDaemon.hs`, `JarWriter.hs`),
    `native-hs/cil-writer/` (`CilDllWriter.hs`)

---

## 0. Decision Summary

`[Decision]` `jvm-ghc` retires three legacy GHC cost centers outright and replaces
them with one content-addressed, zero-temp-file, zero-subprocess, zero-copy pipeline:

1. **No `.hi` files on any hot path.** Intra-workspace builds serve interfaces from
   `CoreSemCache` (`H_sem`) + `DeclSccAbiCasStore` (`SccStoreKey = (H_sem, H_mstg, TargetId, ArtifactABI)`)
   with per-`DeclSCC` early cutoff. Prebuilt units ship as **one `mmap`able `.pkg-cas`
   (Package Interface & Atom Pack) file per unit**, never `N` × (`.hi` + `.dyn_hi` + `.o` + `.dyn_o` + `.a` + `.so`).
2. **No `-dynamic-too` double compilation.** One compilation produces one artifact set;
   `-dynamic-too` is accepted as a zero-cost compatibility no-op (see §4).
3. **No `/tmp` files and no external preprocess/compiler/assembler/linker/archive
   subprocesses on the default path.** A built-in pure-Haskell `-traditional` CPP
   (`NativeHsCpp`), direct foreign-stub synthesis, and the already-proven direct
   writers (`ClassFileWriter` / `JarWriter`, `CilDllWriter`, `WasmGcBinaryWriter`,
   `LlvmBitcodeWriter`, `MachOWriter` / `ElfWriter` / `PeCoffWriter` via `CodeAtom.linkReachable`)
   are unified behind one poisoned-`PATH` (`PATH=""`) verified driver (see §5).

`[Fact]` The emission backends this plan unifies already exist and already refuse
external tools: `DeclSccTargets.emitTargetBytes` produces all six lanes
(`jvm-jar`, `cil-dll`, `wasmgc`, `darwin-arm64`, `linux-x86_64`, `linux-rv64`) from
linked-in Haskell code with magic-byte refusal, and `DirectNativeCasStore.compileWithCas`
already skips codegen entirely on CAS hit and links final images through
`CodeAtom.linkReachable` (reachable-DAG dead-code elimination by construction).

`[Inference]` The remaining work is therefore **driver integration + interface
pack format + CPP/stub elimination**, not new codegen research.

Conformance anchors (non-negotiable):

- `INV-COMP-001`: pinned matching GHC frontend; normative handoff is normalized,
  versioned JSTG after STG transformations/unarisation, before Cmm.
- `INV-COMP-002`: JSTG/`.pkg-cas` is a stable contract, never a dump of unstable GHC datatypes.
- `INV-COMP-003`: every claim names GHC source profile, JSTG ABI, RTS ABI, JVM version,
  64-bit machine model, pure/native platform profile.
- `INV-COMP-006`: zero Python in the final product (CI scripts and `runtests.py` driving only).
- `INV-FFI-001..003`: FFM-first native boundary; registered roots/lifetimes; no silent
  treatment of RTS-private headers/Cmm/`foreign import prim` as ordinary C FFI.
- `INV-TEST-001..003`: differential oracles and protected goldens are read-only to the
  slice; label facts/inferences/decisions/outcomes; never weaken a gate after a failure.

---

## 1. Forensic Audit of Upstream GHC's Compile-Time I/O, `.hi`, & Subprocess Taxes

`[Verified Fact]` The following is how stock `ghc -O2 -c` / `cabal build` spends
wall-clock time *outside* actual optimization and codegen. Each subsection names the
subsystem, the asymptotic cost, the concrete mechanism, and what `jvm-ghc` does instead.
All quantitative claims below are labeled `[Hypothesis]` with a falsifying measurement
except where they cite OS-documented constants.

### 1.1 `Finder` Path-Probing Syscall Storms — `O(N_search_dirs × M_imports)`

Upstream `GHC.Unit.Finder` resolves every imported module by probing the filesystem:
for each of `M` imports, for each of `N` `-package-db` / `-i` search directories, it issues
`stat`/`open` probes for `Foo.hi`, `Foo.dyn_hi`, `Foo.hi-boot`, `Foo.o`, `Foo.dyn_o`
(plus `.p_hi` profiling variants when enabled). On a Nix store machine `N` routinely
exceeds 100 package-db unit directories, so a 300-module unit with ~15 imports/module
issues **tens of thousands of negative syscalls before compiling a single line**.

- macOS multiplier: each cold `stat` that misses the kernel name cache can page in
  APFS metadata; more importantly §1.5's `fork`/`exec` costs (8–25 ms per spawn under
  EndpointSecurity/AMFI notarization checks) interact multiplicatively with Finder
  + `--make` re-exec churn: `cabal build` shells out per unit.
- `[Decision]` `jvm-ghc` never probes the filesystem per import. The unit's module
  graph is computed once from the package plan (`ghcd` holds the
  `UnitId -> .pkg-cas path` map in memory); an import resolves to
  `(PkgIdx, ModIdx)` by exact hash-table lookup in the already-`mmap`ed pack (§3,
  Section 2). Cold start opens **exactly one file per depended-upon unit**, with
  `O(1)` per-symbol resolution thereafter and zero negative probes.

### 1.2 `GHC.Iface.Binary` Eager Deserialization & Boxed Heap Inflation

Upstream `.hi` files are deserialized by `GHC.Iface.Binary` through a `BinHandle`
bit/byte stream that **eagerly** materializes the whole module interface: the symbol
table, fingerprint vectors, every `IfaceDecl`, every family-instance and RULES payload,
and every `IfaceAnnotation`. Loading `M` (which calls 2 functions from `Data.Map`)
forces full deserialization of all 80+ transitive `.hi` files' declarations into
boxed GHC-heap closures — dictionaries of `IfaceDecl`, `Fingerprint` arrays,
`AvailInfo` lists — most of which the importing module never inspects.

Cost model: interface load is `O(total exported decls in transitive closure)` in
allocation and `O(total .hi bytes)` in I/O, with a large constant from boxed
representation (each decl becomes dozens of heap objects plus `FastString` indirections).
`[Hypothesis]` to falsify in Slice 6: on the 207-module `boot-archive`, cold
`mmap` + indexed lookup serves the same 2-function query in `<= 1/5` the time of
`GHC.Iface.Binary` full deserialization (target `>= 5×` cold interface-load speedup).

- `[Decision]` `.pkg-cas` stores per-`DeclSCC` fixed 64-byte records (§3, Section 4)
  with **tiered laziness**: a use of `M.f` faults exactly `f`'s 64 B header plus its
  compact `TypeBlobSlice` (~40–120 B). `UnfoldingBlobSlice` (`.bcore`) is decoded only
  if the inliner's `InlinePragma`/`Arity`/size heuristic actually selects `M.f`.
  Unreferenced modules are never touched; unreferenced functions in a referenced
  module cost zero bytes of I/O beyond their index slots.

### 1.3 Monolithic `.hi` Cascade Recompilation

One upstream `.hi` file conflates at least six independent concerns into a single
fingerprint-keyed blob:

1. exported value/type signatures,
2. coherence tables (class/data-family instances, `RULES`, complete-match pragmas),
3. `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `TagSig`, `OneShotInfo`, `CafInfo`, `InlinePragma`),
4. private unfoldings (simplifier templates),
5. dependency fingerprints,
6. the **compiler binary hash** (so any compiler rebuild — even an error-message tweak —
   invalidates all 207 boot modules; cf. `AbiReusePlanner.ModeStrictLegacy`).

Any change to any concern (e.g. tightening one function's strictness, adding one
orphan instance three packages away, rebuilding the compiler) invalidates the whole
module and its entire reverse-dependency cone at **module granularity**.

- `[Decision]` already proven in-tree: `ArtifactAbi` splits the stamp into four
  independently hashed layers (`abiWireSchemaHash`, `abiCallingAndClosureHash`,
  `abiRtsAndPrimopHash`, `abiExportedInterfaceHash`) plus `TargetProfileId` and a
  non-invalidating `BackendPassEpoch`; `AbiReusePlanner.ModeReuseAbi` reuses
  byte-identical artifacts across compiler-binary changes when the layers agree, and
  `ModeRegenCodegen` regenerates only backend `CodeAtom`s from cached `H_mstg`
  checkpoints on epoch-only changes. `CoreSemCache` keyed by `H_sem` gives
  declaration-level early cutoff: an edit to an unreferenced sibling causes
  **`0` downstream SCC recompiles** (Slice-4 acceptance oracle, already specified).
  `.pkg-cas` is the on-disk projection of exactly this design: per-SCC records carry
  `(H_sem, H_mstg)` so `planUnitReuse`/`downstreamCone` in `DeclSccAbiCasStore`
  invalidate only the changed leaf's digest and its true reverse cone.

### 1.4 `-dynamic-too` Double-Pipeline Tax

Upstream `-dynamic-too` exists for one reason: Template Haskell. `iserv`/`GHCi`
`dlopen`s host code, so a static `.o` cannot serve both the static link and the
`dlopen`'d interpreter; GHC therefore runs codegen **twice** and writes four artifacts
(`.o` + `.dyn_o`, `.hi` + `.dyn_hi`) for every module. On a from-scratch build this
approximately doubles backend I/O and a large fraction of codegen CPU for the benefit
of a facility most batch builds never invoke.

- `[Decision]` `jvm-ghc` retires `-dynamic-too` (full rationale §4): `PureTH` evaluates
  pure splices in-process; residual privileged host plugins use `CasHotEvalWorker`
  weak hidden classes (never host `.dyn_o`); native `CodeAtom`s use position-independent
  `__ghc_entry_got[infoId]` dispatch that is simultaneously optimal for static PIE and
  shared libraries. Full details in §4.

### 1.5 `/tmp/ghc<pid>_0/` Temp-File & External Process Spawns

A stock `ghc -O2` compilation of one module with CPP + C stubs + LLVM backend can
create **all** of the following in `/tmp/ghc<pid>_0/` (or `$TMPDIR` equivalent) and
then spawn one external process per stage:

| # | Temp artifact | Producing stage | Consuming subprocess |
|---|---|---|---|
| 1 | `Main.hscpp` | `ghc` runs `clang -E -traditional` (or `cpp`) | `clang -E -undef -traditional` |
| 2 | `*_stub.h` | stub-header generation | included by `*_stub.c` compile |
| 3 | `*_stub.c` | `foreign export ccall` stub synthesis | `cc -c` |
| 4 | `Main.ll` | `GHC.CmmToLlvm` `SDoc` pretty-print (tens of MB ASCII) | `opt` re-parses text |
| 5 | `Main.bc` | `opt` output | `llc` |
| 6 | `Main.s` / `Main.asm` | `llc` output | `as` (or `clang -c`) |
| 7 | `Main.o` | assembler | `ld` / `ar` |
| 8 | `Main.dyn_o` | second codegen (`-dynamic-too`) | `ld -dynamiclib` |
| 9 | `libHSfoo.a` | `ar` archive | `ranlib` index |
| 10 | `*.rc` / response `@args` files | driver arg-length overflow | `ld`, `ar` |
| 11 | `Main.hi`, `Main.dyn_hi` | interface writer (×2) | next module's Finder probes |

External tool storm per module (worst case): `cpp`/`clang -E`, `cc` (stub),
`opt`, `llc`, `as`, `ld`, `ar`, `ranlib`, `install_name_tool` (Mach-O rpath fixups),
`codesign`/`codesign --sign -` (adhoc sign for ARM64 debugger/JIT). On macOS each
`fork`+`exec` costs an OS-documented **~8–25 ms under EndpointSecurity/AMFI**
(`[Fact]`: Apple notarization/endpoint agents hook `exec`; exact cost is
machine-policy dependent and is measured, not assumed — Slice 6 records the local
`fork+exec /bin/true` baseline as the falsifiable denominator).

- `[Decision]` The default `jvm-ghc` path spawns **zero** of these and writes
  **zero** temp files: `NativeHsCpp` (§5.1) replaces `clang -E`; direct stub synthesis
  (§5.2) replaces `*_stub.c` + `cc`; `LlvmBitcodeWriter` (§5.3, Phase A) replaces
  `.ll` text + `opt`/`llc` subprocesses; `MachOWriter`/`ElfWriter`/`PeCoffWriter` +
  `CodeAtom.linkReachable` replace `as`/`ld`/`ar`/`ranlib`; GOT-slot design removes
  `install_name_tool` post-passes; no adhoc `codesign` dance (pure `mmap`ed data
  files carry no code signature requirement; final sealed executables are signed
  once by the platform flow, not per-module).

### 1.6 Global `FastStringTable` Contention & `SDoc` Formatting Overhead

Two upstream-global structures serialize `-jN` builds:

1. **`FastStringTable`**: every deserialized `.hi` re-interns identical imported
   UTF-8 symbol bytes (module names, `OccName`s) through a process-global table
   guarded by bucket locks/CAS contention. Under `-jN`, N cores redundantly decode
   and intern the *same* `base`/`ghc-prim` symbol bytes N times, bouncing cache lines.
2. **`SDoc` pretty-printing**: the LLVM path formats tens of megabytes of ASCII IR
   per module through lazy `SDoc` combinators, then immediately re-parses it in C++.
   Formatting + writing + re-lexing dominates `-fllvm`'s notorious 2–4× slowdown
   (see `LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` §1).

- `[Decision]` `.pkg-cas` Section 1 stores one interned UTF-8 arena per unit with
  `(PkgIdx, StrIdx)` symbol identity: comparison is a pair of `u32` compares, with
  **zero global-table traffic, zero re-interning, zero locks**. The LLVM path emits
  binary `.bc` directly from `LlvmBitcodeWriter` (deterministic, ordered maps only,
  no timestamps) — no `SDoc`, no text round-trip, `BitcodeReader` auto-upgrade
  across LLVM versions instead of `.ll` syntax churn.

---

## 2. Are `.hi` Files Needed With the CAS Rebuild? (Three-Boundary Decision)

`[Decision]` No — not on any hot path. The `.hi` file as a unit of compilation,
caching, and distribution is retired and replaced by two mechanisms that already
exist in-tree, plus one narrow compatibility projection. The three boundaries are
load-bearing; confusing them reintroduces exactly one of the §1 taxes.

### Boundary A — Intra-workspace / `ghcd` / multi-package source builds: ZERO `.hi` files

When sources are available (the workspace, `ghcd` resident daemon, multi-package
`cabal`-style source builds), interfaces never touch disk in `.hi` form:

- `CoreSemCache` serves `{TypeSig, OptFacts, Unfolding, PropertyReceipt, H_mstg}`
  per `(H_sem, projIdx)` directly from memory (MVar-guarded LRU, `defaultMaxEntries = 4096`,
  `defaultMaxBytes = 64 MiB`) with an atomic write-temp-and-rename JSON disk level
  (`<cacheDir>/sem/<2-hex-shard>/<64-hex>_<projIdx>.json` + `.sym.json` sidecar) as a
  cold-start accelerator — **not** as a compiler-visible artifact.
- `DeclSccAbiCasStore` (`SccStoreKey`, `SccCacheEntry`, `planUnitReuse`,
  `downstreamCone`, `regenBackend`, `linkCheckedEntries`) serves per-SCC
  `ArtifactABI` stamps, `MstgModule` fragments, and backend blobs keyed by content,
  with fine-grained `H_sem` early cutoff: editing one leaf changes one digest, and
  `transitiveCone` recompiles exactly the true reverse cone — **`0` cascade
  recompiles** for untouched SCCs (file-split invariant: occurrence-name-only
  encodings preserve `H_sem`/`H_mstg` across file moves).
- `ghcd` (`native-hs/classfile-writer/PureCompilerDaemon.hs`) holds both caches warm
  across builds; cross-module unfolding/inlining resolves via `ExportSemEnv`
  (`ExtKey -> (H_sem, projIdx)`) in memory, never via `.hi` chasing
  (cf. `RESUMABLE-ROUNDTRIPPABLE-IRS.md` Design Rule 1: resumable seams require
  zero `.hi`/package-db chasing unless a pass explicitly requests cross-module unfoldings —
  and here the CAS *is* that request's answer).

Consequence: `--make` mode, `ghcd` queries, and LSP/DAP flows (`wt-prd-lsp-dap-hi`
worktree) read interfaces as pointer dereferences into warm maps or single-key CAS
disk reads, not as 80-file eager deserialization avalanches.

### Boundary B — Prebuilt package / Nix store / SDK distribution: ONE `.pkg-cas` per unit

When sources are *not* available (Nix store paths, SDK drops, CI caches), the unit
ships as **exactly one immutable file**:

```text
libHSbase-4.21.0.0.pkg-cas        # replaces ~300 .hi + ~300 .dyn_hi
                                  #        + libHSbase.a + libHSbase_dyn.dylib/.so
```

- 64-byte aligned, zero-copy `mmap`able, cryptographically sealed (§3, §6).
- `mmap` once per depended-upon unit per process (shared across all its modules);
  page cache makes the second and subsequent builds' interface I/O ~free.
- Final executable sealing walks the reachable `H_mstg` graph directly from the
  `mmap`ed arenas and emits through `CodeAtom.linkAtoms`/`layoutAtoms`/`placeAndPatch`
  + `MachOWriter`/`ElfWriter`/`PeCoffWriter` (or `ClassFileWriter`/`JarWriter`,
  `CilDllWriter`, `WasmGcBinaryWriter`, `LlvmBitcodeWriter`): **zero `ar` archives,
  zero `ranlib` indexes, zero bytes of unreachable code read** (see §3 §5,
  §5.3).
- `ArtifactABI` in the 128-byte header (§3) carries the full `INV-COMP-003`
  identity + four layer hashes; `checkLinkCompatible` / `planForcedLink` refuse
  cross-ABI links loudly instead of mislinking (same semantics as
  `AbiReusePlanner`, now at `mmap`-open time).

### Boundary C — Legacy external tooling interop (`--emit-legacy-hi`): ON-DEMAND PROJECTION ONLY

`[Decision]` An optional, deterministic, **off-critical-path** projection renders
legacy `.hi` bytes from `.pkg-cas` / `CoreSemCache` strictly when an *unmodified*
external tool (e.g. a pinned `ghc --show-iface`, `ghc-pkg describe` consumer, or a
third-party IDE plugin that shells out to GHC's binary interface reader) requires them:

- Triggered only by an explicit `--emit-legacy-hi[=dir]` flag; never by default,
  never inside `ghcd`, never during a normal build.
- The projector is a pure function `PkgCas × SccRecord -> legacy IfaceBlob`;
  its output is byte-deterministic for a given `(pkg-cas digest, GHC source profile)`
  and is verified by a golden test against the pinned GHC's own `.hi` reader
  (round-trip: our projected bytes must be accepted by upstream `GHC.Iface.Binary`
  without error — a *consumer-side* check, not a build input).
- No build step may depend on projected `.hi` output. If the flag is absent, zero
  `.hi` bytes are ever materialized. This keeps `INV-COMP-002` intact: the stable
  contract is `.pkg-cas`; `.hi` is a lossy export view.

---

## 3. Binary Wire Format Specification of `.pkg-cas` v1 (Zero-Copy `mmap` Layout)

`[Decision]` `.pkg-cas` v1 is a little-endian, 64-byte-aligned, bounds-checked,
SHA-256-sealed, deterministic single-file pack. All multi-byte integers are
**canonical little-endian** (zero-cost aligned loads on `arm64`/`x86_64`/`riscv64`;
explicit `bswap` readers on big-endian `s390x` — see §3.6). All offsets are absolute
from file start. Every slice is `O(1)` range-checked before dereference (§6).

### 3.0 ASCII byte-layout diagram (normative — this diagram and §3.1 agree exactly)

```text
Offset          Size            Section (all start offsets 64B-aligned unless noted)
------          ----            -------
0x0000..0x007F  128 B           FIXED HEADER (two 64 B cache lines, §3.1)
                                magic[8] "GHCPKGC1" | version u16=1 | flags u16
                                | abiWireSchemaHash[32] | abiCallingAndClosureHash[32]
                                | abiRtsAndPrimopHash[32] | targetProfile[4]
                                | totalByteSize u64 | sectionCount u32 | tocByteLen u32
0x0080..0x00BF  64 B            AUTH PREFIX (§3.1)
                                headerAndTocSha256[32] | unitIdHash[32]
0x00C0..         tocByteLen      TOC ARRAY (§3.1): sectionCount x 64 B entries
                (pad to 64 B)   { tag u32, flags u32, fileOff u64, byteLen u64,
                                  elemCount u64, sha256[32] } = 64 B per entry
ALIGN64         var             SECTION 1 — Interned UTF-8 String & Module Pool (§3.2)
ALIGN64         var             SECTION 2 — SwissTable Symbol & Module Hash Index (§3.3)
ALIGN64         var             SECTION 3 — Coherence & Rewrite Index (§3.4)
ALIGN64         n x 128 B       SECTION 4 — Lazy per-DeclSCC Interface Table (§3.5)
ALIGN64         var             SECTION 5 — Optional Target CodeAtom / Bytecode Arena (§3.6)
```

File size is a multiple of 64 B (zero padding, padding bytes MUST be zero and are
covered by the section SHA-256).

### 3.1 Fixed header + auth prefix + TOC (exact, mathematically consistent)

`[Decision]` There is exactly one layout. §3.0 and §3.1 describe the same bytes;
any divergence between diagram and table is a spec bug, not an implementation choice.

| Offset | Size | Field | Notes |
|---|---|---|---|
| `0x0000` | 8 | `magic = "GHCPKGC1"` (`47 48 43 50 4B 47 43 31`) | Refuse on mismatch |
| `0x0008` | 2 | `version = 1` (u16 LE) | Major bump = new reader |
| `0x000A` | 2 | `flags` (u16 LE) | bit0: hasSection5; bit1: pure-profile-only; bit2: hasDOCS; bit3: hasHDRS; bit4: hasLINK; bit5: hasBKPK; bit6: isIndefiniteUnit (Backpack, §3.6); rest reserved=0 |
| `0x000C` | 32 | `abiWireSchemaHash` | `ArtifactAbi.abiWireSchemaHash` |
| `0x002C` | 32 | `abiCallingAndClosureHash` | Full 32 B (no line-split truncation) |
| `0x004C` | 32 | `abiRtsAndPrimopHash` | `ArtifactAbi.abiRtsAndPrimopHash` |
| `0x006C` | 4 | `targetProfile[4]` = `backendTag u8 + bitsTag u8 + purityTag u8 + reserved u8` | `ArtifactAbi.backendTag`/`bitsTag`/`purityTag` encoding |
| `0x0070` | 8 | `totalByteSize u64 LE` | `st_size` MUST equal this on open (§6.1) |
| `0x0078` | 4 | `sectionCount u32 LE` | v1: 4–10 (UNIT/STR/TAB/COH/SCC + optional CODE/DOCS/HDRS/LINK/BKPK) |
| `0x007C` | 4 | `tocByteLen u32 LE` | MUST equal `sectionCount * 64` |
| Byte sum | | `8+2+2+32+32+32+4+8+4+4 = 128` | Exactly two 64 B cache lines |
| `0x0080` | 32 | `headerAndTocSha256[32]` | SHA-256 (OS crypto) over `bytes[0x0000..0x0080) \|\| bytes[0x00C0 .. 0x00C0+tocByteLen)` |
| `0x00A0` | 32 | `unitIdHash[32]` | SHA-256 of canonical `UnitId` string (e.g. `base-4.21.0.0`) |
| `0x00C0` | `tocByteLen` | TOC array: `sectionCount` x 64 B entries | `{ tag u32, flags u32, fileOff u64, byteLen u64, elemCount u64, sha256[32] }` = `4+4+8+8+8+32 = 64 B` per entry (exactly one cache line); TOC base `0x00C0` is 64 B-aligned; `tocByteLen` padded to a 64 B multiple |
| End of TOC | — | Sections 1–5 follow at ALIGN64 | Every section base 64 B-aligned |

`[Decision]` `abiExportedInterfaceHash` is deliberately **not** a header field. It is
stored in the `"UNIT"` TOC payload prefix (alongside `unitIdHash`) because its value
is computed over per-section content hashes — putting it in the header would make the
header hash circular (header authenticates TOC which authenticates sections whose
hashes feed the exported-interface hash). Header + TOC are still covered together by
`headerAndTocSha256`, so trusting the `"UNIT"` payload requires only the eager
`< 4 KB` header+TOC verification (§3.7). (`ArtifactAbi.wrapArtifactWithAbi`
envelope semantics — header + length-prefix + payload + SHA-256 — are the in-repo
precedent this mirrors at pack granularity.)

`[Normative]` Integer-overflow guard before open (§6.1 / §6.3): after the 128 B
header `pread` and before any hashing, TOC slicing, or allocation, the reader MUST
verify `sectionCount <= 32` **and** `0x00C0 + sectionCount * 64 <= totalByteSize`
(checked with overflow-checked arithmetic: reject on 64-bit add/mul wrap) **and**
`tocByteLen == sectionCount * 64`. Violation fails closed with `PkgCasCorrupt`
before any further I/O.

### 3.2 Section 1 — Interned UTF-8 String & Module Pool (64 B aligned)

- **Arena**: contiguous UTF-8 bytes, no NUL terminators, no alignment padding
  between strings (offsets are byte-exact).
- **Descriptor table** immediately following the arena, packed array of:
  `{ byteOff u64 LE, byteLen u32 LE, flags u32 LE, xxh3_64 u64 LE }` = `8+4+4+8 = 24 B`
  per string. `byteOff` is widened to `u64` and `byteLen` to `u32` so large units
  (`> 64 KiB` of generated symbol/doc strings, `> 4 GiB` combined arenas) can never
  overflow `u16`/`u32` offsets — every `(byteOff, byteLen)` pair is `O(1)`
  range-checked against the arena bounds before slicing (§6.3).
  `flags`: bit0 `isModuleName`, bit1 `isPkgName`, bit2 `containsNonAscii` (diagnostic only).
  `xxh3_64` is a non-cryptographic accelerator for hash-probing; **identity is always
  `(byteOff, byteLen, memcmp)`** — hash collisions can only cost a probe step, never
  correctness.
- Symbol identity across the whole pack is `(PkgIdx u32, StrIdx u32)` — two `u32`
  compares, zero `FastStringTable` traffic, zero locks, zero re-interning (§1.6).
- Module table: array of `{ pkgStr u32, modStr u32, safeMode u8, trustBits u8,
  modFlags u16, nSccs u32, sccBase u32 }` mapping `ModIdx -> (name, SCC range in
  Section 4)`. `safeMode` records per-module Safe Haskell trust (`0=Unsafe`,
  `1=Safe`, `2=Trustworthy`); `trustBits` records trusted-package dependency flags
  so `-XSafe` modules compile without re-deriving trust from `package.conf.d`.
- `ExportAvailSlice` (cross-unit & intra-unit `ReExport`s): Section 1 carries an
  `AvailInfo` projection table mapping each exported occurrence — including `import
  Prelude (map)` selections and Cabal `reexported-modules` pure-alias modules — to
  `(targetUnitIdHash[32], targetModStr u32, targetOccStr u32)` in `O(1)`, so
  re-exported symbols resolve without scanning the defining unit (§3.4).

### 3.3 Section 2 — SwissTable / Robin-Hood Open-Addressed Symbol & Module Hash Index

- Slot payload is exactly 16 bytes: `{ modSymIdx u32, occStrIdx u32,
  sccRecordIdx u32, nsAndFlags u32 }` where `nsAndFlags` packs `NameSpaceTag`
  (`v` value / `d` data con / `tv` type var / `tc` tycon-class / `m` module /
  `f` family / `r` rewrite rule — the same tag vocabulary as
  `CoreSemHasher.nameSpaceTag`) plus probe flag bits. Alongside the slot array sits
  a 1-byte `h2` control array (SwissTable `h2` = high 7 bits of
  `SHA-256(unitId ‖ moduleName ‖ occName ‖ ns)`, same domain separation as `ExtKey`
  in `CoreSemHasher`); control bytes and slots live in split arrays so **one lookup
  touches `<= 1` L1 cache line on hit**.
- `[Normative]` **Every probe hit MUST compare `(modSymIdx, nsTag, Section-1 UTF-8
  slice equality via occStrIdx)`** — the 64-bit hash only selects candidates and can
  never alias distinct symbols. Probe steps are bounded to `<= groupCount` (capacity
  groups); if no `EMPTY` sentinel is found within the bound, the reader fails closed
  with `PkgCasCorrupt` (an `EMPTY`-less table on an untrusted pack is corruption, and
  unbounded probing would be a fail-open infinite-probe DoS).
- Layout: power-of-two capacity, load factor `<= 7/8`. Empty/deleted sentinels per
  SwissTable convention.
- Guarantees: `O(1)` lookup; **zero scanning or deserialization of unreferenced
  modules or unreferenced functions** — a use of `M.f` performs exactly one index
  probe + one 64 B record read (§3.5).

### 3.4 Section 3 — Coherence & Rewrite Index (Instances, Type/Data Family Axioms, RULES)

Upstream `.hi` forces linear scans over every transitive module's orphan/instance
lists for instance and family resolution. `.pkg-cas` replaces that with a
fingerprinted bucket table:

- Key: `(ClassId | TyConId (PkgIdx, StrIdx), InstanceKind u8)` where
  `InstanceKind ∈ {clsInst, dataFamAx, typeFamAx, rule, completePrag}`.
- Value: sorted array of `SccRecordIdx` whose `CoherenceSlice` carries the axiom/rule.
- Lookup inspects **only the matching `ClassId`/`TyConId` bucket**; modules with no
  instances of the queried class cost zero I/O.
- Each bucket's payload hash chains into the pack SHA so adding an orphan instance
  changes exactly its bucket + the affected SCC records — the on-disk analogue of
  `changedInterfaceModules`/`transitiveCone` in `AbiReusePlanner`.
- `FixityEnv` snapshot: exported fixity declarations (`infixl`/`infixr`/`infix` with
  associativity + precedence) are hashed into the coherence index so a fixity change
  deterministically invalidates dependent parse/re-association summaries without
  touching unrelated buckets.
- `KnownKey` / wired-in bootstrap table (`"WIRD"` or Section 2 bootstrap slice): on
  `ghc-prim` / `ghc-internal` / `base` open, the reader builds the initial
  `Unique -> SccRecordIdx` map from GHC `knownKeyNames` (`eqClassKey`,
  `monadClassKey`, `unpackCStringIdKey`, …) via one index probe per key, so deriving
  and desugaring resolve wired-in `TyCon`s/`Id`s without scanning.
- GHC pragma/semantics coverage (all stored, none re-derived by scanning):
  `MINIMAL` class pragma payloads, `COMPLETE` match pragmas, `SPECIALISE` rule ->
  worker links (specialisedInstance -> `SccRecordIdx` of the worker), and
  `WARNING`/`DEPRECATED` text slices ride in `TypeBlobSlice` / coherence buckets so
  `--emit-legacy-hi` and full GHC 9.14 compilation never hit missing metadata.

### 3.5 Section 4 — Lazy per-`DeclSCC` Interface Table (128 B stride, 2 x 64 B cache lines)

`[Decision]` Each per-`DeclSCC` record is a clean, zero-truncation **128-byte
(two cache-line) stride**: line 0 carries the two content hashes for the interface
early-cutoff, line 1 carries the full 32 B backend hash plus compact scalar facts
and out-of-line slice pointers. Byte sum is verified below (`64 + 64 = 128`).

```text
Cache Line 0 (bytes 0..63) — interface + semantic identity (early-cutoff line)
+0   hSig[32]               interface early-cutoff hash (exported type/fixity surface)
+32  hSem[32]               transitive Core hash (CoreSemHasher.sha256, OS crypto)
Cache Line 1 (bytes 64..127) — backend key + compact facts + slice pointers
+64  hMstg[32]              full 32 B backend hash (zero truncation)
+96  kindVisRoleFlags u32   (kind: value/tycon/datacon/class/family/rule;
                             visibility: exported/private/instance-only;
                             Backpack abstract-hole bit where applicable)
+100 arity u8               (matches CoreSemCache.factArity pre-simplifier-honest manifest arity)
+101 inlinePragma u8        (0=never,1=default,2=inline,3=inlineable + phase bits in high nibble)
+102 fixityByte u8          (assoc + precedence for operators; 0 = not an operator)
+103 safeModeByte u8        (Safe/Trustworthy/Unsafe projection for this SCC's module)
+104 demandSigCompact u16   (strictness signature summary; 0xFFFF = absent pre-demand)
+106 cprAndTag u16          (CPR tag + constructor tag; 0 = absent/unknown)
+108 typeBlobOff u32        (absolute file offset of TypeBlobSlice)
+112 typeBlobLen u32
+116 unfoldingBlobOff u32   (absolute file offset of canonical .bcore bytes;
                             faulted ONLY on inline select)
+120 unfoldingBlobLen u32
+124 srcSpanAndDocIdx u32   (packed src-span sidecar index + DOCS slice index;
                             0xFFFFFFFF = absent)
Byte sum line 1: 32 + 4 + 1 + 1 + 1 + 1 + 2 + 2 = 44 B; 44 + 4 + 4 + 4 + 4 + 4 = 64 B exact.
Record total: 64 + 64 = 128 B exact.
```

`TypeBlobSlice` encoding (normative GHC-semantics coverage): the slice carries the
full declared type payload plus (a) `TyCon` parameter `Role`s
(`Nominal`/`Representational`/`Phantom` — `Coercible` / `GeneralizedNewtypeDeriving`
soundness), (b) `DataCon` `HsSrcBang` + `HsImplBang` source/implementation
strictness plus unarised field layouts (prevents cross-package pattern-match memory
corruption), (c) `MINIMAL`/`COMPLETE`/`WARNING` payloads and `SPECIALISE` worker
links by reference (§3.4), and (d) Backpack `.hsig` structural hole descriptors
where `isIndefiniteUnit` is set. All multi-byte fields are LE; offsets are absolute
file offsets range-checked per §6.3.

Tiered laziness (normative): resolving `M.f` reads exactly the 128 B record +
`TypeBlobSlice` (~40–120 B). The inliner decodes `UnfoldingBlobSlice` **only** when
`(inlinePragma, arity, factInlineSize <= budget)` selects `f`. `hMstg` links
the optional lowered-codegen summary without touching Section 5.

### 3.6 Section 5 — Optional Target `CodeAtom` / Bytecode Arena

Present iff `flags.bit0`. One arena per `(H_mstg, ArchABI, BackendPassEpoch)` key:

- Entries: `{ hMstg[32], arch u8, epochDigest[32] (ArtifactAbi.epochOf label hash),
  codeOff u64, codeLen u32, rodataOff u64, rodataLen u32, relocOff u64, relocCount u32 }`.
- Payload lanes: `jvm-class` (complete `ClassFileWriter` `CONSTANT_*` + bytecode),
  `cil` (complete `CilDllWriter` method bodies), `wasmgc` (`WasmGcBinaryWriter` segments),
  `llvm-bc` (`LlvmBitcodeWriter` deterministic module shards), `arm64`/`x86_64`/`rv64`/
  `armv7a`/`s390x` `CodeAtom`s (`atomCode`, `atomRodata`, `atomRelocs` verbatim).
- Alignment: `atomCode` payloads are 16 B-aligned (native instruction fetch
  friendliness), `atomRodata` payloads are 64 B-aligned (cache-line sharing with
  the pack layout); every `codeOff`/`rodataOff` is range- and alignment-checked
  per §6.3 before execution or sealing. Variable-length `TypeBlob`/`UnfoldingBlob`
  sub-slices stay byte-packed (no hidden padding); TOC section bases are always
  64 B-aligned and fixed tables use 4 B/8 B natural alignment — alignment is
  asserted, never assumed.
- Endianness: on big-endian `s390x` (`ELFDATA2MSB`) readers NEVER cast raw struct
  pointers over `mmap` — all multi-byte metadata integers use explicit LE load
  helpers (`bswap` on BE) and `headerAndTocSha256` is verified over the canonical LE
  bytes; code bytes (`atomCode`) are endian-neutral blobs. `armv7a` (Thumb-2) entries
  set the `bit0`-preserved entry convention from `GotInfoLayout` (entry addresses
  keep Thumb bit, info-table indexing never subtracts from the entry pointer —
  post-`TNTC` split tables only).
- Final sealing walks the reachable `H_mstg` graph from `mmap`ed arenas through
  `CodeAtom.linkReachable` — **retiring `ar`/`ranlib` archives and reading 0 bytes
  of unreachable code** (cf. `DirectNativeCasStore`: unreachable bindings contribute
  zero dead bytes by construction).

### 3.6b Optional cold TOC sections (present iff flagged in header §3.1)

- `"DOCS"`: UTF-8 Haddock doc slices indexed from Section 4 (`srcSpanAndDocIdx`) —
  `0` `.haddock` files needed for `ghcd --lsp` hover. Cold: faulted only on hover.
- `"HDRS"`: exported C `.h` header slices (`MachDeps.h`, package `install-includes`)
  so `NativeHsCpp` resolves `#include` zero-copy from `.pkg-cas` without filesystem
  directory walks (search order §5.1).
- `"LINK"`: FFI linker metadata (`extra-libraries`, frameworks, `libSystem.B.dylib` /
  `libc`, plus ADR 0032 host-VM FFI descriptors gated behind explicit target flags)
  feeding direct import-slot synthesis (§5.2–§5.3).
- `"BKPK"`: reserved Backpack indefinite-unit hole table (`isIndefiniteUnit` flag +
  `.hsig` structural hole descriptors); definite units omit the section entirely.

### 3.7 Integrity, endianness, and versioning rules

- Hashing: SHA-256 via OS crypto only (`MstgCasHasher.sha256` / `CoreSemHasher.sha256`:
  CommonCrypto `CC_SHA256` on macOS, OpenSSL `SHA256` on Linux). No hand-written crypto.
- Two-tier verification (resolves the lazy-hash page-fault paradox — hashing an entire
  40 MB Section 4/5 arena on first symbol lookup would fault 40 MB of pages and violate
  Target #6 `<= 128 B + 120 B` cold fault):
  1. **Eager:** verify `Header + AuthPrefix + TOC` (`< 4 KB`) at open via
     `headerAndTocSha256` (§3.1) — before trusting any offset.
  2. **Per-item lazy:** on immutable Nix-store / `fs-verity` / daemon-owned paths, verify
     `TypeBlob` / `UnfoldingBlob` / `CodeAtom` slices **per item on fault** against the
     already-authenticated `hSig` / `hSem` / `hMstg` SHA-256 stored in the Section 4
     record (`O(slice)` page faults, never `O(arena)`).
  3. **Full:** `--verify-pack-full` verifies whole-section SHA-256 digests at
     install / CI / import time (the only point that pays `O(arena)`).
- Determinism: canonical symbol/SCC ordering (sorted by `(hSem, projIdx)` —
  same canonicalization discipline as `CoreSemHasher` SCC ordering and
  `LlvmBitcodeWriter`'s ordered-maps-only rule), zero timestamps/PIDs/host paths.
- Version gate: `version != 1` fails closed with `unsupported .pkg-cas version`
  (no best-effort parsing of newer packs).

---

## 4. Abolishing `-dynamic-too` Completely

### 4.1 Why `-dynamic-too` exists upstream

Upstream GHC compiles each module twice under `-dynamic-too` because two consumers
need incompatible object formats: the static link wants a normal `.o` (static
relocations, archive-friendly), while Template Haskell's `iserv` interpreter and
GHCi's runtime linker `dlopen` a **position-independent** host object (`.dyn_o`)
backed by a matching `.dyn_hi`. The `.dyn_hi` exists because dynamic objects need
dynamic interface metadata (ways, ABI tags) that the static `.hi` does not carry.
Result: 2× codegen, 2× interface serialization, 4 files per module — paid by every
build even when zero splices are evaluated.

### 4.2 Why `jvm-ghc` retires it on every target

`[Decision]` One compilation produces one artifact set. The three TH/plugin needs
that motivated `-dynamic-too` are each served better without a second pipeline:

1. **`PureTH` runs pure splices in-process.** The overwhelmingly common case
   (pure `Q` computations: `deriveJSON`, `makeLenses`, literal/syntax splices) never
   leaves the compiler process: the splice is evaluated against `CoreSemCache`
   summaries + the already-lowered `MSTG` fragment, with `0` `iserv`, `0` host
   `.dyn_o` loading, `0` second codegen. This is the default; no flag, no opt-in.
2. **Residual privileged host plugins use `CasHotEvalWorker`, not `.dyn_o`.**
   The narrow remainder (plugins that genuinely need host execution, e.g. unported
   GHC plugins during migration) is evaluated through the `CONTENT-ADDRESSED`
   hot-evaluation path: per-SCC codegen blobs loaded as **weak hidden classes**
   (`MethodHandles.Lookup.defineHiddenClassWithClassData`, `ClassOption.STRONG`
   omitted, `Loader.check` allowlisted via `CasLinkBootstrap`) for JVM targets, or
   direct in-memory `CodeAtom` GOT loading for native targets. The evaluated unit is
   keyed by `(H_mstg, ArchABI, BackendPassEpoch)` and unloads on GC — no persistent
   `.dyn_o` file, no second full-module codegen.
3. **Native `CodeAtom`s are PIC-by-construction.** Post-`TNTC` GOT-indexed dispatch
   (`__ghc_entry_got[infoId]`, `GotInfoLayout` — `u32 infoId | u32 tagAndFlags` in
   closure word 0, cold metadata in side `__ghc_info_table`) is simultaneously
   optimal for static PIE executables (`MachOWriter`/`ElfWriter`/`PeCoffWriter`)
   and shared libraries (`.dylib`/`.so`/`.dll`): the same `CodeAtom` links into
   either without recompilation, because all cross-atom references are GOT-relative
   (`Arm64Page21`/`Arm64PageOff12`, x86_64 GOT-relative, RV64 AUIPC-relative —
   `RelocKind` in `CodeAtom.hs`). There is no static-vs-dynamic codegen split to
   begin with, so there is nothing for `-dynamic-too` to duplicate.

### 4.3 What is deleted, what is stripped, and the two-tier Cabal resolution

`[Decision]` `stable-haskell/ghc` `feature/deprecate-dynamic-too-v2` /
`feature/remove-dyn-too` plus `stable-haskell/cabal` `fix-dyanmic-too` are incorporated
verbatim in spirit; this PRD is the `jvm-ghc` landing zone:

1. **Compiler internals deleted:** `DynamicTooState`, `dynamicNow`, the pipeline
   double-run, and the `TemplateHaskell` auto-enablement that `-dynamic-too` dragged
   in (`3a5f686fe22c`). There is one codegen run per `DeclSCC`, always.
2. **Erase `WayDyn` from ABI and linker checks:** strip `WayDyn` from
   `profileBuildTag` (`5664b6371c9d`), `ArtifactABI`, and `checkNonStdWay`
   (`d0a5cc57ccf1`). Unified-PIC `GotInfoLayout` `CodeAtom`s and managed bytecode
   are inherently both static-linkable and dynamically loadable, so the
   `mismatched interface file profile tag (wanted "dyn", got "")` failure mode no
   longer exists; keeping `WayDyn` in any comparison would resurrect it.
3. **Document and defeat the Cabal `"Support dynamic-too: NO"` two-pass trap
   (`f609c3b476af` vs `aadc3e27c790` + `fix-dyanmic-too`):** reporting
   `"Support dynamic-too: NO"` forces unmodified Cabal into two-pass compilation
   (`vanilla` + `-dynamic` — still compiling everything twice!), while reporting
   `"Support dynamic-too: YES"` with a bare no-op breaks unmodified
   Hadrian/`CABAL_PLUGIN_BUILD` expectations of `.dyn_hi`/`.dyn_o` paths. Clean
   two-tier resolution:
   - *Native `.pkg-cas` mode (paired with `stable-haskell/cabal` unified PIC way):*
     single compilation pass producing `1×` `.pkg-cas`; zero `.hi`/`.dyn_hi`/
     `.o`/`.dyn_o`.
   - *Legacy `--emit-legacy-hi -dynamic-too` compatibility shim (for unmodified
     Cabal/Hadrian):* `1×` backend compilation + zero-cost `.dyn_o -> .o` and
     `.dyn_hi -> .hi` symlinks (`aadc3e27c790`) — **1× codegen everywhere**, legacy
     path expectations satisfied by links, never by recompilation.

### 4.4 CLI compatibility

`[Decision]` Accept `-dynamic-too` (and `-dynload`) as **documented zero-cost
compatibility no-ops**: the driver performs `1×` compilation and emits `1`
`.pkg-cas` artifact (plus the single final linked image). `--info`/`--show-ways`
report `ways: ["cas"]`. A warning (`-Wdynamic-too-deprecated`, default-off to keep
`cabal`/`stack` invocations quiet) notes the flag has no effect. Rationale:
`cabal` and `stack` pass `-dynamic-too` implicitly via `ghc --make -dynamic-too`
wrappers and `Cabal`'s `GHC.DynamicToo` detection; erroring would break every
unmodified build plan, while silently doubling work would reintroduce §1.4.

---

## 5. Eliminating Every Temp File & External Subprocess in `ghc` / `ghcd`

Normative driver rule: with `PATH=""` (poisoned), the default pipeline from `.hs`
to sealed artifact performs **zero `fork`/`exec`** and creates **zero files outside
the declared output paths** (final `.pkg-cas` via atomic rename; final executable
via direct writer). The only escape hatches are an explicit user flag (§5.1) and
genuinely foreign inputs (user-supplied raw `.c` / opaque `.a` without pre-parsed
shims, §5.3) — both loud, never silent.

### 5.1 Built-in pure-Haskell `-traditional` CPP preprocessor (`NativeHsCpp`)

**Why Haskell `-traditional` CPP is subtle.** `clang -E -traditional` is *not* C
semantics: it must (a) preserve Haskell lexical structure — crucially it must NOT
interpret `#` (stringification) or `##` (token pasting), which would corrupt unboxed
tuples `(# a, b #)` and operators `(.)` / `(#)`; (b) handle backslash-newline
continuations inside and outside string gaps; (c) evaluate `#if` integer constant
expressions with `defined(...)`, comparison/arithmetic/logical operators, and
`MIN_VERSION_pkg(a,b,c)` macros expanded from `cabal_macros.h`; (d) resolve
`#include "file"` (relative to including file) vs `#include <file>` (search path)
with include-guard idempotence; (e) emit an exact `#line` / `SrcSpan` mapping table
in memory so downstream parse errors and `SymbolEntry` spans point at the original
`.hs`, not the expanded buffer. Getting (a) wrong silently changes program meaning;
getting (e) wrong destroys every diagnostic and the `costCenterId -> SrcSpan`
sidecar contract.

**CAS soundness rule (normative).** The pre-parse cache key MUST include:
every resolved `#include` file's content SHA-256 (transitively), the active
`-D`/`-U` command-line macro fingerprint, the `cabal_macros.h` content hash, and the
`NativeHsCpp` version tag. Header edits deterministically invalidate exactly the
affected units' parse cache entries (same `changedInterfaceModules`-style cone
logic, applied to the include graph).

**Haskell lexical rules (normative).** `NativeHsCpp` lexes with Haskell-aware
`-traditional` tokenization:
1. Single quotes in identifier primes (`x'`, `go''`), promoted `DataKinds`
   (`'True`, `'[a]`), and TH quotes (`'f`, `''T`) are MUST-NOT lex as unterminated
   C character literals.
2. `/* ... */` C block comments are stripped (replaced with spaces/newlines to
   preserve line numbers) exactly like `clang -E -traditional`, while `//` is NEVER
   a C++ line comment — `(//)` is a live Haskell operator (`array`/`vector`/`filepath`).
3. `#` at column 0 starts a CPP directive (`#if`, `#ifdef`, `#ifndef`, `#elif`,
   `#else`, `#endif`, `#define`, `#undef`, `#include`, `#error`, `#warning`,
   `#line`, `#pragma`) only when it lexes as a directive; column-0 unboxed tuples
   `(# a, b #)` and `MagicHash` identifiers (`foo#`) are Haskell tokens, never
   directives.
4. `__FILE__` normalizes to the deterministic unit-relative source path (never a
   build-host absolute path like `/Users/...`, which would leak into `H_sem` and
   `.pkg-cas` and break byte-identity).
5. `#include` resolves in exact order: including-file directory -> `-I` dirs ->
   Cabal autogen dir -> dependent `.pkg-cas` `"HDRS"` virtual slices (§3.6b).

**Escape hatch + oracle.** `-fexternal-cpp=<cmd>` restores the legacy path
(spawn `$cmd -E -undef -traditional`, consume stdout) for forensic comparison only.
A differential fuzz oracle runs `NativeHsCpp` output **byte-for-byte** against
`clang -E -undef -traditional` across a Stackage CPP corpus (modules using `#if`,
`MIN_VERSION_`, `#include`, string gaps, unboxed tuples); any divergence fails the
gate and quarantines the offending construct to `-fexternal-cpp` until fixed.
Per `INV-TEST-001`, the Stackage corpus pins and oracle thresholds live outside the
slice that implements `NativeHsCpp`.

### 5.1b `NativeUnlit` (zero-subprocess literate Haskell `.lhs`)

`[Decision]` Pure-Haskell in-process unlitting: Bird-track (`>`) and
`\begin{code}...\end{code}` `.lhs` forms are unlitted in memory with exact
line-number preservation (`0` external `unlit` binary spawns, `0` `/tmp/*.lpp`
temp files). Unlit output feeds `NativeHsCpp` under the same CAS cache key rule
(source SHA + unlit version tag); Slice 5 asserts `PATH=""` `.lhs` builds succeed.

### 5.2 Honest external C library boundary + zero-`cc` stub synthesis (`INV-FFI-001..003`)

`[Decision]` `foreign import ccall` binds per mode, stated honestly:

- **`PureTH` mode refuses C FFI fail-closed:** pure splices never bind foreign
  symbols (diagnostic names the offending import; no silent `NULL` stub).
- **JVM `ghcd` hot-eval:** resolves allowlisted shared libraries via JDK 25 FFM
  `SymbolLookup` + `nativeLinker` `downcallHandle` descriptors synthesized as JVM
  bytecode by the existing `ClassFileWriter` path; `foreign export ccall` becomes an
  `upcallStub` the same way. Zero JNI, zero C compiler, zero `*_stub.c`.
- **Native `ghcd` hot-eval:** resolves C symbols via `dlsym` against the allowlist;
  `foreign export ccall` trampolines are emitted as direct `CodeAtom` machine-code
  prologue/epilogue sequences (argument shuffle per C ABI + `__ghc_entry_got`
  tail-jump), keyed like any other atom. `0` `*_stub.c` files, `0` `cc` spawns.
- **Sealed native executables:** emit dynamic import-table slots directly from
  `.pkg-cas` `"LINK"` metadata with **zero external `ld`** — `LC_LOAD_DYLIB`
  `libSystem.B.dylib` on macOS (static syscalls are unsupported by XNU) and
  `.dynsym`/`.idata` entries on ELF/PE. Raw user `.c` sources or unparsed C `.a`
  static archives still require explicit `--allow-external-linker` (loud opt-in
  naming the foreign inputs).
- All native calls/callbacks register roots, lifetimes, bound-thread requirements,
  masking behavior, and safe/unsafe/interruptible classification per `INV-FFI-002`;
  RTS-private headers and `foreign import prim` are never treated as ordinary C FFI
  per `INV-FFI-003`. The FFI surface that needs auditing stays Haskell-visible and
  therefore auditable — unlike opaque `cc` invocations.

### 5.3 Direct binary & archive sealing (already-proven components, unified into driver)

`[Verified Fact]` Every backend writer already exists and already refuses external
tools (`DeclSccTargets.emitTargetBytes` + `checkMagic`/`checkElfMachine`):

- JVM: `ClassFileWriter` + `JarWriter`/`ExecutableJarAssembler` (replaces `javac`/`jar`).
- CLR: `CilDllWriter` + `PeCliVerifier` (replaces `dotnet`/`csc`/`ilasm`).
- WasmGC: `WasmGcBinaryWriter` (replaces `wat2wasm`/SDK link).
- LLVM: `LlvmBitcodeWriter` (deterministic `.bc`; replaces `.ll` text + `opt`/`llc`
  subprocesses — Phase A; Phase B lowers post-`unarise` STG directly).
- Native: `MachOWriter` / `ElfWriter` / `PeCoffWriter` over `CodeAtom.linkAtoms`
  (replaces `as`/`ld`/`ar`/`ranlib`/`install_name_tool`).

`[Decision]` Unify them behind one zero-`/tmp`, poisoned-`PATH`-verified driver
pipeline: `DeclSCC graph -> H_sem/H_mstg -> per-lane atoms (.pkg-cas §5 arena or
in-memory CAS) -> linkReachable from entry -> direct writer -> atomic-rename seal`.
The driver test matrix runs the whole pipeline with `PATH=""` and asserts `0`
`execve` (via `ktrace`/`dtruss`/`strace`, §7). **Fallback (loud, opt-in only):**
system `cc`/`ld` run *only* when linking user-supplied raw `.c` sources or opaque
C static archives with no pre-parsed object shims — and then only with an explicit
`--allow-external-linker` flag plus a warning naming the foreign inputs.

---

## 6. `mmap` Safety, Determinism, & Corruption Hardening

### 6.1 `SIGBUS` prevention (normative open protocol)

`mmap`ing a file that is concurrently truncated (writer crash, NFS attribute-cache
staleness, SMB oplock break) turns a page fault into an uncatchable `SIGBUS`.
The pack open protocol therefore never maps a mutable file:

1. **Write path:** emit to a content-addressed staging file
   (`<out>.pkg-cas.tmp.<pid>.<rand>`), `fsync` file + parent directory, then atomic
   `rename(2)` over the final name. Readers never observe a partial pack under POSIX
   rename atomicity (same-directory rename). The staging name embeds the content
   hash so two writers never collide.
2. **Open path:** `open(O_RDONLY)` → `fstat` → read and verify the 128 B header +
   `headerSha` via `pread` (no mapping yet) → check `st_size >= totalByteSize`
   **and** `st_size == totalByteSize` (exact; trailing garbage fails closed) →
   only then `mmap(PROT_READ, MAP_SHARED)` the full range.
3. **Fallback:** when `GHC_NO_MMAP=1` is set, or the path sits on a network
   filesystem (`NFS`/`SMB` — detected via `statfs(2)` magic), or `mmap` fails for
   any reason, the reader transparently uses bounded `pread` into heap buffers with
   identical `O(1)` range checks. Behavior (including error strings for corrupt
   packs) is identical; only the fault path differs. The Slice-1 gate runs the full
   pack test matrix twice — once with `mmap`, once with `GHC_NO_MMAP=1` — and
   requires identical results.

### 6.2 Deterministic rebuilds (`INV-COMP-001`)

- Canonical ordering everywhere: strings sorted by bytes at pack build; SCC records
  sorted by `(hSem, projIdx)`; index capacities derived deterministically from
  element counts (no timing-dependent sizing); bucket payloads sorted.
- **Zero** timestamps, PIDs, host paths, usernames, or ASLR-affected values in any
  section (absolute file offsets are layout-deterministic by construction, not
  environment-dependent).
- Acceptance: building the same unit twice (including across machines with the same
  pinned toolchain) yields **byte-identical `.pkg-cas`** (`sha256` equality);
  Slice 5 asserts this in CI.

### 6.3 Untrusted-input bounds checking (fail-closed reader)

Every offset/length pair is checked in `O(1)` before slicing:

```text
check(off, len): off <= totalByteSize && len <= totalByteSize - off
  && sectionBase + sectionLen <= totalByteSize && alignmentOK
```

Violations raise a spanned `PkgCasCorrupt{section, off, len, reason}` diagnostic —
never an unchecked `Addr#` dereference, never a partial result. Bounded graph
traversal against cyclic untrusted `.pkg-cas` inputs is normative:
`MAX_REEXPORT_DEPTH = 64` (re-export / alias chains), `MAX_TYPESYN_DEPTH = 256`
(type-synonym expansion), and bounded `.bcore` reader fuel (decode steps capped by a
linear function of the slice length); exceeding any bound fails closed with
`PkgCasCorrupt`, never a hang or stack overflow. Fuzz gate (Slice 1):
byte-mutation + truncation corpus over real packs must produce **0 crashes, 0 hangs,
100% `PkgCasCorrupt` or clean rejection** (libFuzzer/AFL-style harness, seeds kept
in-repo; per `INV-TEST-001` the corpus pins are read-only to the implementation slice).

---

## 7. Mermaid Diagrams, Quantified Targets, & Phased `BUILD` Plan

### 7.1 Diagram 1 — Legacy GHC syscall/temp-file/subprocess pipeline (what we retire)

```mermaid
flowchart LR
    HS["Foo.hs source"] --> FIND["Finder stat storm (N x M probes)"]
    FIND --> HI["Iface Binary eager load (boxed heap)"]
    HI --> CPP["cpp via fork plus exec (tmp file)"]
    CPP --> CC["stub C plus cc spawn"]
    CC --> LL["llvm text megabytes"]
    LL --> OPT["opt re-parse text"]
    OPT --> LLC["llc spawn"]
    LLC --> AS["as spawn (o plus dyn_o)"]
    AS --> AR["ar plus ranlib archive"]
    AR --> LD["ld plus codesign seal"]
    LD --> OUT["binary plus hi plus dyn_hi"]
    style CPP fill:#f99
    style LL fill:#f99
    style AR fill:#f99
```

### 7.2 Diagram 2 — Zero-I/O `.pkg-cas` pipeline (what we build)

```mermaid
flowchart LR
    HS["Foo.hs source"] --> CPP["NativeHsCpp in process (include SHA key)"]
    CPP --> SEM["H_sem lookup (CoreSemCache)"]
    SEM -->|hit| DONE["reuse summary (zero recompiles)"]
    SEM -->|miss| MSTG["H_mstg lower (DeclScc store)"]
    MSTG --> IDX["one pkg-cas per unit (mmap probe)"]
    IDX --> SEAL["linkReachable seal (empty PATH)"]
    SEAL --> OUT["sealed artifact (atomic rename)"]
```

### 7.3 Diagram 3 — `.pkg-cas` `mmap` lookup flow + incremental rebuild flow

```mermaid
flowchart TB
    subgraph LOOKUP["cold import (one probe plus record plus slice)"]
        MM["mmap pack (verify header plus TOC)"] --> P2["S2 probe (mod ns occ to index)"]
        P2 --> R4["S4 record 128B (hSig hSem hMstg)"]
        R4 --> TY["TypeBlobSlice (40 to 120B)"]
        TY --> INL{"inline select"}
        INL -->|yes| UF["UnfoldingBlobSlice decode"]
        INL -->|no| USE["use summary"]
    end
    subgraph REBUILD["edit leaf (one digest miss)"]
        ED["edit g"] --> KH["H_sem g differs"]
        KH --> CONE["downstream cone (true reverse only)"]
        CONE --> RE["recompile cone (rest byte-identical)"]
    end
```

### 7.4 Quantified performance targets (`[Hypothesis]` unless noted)

| # | Metric | Target | Falsifying measurement |
|---|---|---|---|
| 1 | `/tmp` file creates per default build | `0` (`ktrace`/`dtruss`/`strace`: `0` opens under `/tmp`, `0` `fork`/`execve`) | trace gate, Slice 5 |
| 2 | External subprocess spawns, default path | `0` (poisoned `PATH=""` build succeeds) | `PATH=""` matrix, Slice 5 |
| 3 | Cold interface-load speedup vs `GHC.Iface.Binary` eager load (207 boot modules, 2-function query) | `>= 5×` | paired benchmark harness, Slice 6 |
| 4 | Downstream recompiles after unreferenced-sibling edit | `0` | `CoreSemCache`/`planUnitReuse` oracle, Slice 2 |
| 5 | Per-symbol import resolution after `mmap` | `O(1)`, `<= 1` L1 line on index hit | microbench + cache-miss counters, Slice 1 |
| 6 | `mmap` + indexed lookup page I/O per single-function use | `<= 128 B` record + `<= 120 B` type slice | fault-injection byte counter, Slice 1 |
| 7 | Rebuild byte-identity (same inputs, same pinned toolchain) | `sha256` identical `.pkg-cas` | double-build gate, Slice 5 |
| 8 | Corrupt-pack fuzzer crashes/hangs | `0`; 100% fail-closed `PkgCasCorrupt` | mutation corpus, Slice 1 |
| 9 | `-dynamic-too` acceptance cost | `1×` compilation, `1` artifact set | `--info` + artifact count, Slice 4 |
| 10 | `NativeHsCpp` vs `clang -E -undef -traditional` | byte-identical on Stackage CPP corpus | differential oracle, Slice 3 |

`[Fact]` baselines that anchor the denominators (recorded once, reused): local
`fork+exec /bin/true` latency (EndpointSecurity/AMFI context), 207-module
`boot-archive` full-`ghc -O2` wall time, and `GHC.Iface.Binary` cold-load wall time
for the 2-function query. Per repo policy these evidence files are preserved, never
pruned to pass a gate.

### 7.5 Phased `BUILD` slices (path-disjoint, one heavy job at a time)

- **Slice 1 — `native-hs/pkg-cas/` pack writer/reader + gates.**
  Paths: `native-hs/pkg-cas/` (new: `PkgCasWrite.hs`, `PkgCasRead.hs`,
  `PkgCasVerify.hs`, `PkgCasFuzz.hs`). Reuses `ArtifactAbi` header encodings,
  `CoreSemHasher.sha256`/`MstgCasHasher.sha256` (OS crypto only), `GotInfoLayout`
  conventions. Acceptance: ASCII layout §3 round-trips; `version != 1` / bad magic /
  truncated / mutated packs fail closed; `GHC_NO_MMAP=1` matrix identical; fuzzer
  `0` crashes; `<= 1`-line index-hit microbench green.
- **Slice 2 — CAS → pack projection (Boundary A/B wiring).**
  Paths: `native-hs/pkg-cas/PkgCasFromCas.hs` + `DeclSccAbiCasStore` glue
  (`planUnitReuse` → pack sections 1–4; `regenBackend` → section 5 arenas).
  Acceptance: unreferenced-sibling edit → `0` downstream SCC recompiles;
  `ModeReuseAbi` compiler-binary-change reuse preserved through pack round-trip;
  file-split move preserves `H_sem`/`H_mstg`/store digest.
- **Slice 3 — `native-hs/hs-cpp/` built-in preprocessor + oracle.**
  Paths: `native-hs/hs-cpp/` (new: `NativeHsCpp.hs`, `HsCppCacheKey.hs`,
  `HsCppDifferential.hs`). Acceptance: Stackage CPP corpus byte-identical to
  `clang -E -undef -traditional`; `(# #)`/`(.)`/`(#)` torture cases pass; include-SHA
  cache key invalidates exactly on header edit; `-fexternal-cpp` hatch exercised once.
- **Slice 4 — `-dynamic-too` retirement + `--emit-legacy-hi` projector.**
  Paths: driver flag table, `PureTH` default wiring doc, `--emit-legacy-hi`
  projector (`native-hs/pkg-cas/LegacyHiProject.hs`). Acceptance: `-dynamic-too`
  builds emit `1×` artifacts; `ways: ["cas"]`; projected `.hi` accepted by pinned
  GHC's `GHC.Iface.Binary` reader (golden, consumer-side only); no build depends
  on projected output.
- **Slice 5 — Zero-`/tmp` driver unification + poisoned-`PATH` gate.**
  Paths: driver pipeline (`DeclSCC → CAS → linkReachable → direct writers`),
  atomic-rename seal, `MachOWriter`/`ElfWriter`/`PeCoffWriter`/`ClassFileWriter`/
  `JarWriter`/`CilDllWriter`/`LlvmBitcodeWriter` unified entry. Acceptance:
  `ktrace`/`dtruss`/`strace` show `0` `/tmp` opens + `0` `fork`/`execve` with
  `PATH=""`; byte-identical rebuilds; `--allow-external-linker` required for raw
  `.c`/opaque `.a` inputs (negative test: without the flag, loud refusal).
- **Slice 6 — Stackage benchmark gate (207 boot modules + corpus).**
  Paths: measurement harness only (oracle pins read-only per `INV-TEST-001`).
  Acceptance: targets 1–10 in §7.4 all green with paired Temurin 25 + GraalVM 25
  runs plus native phase-timing reuse (`native-hs/boot-phase-timing`); every
  shortfall stays explicit (unsupported case listed, never claimed).

### 7.6 Risks & non-goals

- **Not** changing codegen quality: Phase B post-`unarise` LLVM lowering stays owned
  by `LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`; this PRD only changes how its
  outputs are packed and sealed.
- **Not** a new CAS design: `H_sem`/`H_mstg`, `CoreSemCache`, `DeclSccAbiCasStore`,
  and `AbiReusePlanner` semantics are reused verbatim; the pack is a projection.
- **Not** Java interop (`INV-COMP-005`): `Closure` objects stay runtime-private;
  Section 5 arenas expose only compiled code bytes, never live heap references
  (`INV-HEAP-005`).

---




