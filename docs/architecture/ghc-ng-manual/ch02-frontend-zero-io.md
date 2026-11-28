Stock `ghc -O2 -c` and `cabal build` spend a substantial share of wall-clock compile time *outside* typechecking, optimization, and codegen. As audited in `src:docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`, five distinct I/O and subprocess taxes compound on real workspaces — especially on macOS APFS and Nix-store environments with 100+ package-db directories. `ghc-ng` retires all five through one zero-temp-file, zero-subprocess, `mmap`-backed frontend pipeline.

### 2.1 Retiring the Five Stock GHC Compile-Time Taxes

| Stock GHC Cost Center | Asymptotic / Operational Bottleneck | `ghc-ng` Replacement |
|---|---|---|
| **`GHC.Unit.Finder` probing** | `O(N_search_dirs × M_imports)` `stat`/`open` probes for `.hi`, `.dyn_hi`, `.hi-boot`, `.o`, `.dyn_o` across 100+ Nix unit dirs. | Single `UnitId -> .pkg-cas` map held in memory; `O(1)` SwissTable symbol lookup inside one `mmap`ed file per depended-upon unit. |
| **Eager `GHC.Iface.Binary`** | Deserializes entire transitive `.hi` files into boxed heap closures even when a module calls 2 functions from `Data.Map`. | Tiered lazy `.pkg-cas` Section 4: faults only a 64-byte per-`DeclSCC` header + compact `TypeBlobSlice` (40–120 B); decodes `UnfoldingBlobSlice` only when the inliner selects it. |
| **External `cc -E` / `/tmp` sprawl** | Spawns `clang -E -traditional`, writes `/tmp/ghc<pid>_0/*.hscpp`, `*_stub.c`, `.ll`, `.bc`, `.s`, `.o`, `.dyn_o`. | In-memory `NativeHsCpp` + `NativeUnlit` + direct binary writers (`ClassFileWriter`, `LlvmBitcodeWriter`, `MachOWriter`/`ElfWriter`/`PeCoffWriter`) verified under poisoned `PATH=""`. |
| **`-dynamic-too` double pipeline** | Compiles every module twice (`.o` + `.dyn_o`, `.hi` + `.dyn_hi`) solely so `iserv`/`GHCi` can `dlopen` host code for Template Haskell. | `-dynamic-too` accepted as a zero-cost compatibility no-op (`PureTH` + weak hidden classes + PIC `__ghc_entry_got[infoId]`). |
| **Monolithic `.hi` cascades** | Conflates signatures, instances, `IdInfo`, unfoldings, and compiler binary hash into one module-level fingerprint. | Four-layer `ArtifactAbi` + per-`DeclSCC` `(H_sig, H_sem, H_mstg)` early cutoff (`0` downstream recompiles on unreferenced sibling edits). |

### 2.2 In-Memory `NativeHsCpp` & `NativeUnlit`

External C preprocessors introduce platform drift (GNU `cpp` vs Apple `clang -E -traditional`), process-fork latency (8–25 ms per spawn under macOS EndpointSecurity/AMFI), and temporary `.hscpp` files on disk. `ghc-ng` replaces them with pure-Haskell in-memory preprocessing:

- **`src:native-hs/frontend-tools/NativeHsCpp.hs`** implements Haskell's `-traditional` CPP dialect directly over in-memory byte streams, honoring `{-# LANGUAGE CPP #-}`, macro expansion, `#if`/`#elif`/`#else`/`#endif` conditionals, and `#line` / `{-# LINE #-}` coordinate rewrites without ever touching `/tmp`.
- **`src:native-hs/frontend-tools/NativeUnlit.hs`** strips Bird-track (`>`) and LaTeX (`\begin{code}`) literate Haskell in memory with exact line-number preservation.
- **`src:native-hs/frontend-tools/HsCppCacheKey.hs`** computes deterministic preprocessor cache keys incorporating active macro definitions and include digests, while per-chunk macro dependency masks in `src:native-hs/ghcd/GreenCst.hs` ensure that editing a `#define` invalidates *only* the chunks whose token stream depends on that macro (even when those chunks' raw bytes did not change).

### 2.3 Incremental Layout-Checkpointed Green CST (`GreenCst`)

Haskell's offside rule (`where`/`let`/`do`/`of`), nested block comments (`{- ... -}` vs `{-# INLINE #-}`), multiline strings, `\ ... \` string gaps, and opaque `[qq|...|]` QuasiQuote islands make naive line- or column-0-based chunking unsound. `src:native-hs/ghcd/GreenCst.hs` solves this with **module-root indentation-aware block chunking**:

1. **Module-root layout anchor:** The scanner recovers the module header first (`module M ... where` or explicit `{ ; }` braces) and anchors chunk boundaries to the module body's top-level layout column (or brace-depth-0 `;` separators).
2. **Normative lexer mode stack:** Tracks nested block comments, pragmas (`{-# LINE #-}` / `{-# COLUMN #-}` recorded as span rewrites), string gaps, and QuasiQuote islands so layout is suspended accurately inside lexical islands.
3. **`FlatInfixChain` green nodes:** Operator expressions, patterns, and types parse into flat unresolved chains; fixity re-association runs post-rename against `(imported ∪ local) FixityEnv` (which is hashed into `H_sig`), so changing an operator's fixity re-associates only affected spines without re-lexing the file.
4. **Typed error recovery:** Incomplete edits produce immutable `ExprHole`, `TypeHole`, `PatHole`, or single-chunk `DeclErrorStub` nodes while 99% of unchanged subtrees stay structurally shared across epochs (`O(1)` clone on edit, 1–3 chunks re-lexed per keystroke).

### 2.4 Abolition of `-dynamic-too` Double Compilation

Upstream GHC's `-dynamic-too` exists almost exclusively because `iserv` and `GHCi` load host code via `dlopen`, forcing batch builds to pay nearly 2× backend CPU and disk I/O for `.dyn_o` and `.dyn_hi`. In `ghc-ng`, verified by `src:native-hs/mstg/PkgCasDynamicTooCheck.hs`:

- Pure Template Haskell splices run in-process via `PureTH` on `BCOv2` (Chapter 4) — zero `iserv`, zero `dlopen`.
- Hot evaluation and privileged plugins run as weak hidden classes inside `CasHotEvalWorker` (Chapter 6) — never host `.dyn_o`.
- Native `CodeAtom`s dispatch through position-independent `__ghc_entry_got[infoId]` tables (Chapter 7), which are simultaneously valid for static PIE executables and shared libraries.

Consequently, `-dynamic-too` is accepted on the CLI as a zero-cost compatibility no-op, emitting one unified artifact set per compilation.

### 2.5 Zero-Copy `mmap` `.pkg-cas` v1 Layout

Prebuilt units ship as a single `mmap`-able **`.pkg-cas`** (Package Interface & Atom Pack) file implemented in `src:native-hs/mstg/PkgCasFormat.hs`, `src:native-hs/mstg/PkgCasReader.hs`, and `src:native-hs/mstg/PkgCasWriter.hs`. Its normative binary layout (`src:docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`) consists of:

- **Fixed `Header` (128 B) + `AuthPrefix` (64 B) + `TOC`:** Versioned magic, `ArtifactAbi` stamp, content root digest, and section directory.
- **Section 1 — Interned UTF-8 String, Module & Re-Export Pool:** Deduplicated symbol names and module tables mapped read-only with zero heap allocation.
- **Section 2 — SwissTable Symbol & Module Hash Index:** `O(1)` open-addressed lookup from `(ModIdx, OccName)` to `DeclSCC` slot with zero filesystem probes.
- **Section 3 — Coherence & Rewrite Index:** Compact indexed tables for class instances, type/data family instances, `RULES`, and `COMPLETE` pragmas.
- **Section 4 — Lazy Per-`DeclSCC` Interface Table:** Fixed 64-byte records storing `H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice` (`.bcore`), and `SrcSpanSlice`. Unreferenced functions cost zero I/O beyond their index slot.
- **Section 5 — Target `CodeAtom` / Bytecode Arena** plus optional cold TOC sections (`"DOCS"` for zero-`.haddock` LSP hover, `"HDRS"`, `"LINK"`, `"BKPK"`).
