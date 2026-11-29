Stock `ghc -O2 -c` and `cabal build` spend a large fraction of compile time outside typechecking, optimization, and codegen. Five distinct I/O and subprocess taxes compound on real workspaces — especially on macOS APFS and Nix-store environments with 100+ package-db directories.[^1] `ghc-ng` retires all five with a zero-temp-file, zero-subprocess, `mmap`-backed frontend pipeline.

### 2.1 Retiring Stock GHC's Five Compile-Time Taxes

| Stock GHC Cost Center | Operational Bottleneck | `ghc-ng` Replacement |
|---|---|---|
| **`GHC.Unit.Finder` probing** | `O(N_search_dirs × M_imports)` `stat`/`open` probes for `.hi`, `.dyn_hi`, `.hi-boot`, `.o`, `.dyn_o` across 100+ unit directories. | In-memory `UnitId -> .pkg-cas` map; `O(1)` SwissTable symbol lookup inside one `mmap`ed pack per depended-upon unit. |
| **Eager `GHC.Iface.Binary`** | Deserializes entire transitive `.hi` files into boxed heap closures even when importing two functions from `Data.Map`. | Tiered lazy `.pkg-cas` Section 4: faults a 64-byte per-`DeclSCC` header plus a 40–120 B `TypeBlobSlice`; decodes `UnfoldingBlobSlice` only if selected by the inliner. |
| **External `cc -E` & `/tmp` sprawl** | Spawns `clang -E -traditional` and writes `/tmp/ghc<pid>_0/*.hscpp`, `*_stub.c`, `.ll`, `.bc`, `.s`, `.o`, `.dyn_o`. | In-memory `NativeHsCpp`, `NativeUnlit`, and direct binary writers verified under poisoned `PATH=""`. |
| **`-dynamic-too` double pipeline** | Compiles every module twice (`.o` + `.dyn_o`, `.hi` + `.dyn_hi`) solely so `iserv`/`GHCi` can `dlopen` host code for Template Haskell. | `-dynamic-too` accepted as a zero-cost compatibility no-op (`PureTH`, weak hidden classes, and PIC `__ghc_entry_got[infoId]`). |
| **Monolithic `.hi` cascades** | Conflates signatures, instances, `IdInfo`, unfoldings, and compiler binary hash into one module-level fingerprint. | Four-layer `ArtifactAbi` plus per-`DeclSCC` `(H_sig, H_sem, H_mstg)` early cutoff (`0` downstream recompiles on unreferenced sibling edits). |

### 2.2 In-Memory `NativeHsCpp` & `NativeUnlit`

External C preprocessors introduce platform drift (GNU `cpp` vs. Apple `clang -E -traditional`), process-fork latency (8–25 ms per spawn under macOS EndpointSecurity/AMFI), and temporary `.hscpp` files on disk. `ghc-ng` replaces them with pure-Haskell in-memory preprocessing[^2]:

- **`NativeHsCpp`** implements Haskell's `-traditional` CPP dialect over in-memory byte streams, handling `{-# LANGUAGE CPP #-}`, macro expansion, `#if`/`#elif`/`#else`/`#endif`, and `#line` / `{-# LINE #-}` coordinate rewrites without touching `/tmp`.
- **`NativeUnlit`** strips Bird-track (`>`) and LaTeX (`\begin{code}`) literate Haskell in memory with exact line-number preservation.
- **`HsCppCacheKey`** computes deterministic preprocessor cache keys from active macro definitions and include digests. Combined with per-chunk macro dependency masks in `GreenCst`, editing a `#define` invalidates only the chunks whose token stream depends on that macro.

### 2.3 Incremental Layout-Checkpointed Green CST

Haskell's offside rule (`where`/`let`/`do`/`of`), nested block comments (`{- ... -}` vs. `{-# INLINE #-}`), multiline strings, `\ ... \` string gaps, and opaque `[qq|...|]` QuasiQuotes make naive column-0 chunking unsound. `GreenCst`[^3] solves this with **module-root indentation-aware block chunking**:

1. **Module-root layout anchor:** Recovers the module header (`module M ... where` or explicit `{ ; }` braces) and anchors chunk boundaries to the module body's top-level layout column (or brace-depth-0 `;` separators).
2. **Normative lexer mode stack:** Tracks nested block comments, pragmas (`{-# LINE #-}` / `{-# COLUMN #-}` recorded as span rewrites), string gaps, and QuasiQuote islands so layout suspends accurately inside lexical islands.
3. **`FlatInfixChain` green nodes:** Operator expressions, patterns, and types parse into flat unresolved chains; fixity re-association runs post-rename against `(imported ∪ local) FixityEnv` (hashed into `H_sig`), so a fixity change re-associates only affected spines without re-lexing.
4. **Typed error recovery:** Incomplete edits produce immutable `ExprHole`, `TypeHole`, `PatHole`, or single-chunk `DeclErrorStub` nodes while 99% of unchanged subtrees stay structurally shared across epochs (`O(1)` clone on edit, 1–3 chunks re-lexed per keystroke).

### 2.4 Abolition of `-dynamic-too` Double Compilation

Upstream `-dynamic-too` exists almost exclusively so `iserv` and `GHCi` can `dlopen` host code, forcing batch builds to pay nearly 2× backend CPU and disk I/O for `.dyn_o` and `.dyn_hi`. In `ghc-ng`[^4]:

- Pure Template Haskell splices run in-process via `PureTH` on `BCOv2` (Chapter 4) — zero `iserv`, zero `dlopen`.
- Hot evaluation and privileged plugins run as weak hidden classes inside `CasHotEvalWorker` (Chapter 6) — never host `.dyn_o`.
- Native `CodeAtom`s dispatch through position-independent `__ghc_entry_got[infoId]` tables (Chapter 7), valid for both static PIE executables and shared libraries.

`-dynamic-too` is therefore accepted as a zero-cost compatibility no-op emitting one unified artifact set.

### 2.5 Zero-Copy `mmap` `.pkg-cas` v1 Layout

Prebuilt units ship as a single `mmap`-able **`.pkg-cas`** (Package Interface & Atom Pack) file[^5] with six binary regions:

- **Fixed `Header` (128 B) + `AuthPrefix` (64 B) + `TOC`:** Versioned magic, `ArtifactAbi` stamp, content root digest, and section directory.
- **Section 1 — Interned String, Module & Re-Export Pool:** Deduplicated UTF-8 symbol names and module tables mapped read-only with zero heap allocation.
- **Section 2 — SwissTable Symbol & Module Hash Index:** `O(1)` open-addressed lookup from `(ModIdx, OccName)` to `DeclSCC` slot with zero filesystem probes.
- **Section 3 — Coherence & Rewrite Index:** Compact indexed tables for class instances, type/data family instances, `RULES`, and `COMPLETE` pragmas.
- **Section 4 — Lazy Per-`DeclSCC` Interface Table:** Fixed 64-byte records storing `H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice` (`.bcore`), and `SrcSpanSlice`. Unreferenced functions cost zero I/O beyond their index slot.
- **Section 5 — Target `CodeAtom` / Bytecode Arena** plus optional cold TOC sections (`"DOCS"` for zero-`.haddock` LSP hover, `"HDRS"`, `"LINK"`, `"BKPK"`).

[^1]: Zero-I/O pipeline & `.pkg-cas` specification: `src:docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`.
[^2]: Pure-Haskell preprocessing: `src:native-hs/frontend-tools/NativeHsCpp.hs`, `src:native-hs/frontend-tools/NativeUnlit.hs`, `src:native-hs/frontend-tools/HsCppCacheKey.hs`.
[^3]: Incremental concrete syntax tree: `src:native-hs/ghcd/GreenCst.hs`.
[^4]: `-dynamic-too` compatibility check: `src:native-hs/mstg/PkgCasDynamicTooCheck.hs`.
[^5]: `.pkg-cas` v1 binary format, reader, and writer: `src:native-hs/mstg/PkgCasFormat.hs`, `src:native-hs/mstg/PkgCasReader.hs`, `src:native-hs/mstg/PkgCasWriter.hs`.
