<!-- SPDX-License-Identifier: Apache-2.0 -->
# PRD — Ultra-High-Performance Haskell Language Server (`ghcd --lsp`), Zero-Deopt Lazy/Time-Travel Debug Server (`ghcd --dap`), and Agent-Native Compiler Surface (`ghcd --mcp`)

- **Status:** PRD / Architecture & Implementation Plan
- **Date:** 2026-11-25 (rev 2 — `carbon#high` adversarial review incorporated + Part III)
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Related documents:**
  - [`AGENTS.md`](../../AGENTS.md) — architectural invariants `INV-COMP-001..006`, `INV-STACK-001..005`, `INV-RTS-001..004`, `INV-HEAP-001..005`, `INV-FFI-001..003`, `INV-TEST-001..003`
  - [`PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`](PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md) — normative `.pkg-cas` v1 binary layout (`Header 128B + AuthPrefix 64B + TOC`, Sections 1–5, cold TOC tags); this PRD's §0/§2.1/§3.3/§6.4 use that layout verbatim
  - [`CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md`](CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md) — two-tier `(H_sem, H_mstg)` CAS, causal JFR, weak hidden-class hot eval
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — compiler driver, `ghcd` daemon, packaging pipeline
  - [`../adr/0012-dispatcher-execution-abi.md`](../adr/0012-dispatcher-execution-abi.md) — explicit `Fiber` stack ABI and `Loader.check` sandbox allowlist
  - [`../adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`](../adr/0013-inv-rts-004-confinement-and-thunk-ordering.md) — lock-free `VarHandle` thunk/blackhole and `throwTo` revert protocol (L1–L6)
  - [`../adr/0019-goal-0027-reachability-contract.md`](../adr/0019-goal-0027-reachability-contract.md) — `INV-HEAP-002`: administrative debug/IDE maps (including `SidecarShard`, `DebugStackSnapshot`, `EffectJournal`) hold zero semantic GC roots over guest closures once episodes end
  - [`../adr/0031-cas-condy-hidden-class-linking.md`](../adr/0031-cas-condy-hidden-class-linking.md) — `CasLinkBootstrap`, `CONDY_DESC`/`INDY_DESC`, weak hidden classes (no `ClassOption.STRONG`)
  - [`GotInfoLayout`](../../native-hs/got-info-table/GotInfoLayout.hs) — post-`TNTC` packed header, `InfoId` registry, `__ghc_entry_got` / `__ghc_info_table` split
  - [`MstgSccHasher.java`](../../jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java), [`SymbolSidecar.java`](../../jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java), [`CasHotEvalWorker.java`](../../jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java)
  - [`CoreSemHasher.hs`](../../native-hs/core-sem-cas/CoreSemHasher.hs), [`CoreSemCache.hs`](../../native-hs/core-sem-cas/CoreSemCache.hs)
  - [`DeclSccGraph.hs`](../../native-hs/decl-scc-frontend/DeclSccGraph.hs), [`WorkStealingDriver.hs`](../../native-hs/decl-scc-frontend/WorkStealingDriver.hs)
  - [`PureThCrossTarget.hs`](../../native-hs/pure-th/PureThCrossTarget.hs), [`PureThImpurityGate.hs`](../../native-hs/pure-th/PureThImpurityGate.hs)
  - [`Fiber.java`](../../jvm/rts/src/ghcjvm/rts/Fiber.java), [`Info.java`](../../jvm/rts/src/ghcjvm/rts/Info.java), [`Thunk.java`](../../jvm/rts/src/ghcjvm/rts/Thunk.java), [`ThunkUpdate.java`](../../jvm/rts/src/ghcjvm/rts/ThunkUpdate.java), [`Capability.java`](../../jvm/rts/src/ghcjvm/rts/Capability.java), [`Dispatcher.java`](../../jvm/rts/src/ghcjvm/rts/Dispatcher.java), [`CasAnchor.java`](../../jvm/rts/src/ghcjvm/rts/CasAnchor.java), [`CasLinkBootstrap.java`](../../jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java), [`CausalJfrTelemetry.java`](../../jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java)

---

## 0. Document conventions

`[Decision]` marks a normative choice this PRD makes. `[Verified Fact]` marks a claim checked against the listed source file in this worktree. `[Inference]` marks a reasoned extrapolation.

**Identity vs content hashes (normative — fixes `carbon#high` CRITICAL #1).** Three hashes/ids with disjoint roles; never conflated:

- `SymId = (UnitIdHash, ModSymIdx, NameSpaceTag, OccStrIdx)` is the **stable symbol identity** (`DefKey` in `SidecarShard`, §3.3). It is independent of every content hash and survives edits that change a declaration's body, signature, or unfolding. `[Verified Fact]` `CoreSemHasher.hs:332` (`encVarRef`, tag `0x13`) embeds callees' `H_sem` transitively, so keying symbol identity on `H_sem` would break symbol resolution whenever an implementation body changes — hence `DefKey` must never be `(H_sem, ProjIdx)`.
- `H_sig` is the **interface early-cutoff hash**: it hashes a declaration's exported signature, elaborated kind / `forall` binder visibility (`Specified` vs `Inferred` — load-bearing for `TypeApplications`, §3.2), `FixityEnv` entries (`FixityEnv` is hashed into `H_sig`), and `TyCon`/`Class` headers. `H_sig` is the **Wave-2 typechecking early-cutoff firewall**: when a callee's body changes but its `H_sig` is unchanged, callers are not re-typechecked.
- `H_sem` is the **transitive pre-inlining Core Merkle hash** (`CoreSemHasher.hashValueSccs`): a caller's `H_sem` embeds callees' `H_sem` via `encVarRef`. `H_sem` keys `Core2Core` inlining, `PropertyReceipt`s, and `H_mstg`. It is a Merkle computation evaluated lazily only where needed (inlining, receipts, backend input), never on the LSP cursor path.
- `H_mstg` is the post-`JstgOpt` backend hash (`MstgSccHasher`).

`DeclSCC` is a minimal Tarjan SCC over top-level surface declarations (see `DeclSccGraph.sccsOf`, `valueGraphFull`, `valueGraphCut`). `.pkg-cas` is the on-disk content-addressed store whose sections match [`PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`](PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md) verbatim: `Header (128B) + AuthPrefix (64B) + TOC`, `Section 1` (interned UTF-8 String, Module & Re-Export Pool), `Section 2` (SwissTable Symbol & Module Hash Index), `Section 3` (Coherence & Rewrite Index: Instances, Families, RULES, COMPLETE), `Section 4` (lazy per-`DeclSCC` interface table carrying `H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice`, `SrcSpanSlice`), `Section 5` (optional target `CodeAtom` / bytecode arena), plus optional cold TOC sections `"DOCS"` (Haddock slices for zero-`.haddock` LSP hover), `"HDRS"`, `"LINK"`, `"BKPK"` (see §6.4).

---

## 1. Executive summary & quantified SLOs

### 1.1 Why upstream HLS and legacy debuggers fail structurally

`[Inference]` Upstream Haskell Language Server (HLS) inherits three structural costs that no amount of tuning removes:

1. **Gigabyte resident state per session.** HLS loads full `.hi`/`.hie` artifacts plus Shake graphs per component; real-world reports cluster at `4–16 GB` RSS on large workspaces. Every keystroke risks re-typechecking a module and re-serializing `.hie` files plus SQLite `hiedb` index rows — disk churn that dominates P99 latency.
2. **Module-granularity invalidation.** GHC `.hi` fingerprints cascade recompilation over whole downstream modules when an unreferenced sibling changes. There is no `(H_sig, H_sem, H_mstg)` early-cutoff firewall: editing a comment or an unrelated binding still re-runs Rename/Typecheck/Core2Core over the module.
3. **`iserv` Template Haskell fragility.** TH splices evaluate out-of-process over a binary protocol tied to exact GHC/`.so` layout; version skew, cross-compilation, and sandboxing routinely break it. Debugging inherits the same mismatch: GDB/JDWP/JVMTI debug a Java/C machine, not lazy Haskell semantics — global deoptimization, `.text` patching, and strict watch evaluation destroy the program being observed.

Legacy GHCi/GDB/JDWP debugging fails on lazy programs for the same reason: the tool observes the wrong machine. JDWP forces whole-JVM deoptimization when any breakpoint is installed; GDB `INT3` rewrites `.text` (incompatible with `XOM`, ARM64 `PAC`/`BTI`, macOS `LC_CODE_SIGNATURE`); Variables/Watch panes strictly force thunks, mutating blackholes and hiding the laziness bug under inspection (see §4.1).

Autonomous coding agents (`muse`, `codex`, `claude`, `agy`) inherit a fourth failure mode: CLI `bash -> ghc` is stateless, untyped, and text-scraping (every probe is a cold process fork parsing human-readable errors), while UTF-16 LSP is a stateful human-cursor protocol (offsets, lenses, and presentation details waste agent tokens and break under concurrent speculative edits). Agents need a token-minimal, epoch-addressed, machine-checkable compiler surface instead — Part III (§5).

### 1.2 What `ghc` CLI | `ghcd --lsp` | `ghcd --dap` | `ghcd --mcp` are

`[Decision]` `ghcd` becomes the single resident engine for build, IDE, eval, debug, and agent synthesis. One process owns the content-addressed `(H_sig, H_sem, H_mstg)` store; **four thin protocol adapters** share it: `ghc` CLI batch builds (unchanged AOT default `--link-mode=aot`, plus machine-readable `ghc --diagnostics=json`, §5.6), `ghcd --lsp` (sub-millisecond LSP 3.17 endpoint), `ghcd --dap` (zero-deopt DAP endpoint with lazy-aware stepping and deterministic time-travel), and `ghcd --mcp` (agent-native JSON-RPC 2.0 tool surface over stdio or `127.0.0.1`/UDS `0600`, §5). This is the **Single Resident Engine Principle** (§2.2): the IDE never re-parses what the compiler already hashed, the debugger never recompiles what the IDE already checked, and the agent never re-forks what the daemon already knows.

### 1.3 Quantified SLOs (normative acceptance thresholds)

Measured on a reference 500-module / ~250k-LOC workspace, warm resident `ghcd`, pinned JDK 25 + GHC 9.14, Apple M1-class or equivalent x86-64 host per `docs/operations/RESOURCE-BUDGETS.md`. P50/P99 are per-keystroke steady-state after warmup.

| # | SLO | Target |
|---|---|---|
| S1 | Keystroke to local diagnostic (CST + incremental lex/parse of damaged chunk + `publishDiagnostics`) | P50 `< 2 ms`, P99 `< 8 ms` |
| S2 | `hover` / `completion` / `goto-definition` (warm cache hit, in-memory `SymbolSidecar` lookup) | P50 `< 5 ms`, P99 `< 20 ms` |
| S3 | `.hie` / `hiedb` disk churn per keystroke | `0 B` (no `.hie`, no SQLite on hot path) |
| S4 | Steady-state workspace RSS above shared `.pkg-cas` `mmap` pages | `< 512 MB` (cross-package nav zero-copy from `mmap` Section 4) |
| S5 | Live eval-lens turnaround for a changed expression (weak hidden-class link + bounded eval) | `< 1 ms` warm-`H_mstg` hit |
| S6 | JIT throughput on untraced `Fiber`s with a debug session attached | `0%` slowdown vs no-debugger baseline |
| S7 | Native-backend breakpoint toggle (one atomic 8-byte `__ghc_entry_got[infoId]` store) | `< 0.5 ms` end-to-end |
| S8 | `stepBack` / `reverseContinue` single-step latency | `< 1 ms` |
| S9 | Speculative in-memory `ghcd.speculate_patch` typecheck (overlay `DeclSCC` cone, no disk) | `< 5 ms` P50 for a single-decl agent edit |
| S10 | Disk writes during speculative agent exploration (pre-commit overlay lifetime) | `0 B` (overlay never flushes JSON/CAS to disk until `ghcd.commit_overlay`) |

Supporting budgets: full-workspace warm open `< 60 s` cold / `< 5 s` warm re-open; per-`DeclSCC` recheck `< 2 ms` median; causal telemetry off-path overhead `< 1%` when disabled (existing `CausalJfrTelemetry` C2-folded gate); 99.9% of keystrokes served without disk I/O.

---

## 2. Reuse matrix & architectural fit (`ghcd` unified engine)

### 2.1 Reuse matrix: exact components, what exists, and the delta

`[Verified Fact]` All left-column components below were read in this worktree. Reuse is mandatory; deltas are the only new code this PRD authorizes.

| Existing component | What already exists | Delta needed for LSP/DAP/MCP |
|---|---|---|
| `DeclSccGraph` (`typeSccGraph`, `valueGraphFull`, `valueGraphCut`, `sccsOf`, `sccLayers`, `spliceCone`, `verifyBoot`) | Unit-wide Tarjan `DeclSCC`s, type-signature cut-point graph, splice cones, `.hs-boot` redundancy check | Add incremental `DeclSCC` repair: module-root layout-aware chunk diff (§3.1) → surgically re-run Tarjan only on the damaged file region; persist `WorkspaceEpoch` → `DeclSCC` version map (§3.5). Add iterative Wave 1b `PureTH` splice staging + queried coherence footprints (§3.2) |
| `WorkStealingDriver` (`compileUnit`, `canonicalSccHash`) | Cut-point wave scheduling across N workers, surface `H_sem` bridge via `MstgCasHasher.sha256` | Add 4-tier priority queue (P0–P3) + cooperative cancellation tokens threaded through wave joins (§3.5) |
| `CoreSemHasher` (`hashValueSccs`, `hashTyConSccs`, `synthOptFacts`, `wlCanonicalOrder`) | Pre-inlining Core `H_sem`/`H_adt`, De Bruijn locals, `ExtSemRef`, `SelfEdge` + 1D WL refinement, `SourceNote` stripping, `encVarRef` transitive callee embedding | Add `H_sig` hasher (exported signature + elaborated kind/forall visibility + `FixityEnv` + `TyCon`/`Class` header) as the Wave-2 early-cutoff firewall; add unannotated-binding cone hashes for inferred-type invalidation + typed-hole query index over `H_sem` |
| `CoreSemCache` (`SemSummaryEntry`, `SemOptFacts`, `PropertyReceipt`, `lookupSemCache`, `semEntryPath`) | Immutable summaries keyed by transitive `H_sem`, `MVar` LRU + atomic JSON disk level, `costCenterIdFor` | `[Verified Fact]` Pre-simplifier `SemOptFacts` (`CoreSemCache.hs:128-141`) leaves strictness/CPR fields `Nothing`/empty. Split into two stages (§3.3, §5.4): Stage A `Wave2SigFacts` (`< 2 ms`, synchronous) + Stage B `LoweredPerfFacts` (cached asynchronously by `H_sem`, post-`DmdAnal`/`MstgOpt`). Add LSP fast path: lock-free epoch-pinned read + two-stage `hover` renderer. Promotion to the persistent cache happens only at `ghcd.commit_overlay` (S10) |
| `MstgSccHasher` (Tarjan, `ExtRef`, `MutualRef`, `AdconRef`, tick convention `source <file>:<sl>:<sc>:<el>:<ec>`) | Canonical `H_mstg`, binder-key UTF-8 order, domain tags `CAS-*-v1` | No hash change; add `FileId`-stable span interning so `SymbolSidecar` interval queries survive line shifts |
| `SymbolSidecar` (`SymbolEntry`, `SourceSpan`, `SccAddress`, `lexicalCostCenterId`) | Per-binder spans + tick tags, `H_mstg`-derived cost-center IDs | Grow into the IDE index keyed by stable `SymId` (never `H_sem`, §0): per-SCC immutable `SidecarShard` (`DefKey = SymId -> SmallVec<RefSite>`, interval span tree per `FileId`), atomic epoch swap, `mmap` Section 4 zero-copy reader |
| `PureThCrossTarget` / `PureThImpurityGate` / `PureThCasCache` | Zero-`iserv` in-process BCOv2 splice eval, fail-closed impurity gate, `(spliceExpr_H_sem, reifiedEnv_H_sem)` cache | Add expansion-view renderer (splice → materialized decls with gate diagnostics) + eval-lens entry using the same cache key; enforce fail-closed `PureThImpurityGate` on speculative agent splices (§5.1) |
| `CasHotEvalWorker` (+ `CasHiddenLoader`, `CasLinkBootstrap`, `CasAnchor`) | `--eval-cas` stdin protocol, changed-SCC-only compile, weak hidden classes, `CONDY_DESC`/`INDY_DESC` linkage, `EvalBudget` sandbox | Add persistent in-`ghcd` worker (no stdin round-trip), `-- >>>` lens protocol keyed by `(H_sem, seed)`, `AllocationCounterOps` + restricted-FS/no-net enforcement per lens; per-`EvalEpisode` isolated `CafRegistry` so concurrent agents' QuickCheck runs cannot poison shared mutable CAFs (§5.1); speculative overlays share the parent `CasHiddenLoader` but never flush to disk (S10) |
| `Fiber` (+ `ThunkUpdate`, `CatchFrame`, `PromptFrame`, `Capability.tailBudget`, `Dispatcher.run`) | Explicit Haskell stack, `$direct`/`$jvmDirect` bounded accelerators (`MAX_JVM_DIRECT_DEPTH = 64`, `TAIL_BUDGET` 16–32), safe-point-only async delivery | Add `POLL_DEBUG_BIT` to `pollFlags` + trapped-`lexicalCostCenterId`/`infoId` bitset; `DapRuntimeGate` (`SwitchPoint`-backed, C2-folded) bounce for stepping/trappped fibers only (§4.2). Add `ShadowEvalContext` carrier + `PureFenceAbort` gate (§4.3), all-stop `DebugStackSnapshot` + `ThunkRevertJournal` (§4.5) |
| `Info` (`lexicalCostCenterId`, `unwindKind`, `thunkBlock`, frame layouts) | Zero-per-thunk cost-center storage on the shared static descriptor; `0L` = synthetic | Add `debugFlags` bitmask (`TRAP_ENTRY`, `TRAP_FORCE`) + `withDebugFlags` copy; trapped `Info`s resolve through the `DapRuntimeGate` bounce table, never `CasAnchor` `CONSTANT_Dynamic` call-site swaps (§4.2) |
| `CausalJfrTelemetry` (`ThunkForceEvent`, `SpaceLeakDetectedEvent`, `CostCenterSymbol`, C2-folded `isEnabledFast` gate) | Producer/consumer attribution (`currentCostCenterId`, `activeThunkUpdateDepth`), chunk-periodic `SymbolDictionaryEvent` | `DapRuntimeGate.isArmedFast()` is modeled directly on `CausalJfrTelemetry.isEnabledFast()` (`[Verified Fact]` `MutableCallSite`-backed C2-folded gate). Add bidirectional IDE diagnostic projection: `SpaceLeakDetectedEvent` → two LSP diagnostics (producer line + consumer line) + `codeLens` allocation badge |
| `GotInfoLayout` (`InfoId`, `packClosureHeader`, `__ghc_entry_got` index, `__ghc_info_table` cold array) | Post-`TNTC` 64-bit header `(infoId << 32) \| (conTag << 8) \| kind`, `.text`-pure indirect entry, cold metadata split | Add `@rts_dap_trampoline` GOT slot convention + atomic-toggle helper; native targets keep `__ghc_entry_got` in a writable `.data` page (no full `BIND_NOW`/`RELRO` lock while `--dap`/hot-swap is enabled) and re-sign pointers (`paciza`/`autia`) on `arm64e` PAC platforms (§4.2) |
| `.pkg-cas` `mmap` store | Content-addressed blobs keyed by `(H_sem, H_mstg)` (plan §3–5) | Formalize `mmap` layout per companion PRD verbatim (§0, §6.4): Section 4 = per-`DeclSCC` interface table (`H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice`, `SrcSpanSlice`) for zero-copy cross-package goto-def; cold TOC `"DOCS"` feeds zero-`.haddock` hover |

### 2.2 The Single Resident Engine Principle

`[Decision]` One `ghcd` process owns all compilation state. The CLI, LSP, DAP, and MCP surfaces are thin protocol adapters over the same in-memory `(H_sig, H_sem, H_mstg)` store and the same `.pkg-cas` `mmap`:

- `ghc --make` inserts `DeclSCC → H_sig → H_sem → H_mstg → artifact` entries; `ghcd --lsp` reads them for hover/goto/completion and inserts fine-grained edit deltas; `ghcd --dap` reads them for breakpoint resolution (`SourceSpan → infoId → Info`) and writes back only `PropertyReceipt`s and `EffectJournal` checkpoints; `ghcd --mcp` branches them into speculative `WorkspaceEpoch` DAG overlays (§5.1) and promotes entries to the persistent cache only at `ghcd.commit_overlay`.
- `INV-COMP-006` holds end to end: Haskell / JVM / C only. No Python on any hot path; no `iserv` subprocess; no Node sidecar. The existing `boot-validator-sandbox` proof pattern (poisoned-`PATH` with failing `python`/`iserv` shims still green) is extended to cover `--lsp`, `--dap`, `--mcp`, and `ghc --diagnostics=json` startup.
- Memory is shared, not quadrupled: workspace RSS above shared `mmap` pages stays `< 512 MB` (S4) because all four surfaces point at the same immutable `SidecarShard`s and CAS blobs instead of each holding `.hi`/`.hie` copies. Per `[../adr/0019-goal-0027-reachability-contract.md](../adr/0019-goal-0027-reachability-contract.md)` (`INV-HEAP-002`), administrative debug/IDE maps (`SidecarShard` epoch tables, `DebugStackSnapshot` ring, `EffectJournal`, agent overlay indexes) are explicitly classified as non-semantic roots: they hold zero semantic GC roots over guest closures once their episode ends.
- `ghc --diagnostics=json` (§5.6) is the batch counterpart of the resident surfaces: same `GHC-xxxxx` codes, same spans, same machine-applicable fixes — so agents get identical diagnostics with or without a live `ghcd`.

---

## 3. Part I — `ghcd --lsp`: sub-millisecond content-addressed language server

### 3.1 Error-tolerant layout-checkpointed Green CST (`GreenCst` + incremental lexer/parser)

**Haskell parsing is hostile to naive incrementality.** `[Decision]` The frontend must handle all of the following without ever failing the whole file: the indentation-sensitive offside rule (`where`/`let`/`do`/`of`, plus `mdo`/`rec`/`case` arms), multiline strings and `QuasiQuotes` (`[qq|...|]` bodies are opaque token islands), `CPP` conditionals (`#if`/`#else`/`#endif` change token streams per configuration), pragmas (`{-# ... #-}`, `{-# LANGUAGE ... #-}`), Haddock comments, and fixity-directed re-association (operator precedence is only known after scope resolution, so parse trees must be re-shapeable without re-lexing). `[Verified Fact]` Naive column-0 chunking is unsound: top-level declarations may sit at an indented module-body column, explicit-brace modules (`module M where { f = ...; g = ... }`) place declarations anywhere, `{-# INLINE f #-}` opens with `{-#` exactly like a block comment, `{-# LINE #-}` / `{-# COLUMN #-}` rewrite source spans downstream, multiline strings and `\ ... \` string gaps suspend layout, `[qq|...|]` islands are opaque, and a `#define` edit changes token streams in chunks whose bytes never changed.

**Design — Module-Root Indentation-Aware Block Chunking.** `[Decision]` Chunking is rooted at the module body's top-level layout column, not column 0:

1. The lexer first recovers the module header (`module M ... where`, possibly with an explicit `{ ; }` brace group). The module body's top-level layout column is the offside column established by `where` (which may be indented) or, for explicit-brace modules, chunk boundaries are the `;` separators at brace depth 0 of the module group. A chunk boundary is a token at the module-body layout column (or such a `;`) that is not inside any lexical island below.
2. **Lexer mode stack (normative).** The scanner tracks a mode stack across nested `{- ... -}` block comments (nesting depth counted, so `{-# INLINE f #-}` never misparses as a comment open), `{-# ... #-}` pragmas (coordinate pragmas `{-# LINE #-}` / `{-# COLUMN #-}` recorded as span rewrites applied by all downstream stages, never ignored), multiline strings and `\ ... \` string gaps (layout suspended), and `[qq|...|]` QuasiQuote islands (opaque token runs; unicode brackets distinguished from ASCII `|`/quotes by the lexer, never by byte scan).
3. **`NativeHsCpp` per-chunk macro dependency masks.** `CPP` runs as a real preprocessing stage (`NativeHsCpp`), not a byte filter: each chunk records the `#if`/`#define` macro cone its token stream depends on. Inactive `#if` branches are retained as dimmed CST nodes (syntax tokens stay navigable; their `DeclSCC`s are marked inactive, never checked). Editing a `#define` invalidates exactly the chunks whose dependency mask intersects the macro — including chunks whose own bytes never changed.
4. **`FlatInfixChain` green nodes.** Infix expressions, patterns, AND types parse into flat `FlatInfixChain` green nodes carrying unresolved operator names. Re-association runs as a separate pass *after* rename using the `(imported ∪ local) FixityEnv`; changing any fixity declaration (local or imported) re-runs only the affected chain spines. `[Decision]` `FixityEnv` is hashed into `H_sig` (§0): a fixity-only edit changes `H_sig` without touching bodies, so Wave 2 re-checks exactly the operator's use cone.

Each chunk carries its raw token vector, layout-checkpoint stack (offside column + context kind at chunk entry), CPP configuration mask + macro dependency mask, and content hash. On `textDocument/didChange`, only chunks intersecting the damage range are re-lexed; layout checkpoints of following chunks are compared, and re-lexing stops at the first chunk whose entry checkpoint is unchanged (bounded damage repair, typically 1–3 chunks).

**Design — immutable Green CST with typed recovery nodes.** `[Decision]` The concrete syntax tree is an immutable green tree (`GreenCst`): interior nodes hold only kind + width + child hashes, so unchanged subtrees are shared by pointer across epochs (`O(1)` clone on edit, structural sharing for the 99% unchanged file). Mid-keystroke breakage is represented, never thrown:

- `ExprHole`, `TypeHole`, `PatHole` for incomplete brackets, lambdas, `do`-blocks, and operator sections.
- `DeclErrorStub` for a declaration chunk that fails to parse: it preserves the chunk span, the successfully parsed prefix, and the first error, while sibling chunks keep their full `DeclSCC`s, `H_sig`/`H_sem` values, types, and completions. An unparseable inactive `#if` branch is a dimmed stub by construction, never a file-wide error.
- Quasi-quote and `TemplateHaskell` splice bodies that do not parse become opaque islands with their raw text retained, so a broken splice body never poisons the rest of the file.

Acceptance: typing inside `foo = [1,` leaves `bar`, `baz` hovers/completions/goto intact; unclosed `[qq|`, unterminated `{-#`, half-typed `do` blocks, an indented-`where` module body, an explicit-brace module, and a `#define` edit each produce at most one `DeclErrorStub` (or dimmed branch) plus continued service on all other chunks; a fixity edit re-associates only affected chains.

### 3.2 Two-wave sealed-header + per-`DeclSCC` incremental typechecking (+ Wave 1b iterative `PureTH` staging)

`[Decision]` Typechecking follows the existing `DeclSccGraph` two-wave split, extended to IDE latency, with an iterative Wave 1b for top-level splices.

**Wave 1 — unit-wide header checking and deterministic `InstanceEnv` sealing.** All `data`/`newtype`/`type`/`class`/`type family` headers plus `instance` heads across every file form `TypeDeclSCC`s (`typeSccGraph`). They are checked once per epoch; the resulting `TyCon` environment and coherence-checked `InstanceEnv` are then sealed (immutable snapshot + deterministic ordering). Header edits (adding a constructor, changing a superclass, adding an orphan instance) bump the epoch and re-run Wave 1 for the affected `TypeDeclSCC` only; sealed-instance coherence failures are reported as workspace diagnostics with both conflicting instance spans. Non-header (RHS body) edits never re-run Wave 1.

**Wave 1b — iterative `PureTH` top-level splice staging (normative).** Top-level declaration splices (`$(makeLenses ''Foo)`) partition the module into declaration groups: everything above and below a splice group is parsed, but symbol resolution cannot complete because the splice materializes unknown `TyCon`/`Instance`/value declarations. `[Decision]` `ghcd` evaluates each top-level splice's minimal `spliceCone` (existing `DeclSccGraph.spliceCone`) in-process via `PureTH` (`0` `iserv`: no subprocess, no `.so` layout coupling) against the Wave-1-sealed headers, materializes the synthesized declarations, and re-seals Wave 1 before Wave 2 begins. Splices iterate to fixpoint within a fuel bound (default 3 rounds; exceeding fuel is a workspace diagnostic naming the splice span, and the group stays a `DeclErrorStub` without poisoning siblings). Speculative agent splices additionally pass the fail-closed `PureThImpurityGate` (§5.1): no `runIO`, no `qAddDependentFile`, no foreign imports unless pre-approved.

**Wave 2 — value `DeclSCC` checking with signature cut-points.** Value checking runs over `valueGraphCut`: an edge caller → callee is dropped whenever the callee's top-level signature is a valid cut-point. **Exact cut-point eligibility rule (normative):** a top-level signature `f :: T` is a valid Wave-2 cut-point **iff** (a) it contains zero `PartialTypeSignatures` wildcards (`_`) and zero extra-constraints wildcards, and (b) its kind and all `forall` binder visibilities (`Specified` vs `Inferred` — load-bearing for `TypeApplications` `@a`, which instantiates only `Inferred` binders) are fully elaborated against sealed Wave-1 headers. A partial signature or signature-only declaration failing either clause stays in `valueGraphFull` (callers see its inferred metavariables, never a frozen lie). Valid cut-points freeze `f`'s entry in the sealed signature environment up front, so callers check concurrently with `f`'s RHS on independent workers via `WorkStealingDriver`. Consequences, all normative:

- RHS body edits behind a valid cut-point re-check *only* `f`'s own `DeclSCC` (body vs. declared type + `H_sem`/`H_mstg` recompute); `0` caller re-typechecks unless `H_sig` changed. If the new `H_sem` equals the old one (α-equivalent or comment-only edit), downstream `CoreSemCache` summaries hit and nothing further happens — the `H_sig` firewall stops callers, the `H_sem` firewall stops codegen.
- Unannotated bindings keep inferred-type DAG edges from the *full* graph (`valueGraphFull`): when `g` (no signature) changes generalized polytype, the inferred-type cone (all transitive callers that copied `g`'s scheme) is re-checked. Cone hashes version this precisely so over-invalidation is a bug, not a policy.
- **Queried coherence footprint (normative).** Each Wave-2 `DeclSCC` records the exact `(ClassId, FamTyConId)` buckets it queried during typechecking and family reduction (including transitively imported and sibling-file instances). Adding, removing, or changing a class/family instance invalidates exactly the `DeclSCC`s whose footprint intersects the change — an added instance can break coherence of an unrelated module, so footprint matching is exact, never module-granular. Closed type-family equation ordering is part of the `FamTyConId` footprint key. `COMPLETE` pragma edits re-run only the pattern-match coverage checker for the affected `DeclSCC`s: they change diagnostics, never `H_sem` or codegen.
- Typed holes (`_`) and `DeclErrorStub` bodies check as `TypeHole` constraints; ranked hole-fit synthesis queries `CoreSemCache` + `.pkg-cas` by expected type modulo α-renaming, returning in-scope locals first, then package exports by `(H_sem)` popularity (§5.3 exposes this to agents).

**Propagation rule summary:** header edit → Wave 1 reseal + Wave 2 cone of that type; splice edit → Wave 1b re-stage of that splice group + dependent reseal; signature-frozen RHS edit → single `DeclSCC`; unannotated edit → inferred cone; instance/family edit → exact coherence-footprint intersection; `COMPLETE` edit → coverage recheck only; comment/whitespace edit → no recheck (hash-equal).

### 3.3 In-memory `SymbolSidecar` inverted index (eliminating `.hie` and `hiedb`)

`[Decision]` No `.hie` files are ever written on the LSP hot path (S3: `0 B`); no SQLite process exists. The index is a set of immutable per-SCC `SidecarShard`s swapped atomically per epoch, keyed by stable `SymId` (§0 — never `H_sem`):

```haskell
type FileId  = Word32            -- interner key, stable across line shifts
type SymId   = (UnitIdHash, ModSymIdx, NameSpaceTag, OccStrIdx)
type DefKey  = SymId             -- stable symbol identity across edits
data RefSite = RefSite { refFile :: !FileId, refSpan :: !Span, refKind :: !RefKind }
data SidecarShard = SidecarShard
  { shardDefs  :: !(Map DefKey [SourceSpan])       -- definition sites
  , shardRefs  :: !(Map DefKey (SmallVec RefSite)) -- all use sites
  , shardSpans :: !(Map FileId (IntervalTree Span AstNode)) -- cursor -> node/type/DefKey
  , shardTypes :: !(Map NodeId (Type, Wave2SigFacts)) -- instantiated type + Stage-A facts
  }
```

- Cursor queries (`hover`, `definition`) do one interval-tree stab per open file (`O(log n)`), then one hash lookup. Cross-package goto jumps zero-copy into `.pkg-cas` `mmap` Section 4 span slices (`SrcSpanSlice`) using the same `SccAddress`.
- When a `DeclSCC` recompiles, only its shard is rebuilt; the epoch map (`Map SymId SidecarShard`, persistent HAMT) swaps that entry atomically — readers on the old epoch finish lock-free. A body-only edit changes `H_sem` but keeps `SymId`: refs stay valid with zero re-indexing.
- **Two-stage optimization facts (normative — fixes `carbon#high` CRITICAL #2).** `[Verified Fact]` Pre-simplifier `SemOptFacts` (`CoreSemCache.hs:128-141`) leaves one-shot/strictness lists empty and CPR `Nothing`: the simplifier has not run yet, so rendering strictness/demand/CPR from Stage-A facts would fabricate data. Facts are therefore split:
  - **Stage A — `Wave2SigFacts` (`< 2 ms`, synchronous, always available):** instantiated type, manifest value-lambda arity, `InlinePragma`, `FixityEnv` entry. This is what cursor `hover` renders immediately.
  - **Stage B — `LoweredPerfFacts` (cached asynchronously by `H_sem`, available post-`DmdAnal` + `MstgOpt`):** `DemandSig`, `CprSig`, `TagSig`, lowered worker tier (`$unboxed` / `$pureRec` / `$jvmDirect` vs boxed fallback **plus the exact `RefusalHistogram` refusal code** naming why admission failed), `AllocationCounterOps` bytes/call, and `SpaceLeakDetectedEvent` provenance. `hover` upgrades in place when Stage B lands; `ghcd.audit_perf_facts` (§5.4) reads the same record agents query.
- Supported LSP 3.17 surface (normative): `textDocument/publishDiagnostics` (push) + `textDocument/diagnostic` (pull), `hover` (instantiated type + Stage-A facts immediately, Stage-B `LoweredPerfFacts` on arrival), `completion` (scope + type-directed + auto-import edits), `definition` / `typeDefinition` / `implementation`, `references`, `rename` (workspace-wide across `DeclSCC`s with preview), `inlayHint` (inferred top-level sigs, `@a` type applications, causal thunk-allocation badges), `codeAction` (add missing signature, fill typed hole, split case by constructor, fix strictness leak via `foldl → foldl'`-class rewrite with `SpaceLeak` evidence link), `semanticTokens/full/delta`, `codeLens` (eval lenses §3.4, property receipts, allocation badges).

### 3.4 Live eval, `PureTH` expansion view, QuickCheck receipts & causal space-leak lenses

`[Decision]` Every `-- >>>` comment, every `prop_*` property, and every `$(splice)` site becomes a lens backed by the *same* content-addressed evaluator — never by `iserv`.

- **Eval path:** the lens `DeclSCC` hashes to `(H_sem, seed)`; on a `CoreSemCache` hit the cached value renders in `< 1 ms` (S5). On miss, the in-`ghcd` successor of `CasHotEvalWorker` compiles only changed SCCs, links weak hidden classes (ADR 0031, `ClassOption.STRONG` omitted, `Loader.check` verified), and evaluates in a fresh `Fiber` under fuel + `AllocationCounterOps` + wall-time + restricted-FS/no-network sandbox. Unchanged properties never re-run: their `PropertyReceipt` in `SemSummaryEntry` is keyed by `(H_sem, seed)`.
- **`PureTH` expansion view:** hovering a splice shows the impurity-gate verdict (`PureThImpurityGate`: fail-closed category + remediation), the reified environment hash, and the expanded declarations as a collapsible diff. Forbidden effects (`CatFileIO`, `CatNetworkIO`, `CatIservRpc`, …) render as diagnostics with the exact `(line, col, category, symbol)` the gate produced.
- **Space-leak lenses:** `SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` projects to *two* IDE diagnostics — one on the thunk-allocating line (producer, via `lexicalCostCenterId → SourceSpan`), one on the forcing accumulator line (consumer) — plus a `codeLens` allocation badge on the producer. `hover` on either end shows the `Module.fn (file:line)` resolution from `CostCenterSymbol.display()` and the depth threshold `K`.

### 3.5 Snapshot epochs, lock-free cancellation & priority work-stealing

`[Decision]` Every `didChange` creates an immutable `WorkspaceEpoch` (salsa-style monotonically increasing revision + content hashes of damaged chunks). All queries take the epoch they started with; newer edits never mutate data under a running query. The `H_sig`/`H_sem` early-cutoff firewall means most epochs change only a handful of `DeclSCC`s.

- **Cooperative cancellation:** lexer, parser, Wave 1/1b/2, and per-`DeclSCC` lowering poll the epoch token at chunk/`DeclSCC` boundaries. A newer `didChange` abandons superseded waves without locks; abandoned work holds no exclusive resources.
- **4-tier priority queue** (extends `WorkStealingDriver` wave joins): P0 cursor hover/completion/goto-def (preempts everything, bounded `< 5 ms`); P1 active-buffer diagnostics; P2 open-tab cone (visible files' transitive `DeclSCC`s); P3 workspace background (full re-seal verification, property lenses, cross-package indexing). Lower tiers steal from higher-tier idle workers only; P0 never waits on P3.

---

## 4. Part II — `ghcd --dap`: zero-deopt lazy, concurrent & time-travel debug server

### 4.1 Why standard debuggers fail on lazy Haskell & managed JITs

1. **JDWP/JVMTI global deoptimization.** Installing one Java breakpoint deoptimizes compiled frames process-wide and disables C2/Graal inlining assumptions around the site. On a lazy runtime where every thunk enters through `Dispatcher` + `$jvmDirect` accelerators, this collapses the exact fast path under test — the profiled program is no longer the shipped program (`INV-STACK-004` accelerators exist precisely to be droppable per-`Fiber`, not globally).
2. **Java stack ≠ Haskell stack (`INV-STACK-001..005`).** JVMTI frames show `Dispatcher.run` + block methods; they cannot show `CaseCont`, `ThunkUpdate`, `CatchFrame`, or `PromptFrame` because those live on the explicit `Fiber` stack. Stepping Java bytecode steps the trampoline, not the reduction.
3. **GDB `INT3` `.text` mutation vs modern hardening.** Rewriting executable bytes with breakpoints violates execute-only memory (`XOM`), ARM64 pointer authentication + branch target identification (`PAC`/`BTI`), and macOS ad-hoc codesigning (`LC_CODE_SIGNATURE`): the debuggee either crashes on signing validation or silently loses hardware CFI. Post-`TNTC` backends keep `.text` 100% pure instructions with all dispatch through `__ghc_entry_got` exactly so debuggers never touch code pages.
4. **Heisenbug thunk mutation during inspection.** A strict Variables/Watch pane that calls `Thunk.claim`/`force` on the paused application's thunks: blackholes appear, `ThunkUpdate` frames publish indirections, blocked fibers wake, `<<loop>>` diagnostics fire — the act of looking changes the result and the schedule (`INV-RTS-002`, ADR 0013 L1–L6). Correct tooling must default to peek-without-forcing (§4.3).

### 4.2 Zero-overhead `DapRuntimeGate` breakpoints & stepping (`INV-STACK-001..005` + `GotInfoLayout`)

`[Verified Fact]` Three naive designs are all wrong: (a) `CasAnchor` swaps `CONSTANT_Dynamic` call sites — but `CasAnchor` is a one-time minter/lookup, not a retargetable call-site table; (b) `tailBudget = 0` alone cannot intercept `$jvmDirect`/`$pureRec` prologues — the tail budget governs tail-link depth, not direct-call entry; (c) a plain `if (debugMode)` branch in every prologue costs cycles on the fast path forever.

**JVM backend — `DapRuntimeGate` + `SwitchPoint` + `POLL_DEBUG_BIT` (normative, fixes `carbon#high` CRITICAL #3).** `[Decision]` The gate is modeled directly on `CausalJfrTelemetry.isEnabledFast()` (`[Verified Fact]`: `MutableCallSite`-backed, C2/Graal constant-folds the guard away while unarmed):

- A JVM `SwitchPoint` / `MutableCallSite` backs one global constant boolean `DapRuntimeGate.isArmedFast()`. When no `--dap` trap/stepper is armed, C2/Graal constant-folds it to **zero machine instructions** — `0%` overhead guaranteed (S6), not a branch-predicted check.
- Per-`Fiber` `pollFlags |= POLL_DEBUG_BIT` marks stepping fibers, combined with a trapped-`lexicalCostCenterId` / `infoId` bitset for trapped closures.
- `$jvmDirect`, `$pureRec`, and `$direct` prologues emit exactly one guarded bounce: `if (DapRuntimeGate.isArmedFast() && DapRuntimeGate.shouldBounce(fiber, ccId)) return bounceToDebugSlowLoop();` — bouncing cleanly to `Dispatcher`'s debug-aware slow loop (`INV-STACK-004`) *only* for stepping `Fiber`s or trapped closures, leaving untraced `Fiber`s on the fast path. Arming the debugger deoptimizes only debugger-dependent nmethods once (via the `SwitchPoint` invalidation + `MutableCallSite.syncAll` fence), never per breakpoint toggle.
- `Info.debugFlags` (`TRAP_ENTRY = 1` entry trap, `TRAP_FORCE = 2` force trap, on the immutable descriptor family alongside `lexicalCostCenterId`, set via `withDebugFlags` copy) selects *which* closures trap; the gate selects *whether* trapping costs anything at all.

**Native backends (Mach-O, ELF, PE-COFF) & CLR/WasmGC.** `[Decision]` Breakpoints are one atomic 8-byte store to `__ghc_entry_got[infoId]`: a trapped closure's GOT slot points at `@rts_dap_trampoline` (records `infoId` + `Fiber` id, parks the fiber, notifies DAP), while untrapped slots point at the direct entry. `0` `.text` mutations, so `XOM` / ARM64 `PAC`+`BTI` / macOS codesign stay clean; toggle completes in `< 0.5 ms` (S7). `__ghc_entry_got` resides in a writable `.data` page — the toolchain omits the full `BIND_NOW`/`RELRO` lock only while `--dap` / hot-swap is enabled (sealed AOT binaries keep full RELRO) — and re-signs pointers (`paciza` on install, `autia` on entry) on `arm64e` PAC-enabled platforms. CLR uses an equivalent indirect-call slot; WasmGC a table-index swap.

**Lazy-aware stepping semantics (normative DAP mapping).** Haskell reductions, not machine instructions, are the step unit:

- `stepIn` — enter the function application under the cursor, or force the next demanded thunk if the cursor is on a thunk reference.
- `next` (`stepOver`) — advance to the next reduction at the current `Fiber` frame depth (sibling case-alternative / next bind, never descending into a forced thunk).
- `stepOut` — run until the current `CaseCont` / `ThunkUpdate` / frame returns WHNF to its caller.
- `stepDemand` (novel Haskell-native DAP extension, `stepDemand` request) — jump directly to the next `ThunkUpdate` force along the current lazy chain: from a consumer demand site to the thunk whose evaluation it triggers, skipping all intermediate strict plumbing. Implemented by following the `Fiber` causal `ThunkUpdate` chain + `currentCostCenterId` provenance, not by single-stepping machine code.

### 4.3 Non-strict heap inspection ("peek without forcing") & transactional watch evaluation

**Default Variables/Scopes rendering never forces.** `[Decision]` Inspecting a paused `Fiber` walks heap closures with zero `Thunk.claim` mutation: `Con.*` fields render positionally, primitives by value, `Pap` partial args as applied prefix, `ByteArray#` as bounded slices, `MVar#`/`TVar#` as state + blocked-fiber list, and unevaluated thunks as `<thunk: Module.fn (File.hs:L:C)>` plus free-variable environment `(fv_0..fv_k)` resolved via `SymbolSidecar` spans. No `VarHandle` CAS fires; blackhole ownership is untouched.

**Transactional `ShadowEvalContext` + `PureFenceAbort` (normative — fixes `carbon#high` CRITICAL #4).** `[Verified Fact]` A watch expression evaluated naively on a shadow fiber races paused application fibers: if a pre-existing thunk is blackholed by a paused `Fiber` (`UNEVAL_SENTINEL` replaced by a claim marker), calling `Thunk.enter`/`claim` from the watch fiber deadlocks against the owner or duplicates work; and a watch that mutates a pre-existing `MutVar#` corrupts the very program under observation. `[Decision]` Every watch expression therefore runs on an isolated child `Fiber` carrying a non-null `ShadowEvalContext(watchEpochId)` with three rules:

1. **Pre-existing heap `Thunk`s are strictly read-only.** The shadow `Fiber` never calls `Thunk.claim` or `Thunk.clearEnv` on a pre-existing thunk. If the thunk holds `UNEVAL_SENTINEL`, the shadow fiber evaluates its code body using its free-var fields and records the WHNF result in its private `shadowMemo :: IdentityHashMap<Thunk, Closure>` (never publishing an indirection). If the thunk is currently blackholed by a paused application `Fiber`, the shadow fiber either reads the saved env (when the claim recorded one) or immediately reports `<blackholed by paused Fiber #k>` instead of deadlocking or duplicating work.
2. **Allocations created *during* `watchEpochId` operate normally**: fresh thunks claimed, forced, and updated by the shadow fiber follow the standard L1–L6 protocol within the shadow episode; its `shadowMemo` and fresh-heap writes are discarded whole on resume/step.
3. **Pure-fence effect gate.** Any attempt by a shadow watch `Fiber` to mutate a pre-existing `MutVar#`/`MutableByteArray#`/`SmallMutableArray#`, contend on an `MVar#`/`TVar#`, or invoke impure FFI/`IO` aborts deterministically with `PureFenceAbort(primop, span)`, rendered as `<effectful watch blocked: writeMutVar# — click Force In-Place to execute>`.

**Explicit Watch / Force modes (user-gated):**

1. *Shadow / Isolated Force (default for Watch expressions).* As above: transactional, copy-on-write, discarded on resume/step; paused application `Fiber`s, blackhole owners, and waiter lists are unaffected — ADR 0013 L1–L6 preserved by construction.
2. *In-Place Force (explicit user action only).* A confirmed UI gesture evaluates the thunk on the real graph with normal `ThunkUpdate` memoization. The DAP log records the forced `SymId` so the Heisen-risk is auditable.

### 4.4 Dual causal stack traces & multi-`Fiber` concurrency (`INV-RTS-001..002`)

`[Decision]` DAP `threads` are Haskell `Fiber`s, not OS threads: each entry carries `ThreadId`, label, masking state (`Unmasked` / `MaskedInterruptible` / `MaskedUninterruptible`), and blocked-on info (`MVar` owner, `STM` retry set, `Blackhole` owner-`Fiber` with cycle visualization for `<<loop>>`).

`stackTrace` returns **dual frames** per `Fiber`:

- *Active continuation stack* — the real `Fiber` frames (`CaseCont`, `ThunkUpdate` with claimed-thunk link, `CatchFrame`, `PromptFrame`/delimited-cont markers). Zero JVM/C frames appear; the Java carrier is never shown.
- *Lexical producer provenance* — per frame, the `Info.lexicalCostCenterId → CostCenterSymbol.display()` chain (`Module.binder (file:line)`), so a deep `ThunkUpdate` tower reads as the demand path that built it, not as identical trampoline addresses.

`throwTo` delivery, masking, interruptibility, blackhole update, and `noDuplicate#` follow `INV-RTS-002` exactly under debugger control: async exceptions still deliver only at semantic safe points when the target mask permits; `POLL_DEBUG_BIT` never introduces a new delivery point, it only exposes existing ones.

### 4.5 Deterministic time-travel debugging (`stepBack`, `reverseContinue`)

`[Verified Fact]` Raw `ContinuationCapture` (`cloneStack#`) cannot snapshot lazy stacks: its capture scan explicitly rejects `ThunkUpdate` (and other mutable/structural) frames. `[Decision]` Time-travel therefore uses a dedicated `DebugStackSnapshot` mechanism, paired with a `ThunkRevertJournal`, under an all-stop deterministic epoch mode (normative — fixes `carbon#high` CRITICAL #5):

- **`DebugStackSnapshot`:** clones the full `Fiber` frame + pointer/primitive stack arrays *including* `ThunkUpdate`, `CatchFrame`, and `MaskFrame` frames, plus live registers and causal arrays. Snapshots are taken every `K` reductions (adaptive: `K = 64` in strict loops, every `ThunkUpdate` push in lazy regions). Ring buffer of the last `N = 4096` checkpoints per debugged `Fiber` (`< 1 ms` restore, S8).
- **`ThunkRevertJournal`:** logs `(thunkRef, savedFreeVars[], prevHeaderState)` *before* `Thunk.claim` / `SingleEntry` `clearEnv` whenever time-travel recording is enabled — so `stepBack` restores both `Fiber` stacks *and* reverts `UNEVAL_SENTINEL` thunk environments cleanly, with no false `<<loop>>` (orphaned blackhole on re-entry) and no `NullPointerException` (cleared env replayed). SingleEntry thunks are journaled before env clearing and restored on replay.
- **All-stop deterministic epoch mode:** rolling back one fiber while others keep mutating shared state is incoherent. Time-travel parks *all* `Fiber`s at the next safe point, replays the global journal sequence deterministically, and external FFI/`IO` fences the epoch (`INV-FFI-002` classification): `reverseContinue` stops loudly at the fence (syscall site + classification) instead of silently diverging. `EffectJournal` records deterministic `MutVar#`/`MVar` writes as `(sequence#, location, old, new)`; reverse steps replay the journal backwards. Per `[../adr/0019-goal-0027-reachability-contract.md](../adr/0019-goal-0027-reachability-contract.md)` (`INV-HEAP-002`), snapshot and journal tables are administrative non-semantic roots: they pin nothing once the debug episode ends.
- **Wrong-choice localization:** stepping back across lazy reductions re-exposes the exact `case` scrutinee and chosen alternative with both producer and consumer spans, so off-by-one-constructor bugs are pinpointed at the decision, not at the downstream crash.

---

## 5. Part III — `ghcd --mcp` & `ghc --diagnostics=json`: agent-native compiler & speculative synthesis surface

### 5.0 Why agents need a fourth surface

`[Inference]` CLI `bash -> ghc` is stateless and human-textual: every agent probe forks a cold process, re-reads the workspace, and scrapes pretty-printed errors (brittle, token-hungry, no memory across turns). Stateful UTF-16 LSP is a human-cursor protocol: offsets, lenses, and presentation chrome waste agent tokens, and concurrent speculative edits from several agents collide on one cursor model. `[Decision]` `ghcd --mcp` therefore exposes the resident engine over JSON-RPC 2.0 MCP (stdio or `127.0.0.1`/UDS `0600` + Bearer, same sandbox as §7): epoch-addressed, token-minimal, machine-checkable tools that branch, typecheck, test, and measure in memory. Six normative tools:

### 5.1 `ghcd.speculate_patch` — persistent HAMT `WorkspaceEpoch` DAG, `0 B` disk

`[Decision]` A speculative patch is a branch in a persistent DAG of immutable workspace snapshots (persistent HAMTs: structural sharing with the parent epoch, memory proportional to the edited cone, not the workspace):

- **Branching:** `speculate_patch(base_epoch, edits, run_props, budget)` applies text edits to the chunk layer (§3.1), re-runs Wave 1/1b/2 over the damaged `DeclSCC` cone only, and returns the child `epoch` + per-`DeclSCC` verdicts (`H_sig`-equal / `H_sig`-changed / new errors). **S9: `< 5 ms` P50** for a single-decl agent edit.
- **`0 B` disk writes (S10, normative):** the speculative `CoreSemCache` overlay is memory-only. The overlay never flushes JSON to disk during exploration; entries promote to the persistent `CoreSemCache` only at `ghcd.commit_overlay`, or when an identical `H_sem` independently arises from a real workspace edit (content-addressed dedup, free). `[Verified Fact]` The legacy `--eval-cas` path wrote per-run temp JSON files; that path is bypassed, not patched.
- **Bounded abandonment:** branched agent epochs carry LRU/TTL eviction (default: 32 live branches, 10-minute idle TTL); evicting a branch drops its overlay shards and returns its `SidecarShard`s to the non-semantic pool (`INV-HEAP-002`). No per-SCC `AnchorLoader` instances leak: speculative code shares the parent `CasHiddenLoader`, and per-episode classes are weak hidden classes reclaimed with the episode.
- **CAF isolation:** the overlay shares the parent `CasHiddenLoader` but binds a **per-`EvalEpisode` isolated `CafRegistry`**: concurrent agents' QuickCheck runs against a shared warm base SCC with a mutable CAF (or `RuntimeGlobalStore` cell) cannot poison each other — one agent's test writes land in its episode registry only.
- **Fail-closed `PureThImpurityGate`:** speculative splices pass the impurity gate in fail-closed mode — no `runIO`, no `qAddDependentFile`, no foreign imports unless pre-approved in `run_props`. Rejection names the exact `(span, category, symbol)` and blocks the branch from commit.

### 5.2 `ghcd.get_decl_slice` — token-minimal self-contained context

`ghcd.get_decl_slice(symbol, depth)` returns the minimal compilable context for one `SymId`: its signature, body, referenced `TyCon`/`DataCon` definitions, active `LANGUAGE` extensions, applicable `FixityEnv` entries, and direct callers/callees (bounded by `depth`). Slices are rendered from `SidecarShard` + Section 4 `TypeBlobSlice`s (zero-copy `mmap` for cross-package decls), not by re-printing source files — typically an order of magnitude fewer tokens than a file window, with no loss of typecheck-relevant context. Each `DeclSCC`'s recorded coherence footprint (§3.2) doubles as the slice's dependency manifest, so the agent sees exactly what its edit could invalidate.

### 5.3 `ghcd.inspect_holes` & `ghcd.fill_hole` — closed-loop typed-hole tactic state

- `ghcd.inspect_holes(epoch, file_or_symbol)` returns every `TypeHole` in scope: expected type, rigid skolem provenance (where each skolem was introduced), locals in scope with their types, active wanted constraints, and ranked candidate expressions from `CoreSemCache`/`.pkg-cas` (locals first, then exports by `H_sem` popularity).
- `ghcd.fill_hole(epoch, hole_id, expr)` substitutes the candidate, re-runs Wave 2 over the exact inferred cone, and returns either `ACCEPTED (new H_sig, new H_sem)` or `REJECTED (expected vs actual, skolem-origin spans)`. The loop is fully machine-checkable: no pretty-error scraping.

### 5.4 `ghcd.audit_perf_facts` — `LoweredPerfFacts` for agents and `hover`

`ghcd.audit_perf_facts(epoch, symbol)` returns the Stage-B record of §3.3 for one `SymId`: `DemandSig`, `CprSig`, `TagSig`, lowered worker tier (`$unboxed` / `$pureRec` / `$jvmDirect` vs boxed fallback **with the exact `RefusalHistogram` refusal code**), `AllocationCounterOps` bytes/iteration, and `SpaceLeakDetectedEvent` provenance (producer + consumer spans). This is the same record cursor `hover` upgrades to — one source of truth for humans and agents. Typical agent use: after `fill_hole` or `speculate_patch`, audit the hot path before `commit_overlay`.

### 5.5 `ghcd.check_equiv` — paired QuickCheck + shrinking inside `ShadowEvalContext`

`ghcd.check_equiv(old_h_sem, new_epoch, symbol, num_tests, seed)` decides observational equivalence between the committed and speculative versions of one `SymId`:

- If `new H_sem == old_h_sem`, returns `EQUIVALENT (zero-test short-circuit)` without running a test.
- Otherwise it synthesizes `Arbitrary`/`Shrink` drivers for the symbol's type, runs paired inputs against old and new `H_mstg` inside two `ShadowEvalContext` episodes (same `EvalBudget`, same seed — deterministic; impure primitives fence the episode per §4.3 rule 3), and returns either `EQUIVALENT + allocation delta` (new vs old bytes from `AllocationCounterOps`) or `DIVERGED + minimal shrunk counterexample` (input value + both outputs + differing span).
- CAF/episode isolation (§5.1) applies: paired runs cannot observe each other's memo tables.

### 5.6 Batch CLI `ghc --diagnostics=json` (extends GHC 9.14 `-fdiagnostics-as-json`)

`[Decision]` Agents without a live `ghcd` get byte-identical diagnostic content from batch builds. `ghc --diagnostics=json` extends GHC 9.14's `-fdiagnostics-as-json` with a deterministic JSONL schema (one object per line, keys in fixed order, no timestamps):

- Stable machine codes `GHC-xxxxx` (5 digits, versioned registry; unknown codes are a schema error, never silently renumbered);
- Canonical `expected`/`actual` type renders plus skolem-origin spans (where each rigid variable was introduced, mirroring `inspect_holes`);
- Machine-applicable quick fixes: each diagnostic carries `fixes[]` with either AST patches (`declSCC`, `SymId`, replacement `Core` s-expression) or minimal text edits (`file`, `span`, `replacement`), ranked and independently applicable;
- The schema, code registry, and fix validator live outside slice code and are covered by `INV-TEST-001..003` (goldens versioned, never weakened after a miss).

---

## 6. Mermaid architecture & sequence diagrams

### 6.1 `ghcd` unified engine (`flowchart LR`)

```mermaid
flowchart LR
  CLI["ghc CLI batch build + diagnostics=json"] --> CAS["CAS store H_sig H_sem H_mstg"]
  LSP["ghcd --lsp IDE endpoint"] --> CAS
  DAP["ghcd --dap debug endpoint"] --> CAS
  MCP["ghcd --mcp agent endpoint + epoch DAG"] --> CAS
  CAS --> PKG[".pkg-cas mmap sections 1-5"]
  CST["GreenCst layout-aware chunk parser"] --> DECL["DeclSCC graph + Wave 1b"]
  DECL --> HSEM["Core H_sig firewall + H_sem cache"]
  HSEM --> HMSTG["MSTG H_mstg codegen"]
  HMSTG --> EVAL["CasHotEvalWorker weak hidden classes"]
  EVAL --> LENS["eval lenses and receipts"]
  HMSTG --> GOT["GOT entry table + DapRuntimeGate"]
  GOT --> DBG["DAP trampoline + time-travel"]
```

### 6.2 Keystroke to diagnostic (`sequenceDiagram`)

```mermaid
sequenceDiagram
  participant E as "editor didChange"
  participant C as "GreenCst repair"
  participant W as "Wave1 Wave1b Wave2 check"
  participant X as "H_sig H_sem early cutoff"
  participant L as "publishDiagnostics"
  E->>C: "send damage range"
  C->>C: "relex damaged chunks"
  C->>W: "recheck DeclSCC set"
  W->>X: "compare H_sig then H_sem"
  X->>L: "push shard delta"
  L-->>E: "diagnostics in 2ms"
```

### 6.3 Debug trap lifecycle (`stateDiagram-v2`)

```mermaid
stateDiagram-v2
  [*] --> Running: "fiber at full JIT speed"
  Running --> Trapped: "DapRuntimeGate bounce TRAP_ENTRY or TRAP_FORCE"
  Trapped --> Paused: "park fiber and notify DAP"
  Paused --> Running: "continue or stepOver"
  Paused --> SteppedBack: "stepBack restores snapshot plus journal"
  SteppedBack --> Paused: "re-notify DAP"
  Paused --> [*]: "disconnect discards overlay"
```

### 6.4 ASCII: unified `.pkg-cas` `mmap` layout (matches companion PRD verbatim) and GOT toggle

```text
.pkg-cas file (mmap, shared across ghc/lsp/dap/mcp)
Header 128B (0x00..0x7F): magic "GHCPKGC1" | version u16=1 | flags u16
                          | abiWire[32] | abiCalling[32] | abiRts[32] | targetProfile[4]
                          | totalByteSize u64 | sectionCount u32 | tocByteLen u32
AuthPrefix 64B (0x80..0xBF): headerAndTocSha256[32] | unitIdHash[32]
TOC (0xC0..): sectionCount x 64B entries { tag u32 | flags u32 | fileOff u64 | byteLen u64 | elemCount u64 | sha256[32] }
+--------+--------------------------------------------------------------+
| Sec 1  | Interned UTF-8 String, Module & Re-Export Pool               |
+--------+--------------------------------------------------------------+
| Sec 2  | SwissTable Symbol & Module Hash Index (SymId-keyed)          |
+--------+--------------------------------------------------------------+
| Sec 3  | Coherence & Rewrite Index (Instances, Families, RULES,       |
|        | COMPLETE)                                                    |
+--------+--------------------------------------------------------------+
| Sec 4  | Lazy 128B-stride per-DeclSCC Interface Table: H_sig + H_sem  |
|        | + H_mstg + TypeBlobSlice + UnfoldingBlobSlice + SrcSpanSlice | <-- zero-copy goto-def
+--------+--------------------------------------------------------------+
| Sec 5  | Optional Target CodeAtom / Bytecode Arena                    |
+--------+--------------------------------------------------------------+
cold TOC (optional): "DOCS" (Haddock slices: zero-.haddock LSP hover)
                     "HDRS" (public .h includes for zero-I/O builds)
                     "LINK" (canonical FFI link directives)
                     "BKPK" (Backpack indefinite-unit hole/arity records)

__ghc_entry_got[infoId]  (8 bytes each, .data, never .text)
  untrapped:  [direct entry -------] --call--> closure code
  trapped:    [rts_dap_trampoline -] --park--> DAP notify; atomic swap < 0.5ms
__ghc_info_table[infoId] (.rodata, cold: layout/SRT/cost-center/debugFlags)
heap header: (infoId << 32) | (conTag << 8) | kind   [GotInfoLayout]
```

Normative record note: Section 4 carries `H_sig`, `H_sem`, and `H_mstg` inline per `DeclSCC` (plus `TypeBlobSlice`, `UnfoldingBlobSlice`, `SrcSpanSlice` references) — the `H_sig` column is what the Wave-2 firewall reads without touching bodies. Cold `"DOCS"` slices feed zero-`.haddock` hover; Section 4 `SrcSpanSlice`s feed zero-copy cross-package goto-def.

---

## 7. Security, sandboxing & invariant compliance checklist

`[Decision]` LSP/DAP/MCP sockets bind strictly `127.0.0.1` or a Unix-domain socket with mode `0600` plus a per-session Bearer (rotated per `ghcd` launch, never logged). MCP over stdio inherits the caller's confinement. No `0.0.0.0` listener exists in the codebase; remote attach requires an explicit operator-owned SSH forward. Eval lenses, watch expressions, splice expansion, and all six MCP tools run under the `CasHotEvalWorker` sandbox: fuel cap, `AllocationCounterOps` limit, wall-time timeout, restricted-FS (workspace scratch only) and no network. `PureThImpurityGate` fail-closed verdicts are enforced before any lens evaluation or speculative splice commit. Abandoned agent branches are LRU/TTL-evicted with their overlay shards released as non-semantic roots.

| Requirement | Verdict | Evidence / mechanism |
|---|---|---|
| `INV-COMP-005` (no Java-interop escape) | Holds | `CasAnchor` minter never reachable from guest code; `Loader.check` allowlist unchanged; raw `Closure` never crosses into arbitrary Java |
| `INV-COMP-006` (zero Python) | Holds | Haskell/JVM/C only; poisoned-`PATH` startup proof extended to `--lsp`/`--dap`/`--mcp`/`--diagnostics=json` |
| `INV-STACK-001..005` | Holds | Traps checked at `Dispatcher` safe points via `DapRuntimeGate` + `POLL_DEBUG_BIT` only; Java stack never load-bearing; no `StackOverflowError` path |
| `INV-RTS-001..002` | Holds | `Fiber`/capability scheduling unchanged; `throwTo`/masking delivered at safe points; `stepDemand` follows `ThunkUpdate` chain, adds no delivery point |
| `INV-RTS-003` | Holds | CAF state RTS-owned per eval episode (`CafRegistry` per `EvalEpisode`); guest classes carry no `<clinit>`; no sticky-init reliance |
| `INV-RTS-004` | Holds | Peek path issues zero `VarHandle` CAS; `ShadowEvalContext` + `PureFenceAbort` preserve ADR 0013 L1–L6; in-place force is explicit + logged |
| `INV-HEAP-001..005` | Holds | Ordinary JVM objects + host GC; explicit-stack roots only; `lexicalCostCenterId` on `Info` (`0 B` per thunk); no custom packed-heap claim; `SidecarShard`/snapshot/journal/agent-overlay maps are non-semantic roots per ADR 0019 |
| `INV-FFI-001..002` | Holds | Time-travel fences at classified FFI/`IO` syscalls; lens/watch/MCP sandbox keeps native/file/network profiles unchanged |
| `INV-TEST-001..003` | Holds | Goldens/thresholds versioned outside slices; no gate weakened after a miss; facts vs inferences labeled |
| ADR 0012 | Holds | Bounce reuses `Dispatcher` safe points + `Loader.check` `CONDY`/`INDY` descriptors; no new guest `MethodHandle` surface |
| ADR 0013 | Holds | L1 acquire/release, L2 single-claim CAS, L3 waiter discipline, L4 revert, L5 CAF, L6 forward convergence all preserved under overlay + journal |
| ADR 0019 | Holds | Debug/IDE/agent administrative maps classified non-semantic; zero semantic GC roots retained once episodes end |
| ADR 0031 | Holds | `ALLOWED_BOOTSTRAPS` triple only; integer `depSlot` args only; weak hidden classes (no `ClassOption.STRONG`); `Loader.check`-before-define |

---

## 8. Phased `BUILD` implementation plan (Slices 1–7) & acceptance oracles

Each slice is path-disjoint, independently runnable, preserves AOT defaults, and ships one focused check. One heavy job at a time per `AGENTS.md`.

- **Slice 1 — `native-hs/ghcd-cst/` Green CST + layout-aware incremental lexer.** Module-root indentation-aware chunking, lexer mode stack (nested comments, coordinate pragmas, string gaps, QQ islands), `NativeHsCpp` macro dependency masks + dimmed inactive branches, `FlatInfixChain` re-association, `GreenCst` sharing, `ExprHole`/`TypeHole`/`PatHole`/`DeclErrorStub`. CLI: `ghcd --lsp --check-cst <file> --damage <range>`. Oracle: mid-keystroke fixtures (unclosed `[qq|`, half `do`, broken fixity, indented `where`, explicit braces, `#define` edit) keep sibling `DeclSCC` services live; damage repair touches ≤ 3 chunks; S1 P50 `< 2 ms` on reference workspace.
- **Slice 2 — `native-hs/ghcd-lsp/` Wave 1/1b/2 incremental checker + `CoreSemCache` fast path.** `H_sig` hasher (signature + kind/forall visibility + `FixityEnv` + headers), sealed `InstanceEnv`, Wave 1b iterative `PureTH` staging with fuel bound, exact cut-point eligibility + inferred-cone invalidation over `valueGraphFull`, coherence-footprint invalidation, `COMPLETE`-only coverage recheck, hole-fit synthesis, epoch-pinned lock-free reads. CLI: `ghcd --lsp --recheck <DeclSCC> --epoch <n>`. Oracle: signature-frozen RHS edit → `0` caller rechecks; comment-only edit → `H_sem`-equal short-circuit; partial-signature edit → exact cone recheck; fixity-only edit → use-cone recheck via `H_sig`; S2 P50 `< 5 ms`.
- **Slice 3 — `native-hs/ghcd-lsp/` index + lenses.** `SymId`-keyed `SidecarShard` epoch map, `mmap` Section 4 + `"DOCS"` readers, Stage-A/Stage-B `hover` renderer, `references`/`rename` across `DeclSCC`s, `-- >>>` lenses + `prop_*` receipts via in-`ghcd` `CasHotEvalWorker` successor, `PureTH` expansion view, dual `SpaceLeak` diagnostics. CLI: `ghcd --lsp --hover <file:line:col>`, `ghcd --lsp --eval-lens <file:line>`. Oracle: `0 B` `.hie` churn; cross-package goto zero-copy; warm lens `< 1 ms` (S5); Stage-A hover `< 2 ms` with Stage-B upgrade; RSS `< 512 MB` above `mmap` (S4).
- **Slice 4 — `jvm/rts/...` zero-overhead debug traps.** `DapRuntimeGate` (`SwitchPoint`/`MutableCallSite`, modeled on `CausalJfrTelemetry.isEnabledFast`), `POLL_DEBUG_BIT` + trapped-cc bitsets, `Info.debugFlags`, `Dispatcher` slow-loop bounce, `stepIn`/`next`/`stepOut`/`stepDemand`. CLI: `ghcd --dap --listen 127.0.0.1:<port>`, `ghcd --dap --trap <Module.fn>`. Oracle: untraced-`Fiber` JMH delta within noise (S6 `0%` — paired Temurin 25/GraalVM 25 runs per `RESOURCE-BUDGETS.md`); trapped fiber steps at Haskell-reduction granularity.
- **Slice 5 — `native-hs/ghcd-dap/` + `jvm/rts/...` transactional watch + dual traces.** Zero-`claim` heap walker, `ShadowEvalContext` + `shadowMemo` + `PureFenceAbort`, blackholed-thunk reporting, explicit in-place force logging, `Fiber`-as-thread mapping with masking/blocked-on, dual `stackTrace`. CLI: `ghcd --dap --peek <fiberId> <expr>`, `ghcd --dap --force-in-place <thunk> --confirm`. Oracle: watch storm over 10k thunks mutates `0` application blackholes and aborts deterministically on `MutVar#` writes; `<<loop>>` cycle renders owner chain.
- **Slice 6 — `jvm/rts/...` + `native-hs/ghcd-dap/` time-travel + native GOT.** `DebugStackSnapshot` ring (`N = 4096`) + `ThunkRevertJournal` + `EffectJournal` with FFI fences under all-stop epoch mode, `stepBack`/`reverseContinue`, `GotInfoLayout` `@rts_dap_trampoline` atomic GOT swap (Mach-O/ELF/PE-COFF, CLR slot, WasmGC table; writable `.data`, `paciza`/`autia` on `arm64e`). CLI: `ghcd --dap --step-back`, `ghcd --dap --toggle-bp <infoId>`. Oracle: single `stepBack` `< 1 ms` (S8); GOT toggle `< 0.5 ms` (S7); `reverseContinue` stops loudly at FFI fences; no false `<<loop>>`/NPE after `stepBack` across thunk updates.
- **Slice 7 — `native-hs/ghcd-mcp/` agent surface + `ghc --diagnostics=json`.** Six MCP tools (`speculate_patch`, `get_decl_slice`, `inspect_holes`, `fill_hole`, `audit_perf_facts`, `check_equiv`) over JSON-RPC 2.0 MCP; persistent HAMT epoch DAG with LRU/TTL eviction; memory-only overlay promoted only at `commit_overlay`; per-`EvalEpisode` `CafRegistry` isolation; fail-closed impurity gate on speculative splices; deterministic JSONL `GHC-xxxxx` diagnostics with skolem spans + machine-applicable fixes. CLI: `ghcd --mcp --stdio`, `ghc --diagnostics=json <files>`. Oracle: single-decl `speculate_patch` `< 5 ms` P50 (S9); `0 B` disk writes pre-commit (S10, verified by syscall-level file-write accounting); `check_equiv` returns allocation delta or minimal shrunk counterexample; diagnostics goldens byte-stable.

**Differential / latency acceptance per slice:** each slice replays its fixtures against native GHC behavior (types, breakpoints, eval values, agent-tool transcripts) as a differential oracle plus a latency gate from §1.3. Failing fixtures stay explicit; thresholds live outside slice code (`INV-TEST-001..003`).

---
