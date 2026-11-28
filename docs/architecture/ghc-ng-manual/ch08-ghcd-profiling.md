In the upstream Haskell ecosystem, developers and tools run four separate, disconnected engines over the same source code: `ghc`/`cabal` for batch builds, Haskell Language Server (HLS) holding 4–16 GB of `.hi`/`.hie`/Shake state, GDB/JDWP/GHCi for debugging (which breaks laziness or forces whole-VM deoptimization), and ad-hoc `bash -> ghc` loops for AI coding agents.

`ghc-ng` unifies all four behind the **Single Resident Engine Principle** (`src:docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`): one persistent `ghcd` process (`src:native-hs/ghcd/GhcdMain.hs`) owns the `(H_sig, H_sem, H_mstg)` CAS store and `.pkg-cas` `mmap` pages, exposing four thin protocol adapters with zero duplicated compilation state (`< 512 MB` workspace RSS above shared `mmap` pages) and zero Python (`INV-COMP-006`).

### 8.1 Four Protocol Adapters on One Warm Engine

1. **Batch CLI (`ghc` / `ghc --diagnostics=json`):** Uses the same `DeclSCC` CAS and emits structured machine-readable diagnostics (`src:native-hs/ghcd/GhcDiagnosticsJson.hs`) with identical `GHC-xxxxx` error codes, source spans, and machine-applicable fixes whether invoked via batch CLI or resident daemon.
2. **Sub-Millisecond LSP 3.17 (`ghcd --lsp`, `src:native-hs/ghcd/LspServer.hs`):**
   - Uses `GreenCst` (`src:native-hs/ghcd/GreenCst.hs`) for bounded 1–3 chunk re-lexing per keystroke (`[Design SLO S1: P50 < 2 ms, P99 < 8 ms]`; head-to-head benchmark vs upstream HLS is queued in `src:TODO.md`).
   - Eliminates `.hie` files and SQLite `hiedb` completely (`0 B` disk churn per keystroke, `[Design SLO S3]`): go-to-definition, hover, and completions query immutable per-SCC `SidecarShard`s keyed by stable `SymId` (`src:jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java`) and zero-copy `.pkg-cas` Section 4 + `"DOCS"` cold TOC slices (`[Design SLO S2: P50 < 5 ms, P99 < 20 ms]`).
   - Enforces the two-wave `H_sig` firewall: editing a function body behind a valid type signature re-checks only that single `DeclSCC`, with zero caller invalidation.
3. **Zero-Deopt Lazy & Time-Travel DAP (`ghcd --dap`, `src:native-hs/ghcd/GhcdDapEngine.hs`, `src:native-hs/ghcd/DapRuntimeGate.hs`, `src:jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java`):**
   - Unlike JDWP (which forces whole-JVM deoptimization on breakpoint install) or GDB `INT3` (which mutates `.text`, violating `XOM`/ARM64 `PAC`), `ghcd --dap` uses a `SwitchPoint`/`MutableCallSite`-backed C2-folded `DapRuntimeGate` on JVM and an atomic 8-byte `__ghc_entry_got[infoId]` store (`[Design SLO S7: < 0.5 ms]`) on native targets — delivering **`0%` JIT slowdown on untraced `Fiber`s** (`[Design SLO S6]`).
   - **Lazy-safe inspection:** Hovering or watching a variable never mutates live program thunks; speculative watch evaluation executes inside an isolated `ShadowEvalContext` with a `PureFenceAbort` gate, while `DebugStackSnapshot` and `ThunkRevertJournal` enable deterministic `stepBack` / `reverseContinue` (`< 1 ms`).
   - **Zero GC root leaks (`ADR-0019`, `INV-HEAP-002`):** Administrative debug/IDE maps (`SidecarShard`, `DebugStackSnapshot`, `EffectJournal`) are explicitly classified as non-semantic roots and never retain guest closures past episode completion.
4. **Agent-Native MCP Surface (`ghcd --mcp`, `src:native-hs/ghcd/GhcdMcpMain.hs`, `src:native-hs/ghcd/GhcdMcpEpoch.hs`):**
   - Exposes an epoch-addressed JSON-RPC 2.0 tool surface over stdio or `127.0.0.1`/UDS (`0600`) for autonomous coding agents.
   - Supports **speculative zero-disk `WorkspaceEpoch` DAG overlays** (`ghcd.speculate_patch`, P50 `< 5 ms`, `0 B` disk writes until `ghcd.commit_overlay`), per-episode isolated `CafRegistry` for concurrent QuickCheck evaluation, and fail-closed `PureThImpurityGate` enforcement on speculative splices.

### 8.2 Cost-Centre Stacks (`CCS`), `-prof` Ways & Causal Laziness JFR Telemetry

Standard CPU/allocation profilers in lazy languages suffer from a classic blind spot: they report *who forced* a thunk (the consumer) or *who allocated* it (the producer), rarely connecting both sides of a space leak.

`ghc-ng` implements **zero-byte-per-thunk causal laziness attribution** (`src:jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `src:jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `src:jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java`):

- **Zero heap overhead on `Thunk`/`Con`:** Instead of adding an `+8 B` field to every heap thunk, `lexicalCostCenterId` (truncated 64-bit hash of `(H_mstg, bindingOrd)`) lives on the shared static `Info` descriptor (`src:jvm/rts/src/ghcjvm/rts/Info.java`), costing **`0` bytes per heap closure**.
- **Producer + consumer tracking on `Fiber`:** `Fiber` maintains `long currentCostCenterId` and `int activeThunkUpdateDepth`, saved and restored across `ThunkUpdate`, `CatchFrame`, and `PromptFrame`. Entering a thunk pairs the lexical producer (`thunk.info.lexicalCostCenterId`) with the forcing consumer (`fiber.currentCostCenterId`) in $O(1)$ without touching the Java call stack.
- **C2-folded JFR events & space-leak oracles:** Guarded by `CausalJfrTelemetry.isEnabledFast()` (`MutableCallSite`-backed, `< 1%` overhead when disabled), the RTS emits JDK Flight Recorder `ThunkForceEvent`, chunk-periodic `SymbolDictionaryEvent`, and deterministic `SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` whenever `activeThunkUpdateDepth` breaches a configured threshold (e.g., lazy `foldl (+) 0 [1..N]` vs strict `foldl'`), projecting directly into paired producer + consumer LSP diagnostics.
