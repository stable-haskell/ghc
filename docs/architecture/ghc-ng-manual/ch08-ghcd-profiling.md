In the upstream Haskell ecosystem, developers and tools run four disconnected engines over the same source tree: `ghc`/`cabal` for batch builds, Haskell Language Server (HLS) holding 4–16 GB of `.hi`/`.hie`/Shake state, GDB/JDWP/GHCi for debugging (which breaks laziness or forces whole-VM deoptimization), and stateless `bash -> ghc` loops for coding agents.

`ghc-ng` unifies all four behind the **Single Resident Engine Principle**[^1]: one persistent `ghcd` process owns the `(H_sig, H_sem, H_mstg)` CAS store and `.pkg-cas` `mmap` pages, exposing four thin protocol adapters with zero duplicated compilation state (`< 512 MB` workspace RSS above shared `mmap` pages) and zero Python.

### 8.1 Four Protocol Adapters on One Warm Engine

1. **Batch CLI (`ghc` / `ghc --diagnostics=json`):** Shares the same `DeclSCC` CAS and emits structured machine-readable diagnostics (`GHC-xxxxx` error codes, source spans, and machine-applicable fixes) identical across batch CLI and resident daemon.[^2]
2. **Sub-Millisecond LSP 3.17 (`ghcd --lsp`):**
   - Uses `GreenCst` for bounded 1–3 chunk re-lexing per keystroke (`[Design SLO S1: P50 < 2 ms, P99 < 8 ms]`; head-to-head benchmark vs. upstream HLS is queued in the [project backlog](TODO.md)).
   - Eliminates `.hie` files and SQLite `hiedb` completely (`0 B` disk churn per keystroke, `[Design SLO S3]`): go-to-definition, hover, and completions query immutable per-SCC `SidecarShard`s keyed by stable `SymId` and zero-copy `.pkg-cas` Section 4 + `"DOCS"` cold TOC slices (`[Design SLO S2: P50 < 5 ms, P99 < 20 ms]`).
   - Enforces the two-wave `H_sig` firewall: editing a function body behind a valid type signature re-checks only that single `DeclSCC`, with zero caller invalidation.
3. **Zero-Deopt Lazy & Time-Travel DAP (`ghcd --dap`):**
   - Unlike JDWP (which forces whole-JVM deoptimization on breakpoint install) or GDB `INT3` (which mutates `.text`, violating `XOM`/ARM64 `PAC`), `ghcd --dap` uses a `SwitchPoint`/`MutableCallSite`-backed C2-folded `DapRuntimeGate` on JVM and an atomic 8-byte `__ghc_entry_got[infoId]` store (`[Design SLO S7: < 0.5 ms]`) on native targets — delivering **`0%` JIT slowdown on untraced `Fiber`s** (`[Design SLO S6]`).
   - **Lazy-safe inspection:** Hovering or watching a variable never mutates live program thunks; speculative watch evaluation runs inside an isolated `ShadowEvalContext` with a `PureFenceAbort` gate, while `DebugStackSnapshot` and `ThunkRevertJournal` enable deterministic `stepBack` / `reverseContinue` (`[Design SLO S8: < 1 ms]`).
   - **Zero GC root leaks:** Administrative debug and IDE maps (`SidecarShard`, `DebugStackSnapshot`, `EffectJournal`) are classified as non-semantic roots and never retain guest closures past episode completion.[^3]
4. **Agent-Native MCP Surface (`ghcd --mcp`):**
   - Exposes an epoch-addressed JSON-RPC 2.0 tool surface over stdio or `127.0.0.1`/UDS (`0600`).
   - Supports **speculative zero-disk `WorkspaceEpoch` DAG overlays** (`ghcd.speculate_patch`, `[Design SLO S9: P50 < 5 ms]`, `0 B` disk writes until `ghcd.commit_overlay`), per-episode isolated `CafRegistry` for concurrent QuickCheck runs, and fail-closed `PureThImpurityGate` enforcement on speculative splices.

### 8.2 Cost-Centre Stacks (`CCS`), `-prof` Ways & Causal Laziness JFR Telemetry

Standard CPU and allocation profilers in lazy languages suffer from a classic blind spot: they report *who forced* a thunk (the consumer) or *who allocated* it (the producer), rarely connecting both sides of a space leak.

`ghc-ng` implements **zero-byte-per-thunk causal laziness attribution**[^4]:

- **Zero heap overhead on `Thunk`/`Con`:** Instead of adding an `+8 B` field to every heap thunk, `lexicalCostCenterId` (truncated 64-bit hash of `(H_mstg, bindingOrd)`) lives on the shared static `Info` descriptor, costing **`0` bytes per heap closure**.
- **Producer + consumer tracking on `Fiber`:** `Fiber` maintains `long currentCostCenterId` and `int activeThunkUpdateDepth`, saved and restored across `ThunkUpdate`, `CatchFrame`, and `PromptFrame`. Entering a thunk pairs the lexical producer (`thunk.info.lexicalCostCenterId`) with the forcing consumer (`fiber.currentCostCenterId`) in `O(1)` without touching the Java call stack.
- **C2-folded JFR events & space-leak oracles:** Guarded by `CausalJfrTelemetry.isEnabledFast()` (`MutableCallSite`-backed, `< 1%` overhead when disabled), the RTS emits JDK Flight Recorder `ThunkForceEvent`, chunk-periodic `SymbolDictionaryEvent`, and deterministic `SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` whenever `activeThunkUpdateDepth` breaches a configured threshold (e.g. lazy `foldl (+) 0 [1..N]` vs. strict `foldl'`), projecting directly into paired producer + consumer LSP diagnostics.

[^1]: Resident `ghcd` LSP/DAP/MCP architecture: `src:docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^2]: `ghcd` daemon, CLI JSON diagnostics, LSP, DAP, MCP, and `SymbolSidecar`: `src:native-hs/ghcd/GhcdMain.hs`, `src:native-hs/ghcd/GhcDiagnosticsJson.hs`, `src:native-hs/ghcd/GreenCst.hs`, `src:native-hs/ghcd/LspServer.hs`, `src:native-hs/ghcd/GhcdDapEngine.hs`, `src:native-hs/ghcd/DapRuntimeGate.hs`, `src:jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java`, `src:native-hs/ghcd/GhcdMcpMain.hs`, `src:native-hs/ghcd/GhcdMcpEpoch.hs`, `src:jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java`.
[^3]: Non-semantic GC root contract (ADR-0019): `src:docs/adr/0019-goal-0027-reachability-contract.md`.
[^4]: Cost-Centre Stacks & causal JFR telemetry: `src:jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `src:jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `src:jvm/rts/src/ghcjvm/rts/Info.java`, `src:jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java`.
