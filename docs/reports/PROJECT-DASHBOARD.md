# GHC-JVM Project Dashboard

HEAD `c0609a0ae` - master - Generated 2026-11-27 00:48 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/6,069 stock-passing (94.4%) on normal (-O0)
- Island consolidation: 228 -> 22 dirs (95.4% retired)
- TODO: 138 / 162 (85.2% [x]); flags: 122 permanent, 256 slated for retirement
- Fleet: 174 commits / 24h; 22 worktrees tracked

## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 65% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 75% | 55% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof slice landed (8a00c36a7) | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 65% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired (e04200dbe, d57a93f4f) | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 80% | 62% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 50% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 95% | 95% | 228 -> 22 dirs (95.4% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 88% | 70% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 96% | 84% | 5,729/6,069 stock (94.4%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 90% | 58% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 45% | 28% | Wave 4 exitcode-stdio-1.0 differential runner landed | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 45% | 28% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |

Work-breakdown audit: 10 IN_FLIGHT, 16 READY_PARALLEL, 11 DEP_GATED across 11 incomplete tracks.

Capacity and priority: P0 unblockers: 8 slices (2 IN_FLIGHT, 6 READY_PARALLEL); class L 6, M 17, H 9, X 5; ~3275 min total (H/X serialized on build lock).

- cas-declscc: P0 - 3 slices [M 45m, H 120m, L 20m]
- ccs-profiling: P2 - 2 slices [M 30m, X 240m]
- pure-th: P0 - 2 slices [X 180m, M 60m]
- zero-io-pkg-cas: P0 - 3 slices [H 90m, L 25m, H 90m]
- ghcd-daemon: P0 - 4 slices [H 120m, M 45m, H 60m, L 20m]
- qual-consolidation: P2 - 4 slices [L 20m, L 15m, L 15m, M 45m]
- jvm-performance: P2 - 5 slices [H 90m, M 30m, M 30m, M 30m, H 120m]
- testsuite-pixel: P1 - 2 slices [X 300m, M 60m]
- mstg-multibackend: P1 - 3 slices [H 180m, M 45m, H 150m]
- stackage-conformance: P2 - 3 slices [X 300m, M 40m, X 240m]
- flagship-apps: P2 - 6 slices [M 60m, M 60m, M 60m, M 90m, M 120m, M 30m]
- dependent-haskell: P2 - 0 slices [complete]

## Recent master Landings

- `c0609a0ae` 2026-11-27 09:32 [STACKAGE] docs(goals): add Goal 0036 drop-in stock toolchain UX (ghc, cabal-install, hls)
- `6239993ef` 2026-11-27 09:25 [GEN] chore(dashboard): 09:24 JST harvest refresh with P0/P1/P2 and L/M/H/X badges
- `1c0ca5d58` 2026-11-27 09:24 [CONSOLIDATION] refactor(native-hs): fold 8 micro-islands into codegen/frontend-tools/driver (Lane 6F)
- `0be295bd9` 2026-11-27 09:24 [GEN] feat(ghcd): Lane 12 single installed ghcd binary (--lsp/--dap/--mcp + --health)
- `ed890ea26` 2026-11-27 09:24 [CAS/IR] feat(pkg-cas): Slice 6 zero-/tmp PATH="" in-memory pipeline & prebuilt unit loader
- `5b1846c43` 2026-11-27 09:24 [GEN] feat(pureth): Slice 6 burndown expansion -- lenses, JSON tags, typed splices, nested spans
- `69b9c3ee7` 2026-11-27 09:24 [CAS/IR] feat(lane9): wire content-addressed CAS class cache into intra-unit driver (cas-wire-driver)
- `b25b1b1c7` 2026-11-27 09:24 [GEN] Lane 8 (Class L): priority and resource-class metadata on dashboard and DAG
- `255a23687` 2026-11-27 09:24 [STACKAGE] feat(lane7f): flagship live-exec slice 3 — ghcup + simplex-chat + cardano-node kernel probes (WO-FLAGSHIP-LIVE-EXEC-SLICE3)
- `7f1033715` 2026-11-27 09:24 [GEN] Lane 5F: PowerPC64 NCG Slice 1 (WO-PPC64-NCG-SLICE1)
- `d6928493d` 2026-11-27 08:54 [GEN] docs(ops): codify tiered parallel fleet scheduling, resource classes, and escalation
- `18550f0b5` 2026-11-27 08:28 [GEN] feat(pureth,cpp): QuasiQuotes, sandboxed dependent files, header-define threading Slice 6
- `aff6dcf01` 2026-11-27 08:38 [PIXEL] chore(testsuite): ingest darwin-3 jvm-temurin O2 10,796-test run (5,589 PASS)
- `5b966fdba` 2026-11-27 08:38 [RTS] chore(reports): ingest darwin-3 O2 10,796-test run and refresh 08:35 JST dashboard
- `2e34afc9f` 2026-11-27 08:38 [GEN] Lane 7E: s390x NCG Slice 1 (WO-S390X-NCG-SLICE1)
- `977ecd9f7` 2026-11-27 08:38 [RTS] feat(lane5e): pre-bound critical(false) ccall unsafe fast path + triad (WO-RTS-FFI-UNSAFE-DIRECT)
- `fceef3b0b` 2026-11-27 08:13 [RTS] feat(rts,prof): Slice 6 multi-module call-graph, async/STM unwind, fail-closed CCS
- `ca73a6739` 2026-11-27 07:47 [CAS/IR] feat(pkg-cas): Slice 5 multi-module closure invalidation
- `51e3b3087` 2026-11-27 08:10 [CONSOLIDATION] refactor(native-hs): fold artifact-abi, proc-adapter, prune islands; repair canonical-rts closure and scanner root
- `d01e34201` 2026-11-27 07:43 [PERF] perf(compiler,w43): single-division unsigned quotRemWord# and quotRemWord2# fast path
- `2c117e51e` 2026-11-27 07:26 [PIXEL] fix(pixel-matrix): use position:fixed for #compTip so hover tracks cursor
- `2089e71f8` 2026-11-27 07:22 [PIXEL] pixel-matrix: record end-of-run summary and show on hover
- `5395ac683` 2026-11-27 07:25 [CONSOLIDATION] chore(integrate): reconcile Batch-18 ghcd/codegen path, GHC 9.14 foldl' import, and flag-sprawl registry
- `572bc0167` 2026-11-27 06:50 [PIXEL] Add stacked test-composition-over-time chart to pixel matrix viewer
- `9e5d167e6` 2026-11-27 06:54 [RTS] feat(ecosystem): flagship STM/binary/crypto multi-module live parity Slice 6
- `474e1e92d` 2026-11-27 06:16 [GEN] feat(ghcd): Slice 6 live JVM DAP session pause/inspect/resume integration
- `91f9a3325` 2026-11-27 06:24 [GEN] fix(adapter): forward exact hiefile flag spellings instead of refusing them
- `6b4eddd14` 2026-11-27 06:13 [GEN] fix(closure): include GHC.Internal.CString for desugarer string-literal workers
- `bf40cbf50` 2026-11-27 06:32 [CONSOLIDATION] refactor(native-hs): fold micro-islands and update folded test paths
- `a3e216761` 2026-11-27 06:10 [PERF] perf(compiler,rts,w43): selector known-unevaluated shorten skips redundant slot acquire
- `6362cbd7d` 2026-11-27 04:44 [STACKAGE] feat(lane7d): flagship live-exec slice 2 — cabal solver + pandoc renderer kernel probes (WO-FLAGSHIP-LIVE-EXEC-SLICE2)
- `1af38e6cd` 2026-11-27 06:35 [GEN] chore(dashboard): 06:35 JST 2h refresh with 4-host live telemetry
- `2af8cf601` 2026-11-27 04:44 [PERF] feat(lane5d): BigNat fast show and medium-limb arith triad Wave42BigNatFastShowAndArithCheck (WO-RTS-BIGNAT-SUB2X)
- `2dd0f9a7e` 2026-11-27 05:40 [GEN] feat(pureth,cpp): integrate CPP + PureTH multi-module compilation Slice 5
- `2aa288965` 2026-11-27 05:30 [RTS] feat(rts,prof): Slice 5 allocation accounting and .prof summary parity
- `9eb45352a` 2026-11-27 05:12 [GEN] feat(ghcd): Slice 5 live stdio JSON-RPC integration and sub-2ms repair latency

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/65 · P0)"]
    ccs-profiling["CCS & -prof Ways (75/55 · P2)"]
    pure-th["PureTH (Zero iserv) (100/65 · P0)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (80/62 · P0)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (85/50 · P0)"]
    qual-consolidation["Island + Flag Consolidation (95/95 · P2)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (88/70 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (96/84 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (90/58 · P1)"]
    stackage-conformance["Stackage 9.14 Campaign (45/28 · P2)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (45/28 · P2)"]
    dependent-haskell["Dependent Haskell (Iso) (90/90 · P2)"]
    done-core-jvm-rts["Core JVM RTS (DONE) (100/100)"]
    done-resumable-irs["Resumable IRs (DONE) (100/100)"]
    done-llvm-bitcode-got["LLVM Bitcode + GOT (DONE) (100/100)"]
    done-direct-native-images["Direct Native Images (DONE) (100/100)"]
    done-artifact-abi["ArtifactABI Reuse (DONE) (100/100)"]
    done-host-vm-ffi["Host-VM FFI (DONE) (100/100)"]
    done-perf-provenance-auditor["Perf Auditor (DONE) (100/100)"]
    done-transcript-archiver["Transcript Archiver (DONE) (100/100)"]
    done-core-jvm-rts --> cas-declscc
    done-resumable-irs --> cas-declscc
    done-core-jvm-rts --> ccs-profiling
    ghcd-daemon --> ccs-profiling
    done-core-jvm-rts --> pure-th
    done-artifact-abi --> zero-io-pkg-cas
    done-resumable-irs --> zero-io-pkg-cas
    done-resumable-irs --> ghcd-daemon
    done-artifact-abi --> qual-consolidation
    ghcd-daemon --> qual-consolidation
    cas-declscc --> jvm-performance
    done-perf-provenance-auditor --> jvm-performance
    pure-th --> testsuite-pixel
    zero-io-pkg-cas --> testsuite-pixel
    done-llvm-bitcode-got --> mstg-multibackend
    done-direct-native-images --> mstg-multibackend
    done-host-vm-ffi --> mstg-multibackend
    cas-declscc --> mstg-multibackend
    testsuite-pixel --> stackage-conformance
    mstg-multibackend --> stackage-conformance
    stackage-conformance --> flagship-apps
    mstg-multibackend --> flagship-apps
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class ccs-profiling flagship-apps ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```

## Recent master Landings

- `c0609a0ae` 2026-11-27 09:32 [STACKAGE] docs(goals): add Goal 0036 drop-in stock toolchain UX (ghc, cabal-install, hls)
- `6239993ef` 2026-11-27 09:25 [GEN] chore(dashboard): 09:24 JST harvest refresh with P0/P1/P2 and L/M/H/X badges
- `1c0ca5d58` 2026-11-27 09:24 [CONSOLIDATION] refactor(native-hs): fold 8 micro-islands into codegen/frontend-tools/driver (Lane 6F)
- `0be295bd9` 2026-11-27 09:24 [GEN] feat(ghcd): Lane 12 single installed ghcd binary (--lsp/--dap/--mcp + --health)
- `ed890ea26` 2026-11-27 09:24 [CAS/IR] feat(pkg-cas): Slice 6 zero-/tmp PATH="" in-memory pipeline & prebuilt unit loader
- `5b1846c43` 2026-11-27 09:24 [GEN] feat(pureth): Slice 6 burndown expansion -- lenses, JSON tags, typed splices, nested spans
- `69b9c3ee7` 2026-11-27 09:24 [CAS/IR] feat(lane9): wire content-addressed CAS class cache into intra-unit driver (cas-wire-driver)
- `b25b1b1c7` 2026-11-27 09:24 [GEN] Lane 8 (Class L): priority and resource-class metadata on dashboard and DAG
- `255a23687` 2026-11-27 09:24 [STACKAGE] feat(lane7f): flagship live-exec slice 3 — ghcup + simplex-chat + cardano-node kernel probes (WO-FLAGSHIP-LIVE-EXEC-SLICE3)
- `7f1033715` 2026-11-27 09:24 [GEN] Lane 5F: PowerPC64 NCG Slice 1 (WO-PPC64-NCG-SLICE1)
- `d6928493d` 2026-11-27 08:54 [GEN] docs(ops): codify tiered parallel fleet scheduling, resource classes, and escalation
- `18550f0b5` 2026-11-27 08:28 [GEN] feat(pureth,cpp): QuasiQuotes, sandboxed dependent files, header-define threading Slice 6
- `aff6dcf01` 2026-11-27 08:38 [PIXEL] chore(testsuite): ingest darwin-3 jvm-temurin O2 10,796-test run (5,589 PASS)
- `5b966fdba` 2026-11-27 08:38 [RTS] chore(reports): ingest darwin-3 O2 10,796-test run and refresh 08:35 JST dashboard
- `2e34afc9f` 2026-11-27 08:38 [GEN] Lane 7E: s390x NCG Slice 1 (WO-S390X-NCG-SLICE1)
- `977ecd9f7` 2026-11-27 08:38 [RTS] feat(lane5e): pre-bound critical(false) ccall unsafe fast path + triad (WO-RTS-FFI-UNSAFE-DIRECT)
- `fceef3b0b` 2026-11-27 08:13 [RTS] feat(rts,prof): Slice 6 multi-module call-graph, async/STM unwind, fail-closed CCS
- `ca73a6739` 2026-11-27 07:47 [CAS/IR] feat(pkg-cas): Slice 5 multi-module closure invalidation
- `51e3b3087` 2026-11-27 08:10 [CONSOLIDATION] refactor(native-hs): fold artifact-abi, proc-adapter, prune islands; repair canonical-rts closure and scanner root
- `d01e34201` 2026-11-27 07:43 [PERF] perf(compiler,w43): single-division unsigned quotRemWord# and quotRemWord2# fast path
- `2c117e51e` 2026-11-27 07:26 [PIXEL] fix(pixel-matrix): use position:fixed for #compTip so hover tracks cursor
- `2089e71f8` 2026-11-27 07:22 [PIXEL] pixel-matrix: record end-of-run summary and show on hover
- `5395ac683` 2026-11-27 07:25 [CONSOLIDATION] chore(integrate): reconcile Batch-18 ghcd/codegen path, GHC 9.14 foldl' import, and flag-sprawl registry
- `572bc0167` 2026-11-27 06:50 [PIXEL] Add stacked test-composition-over-time chart to pixel matrix viewer
- `9e5d167e6` 2026-11-27 06:54 [RTS] feat(ecosystem): flagship STM/binary/crypto multi-module live parity Slice 6
- `474e1e92d` 2026-11-27 06:16 [GEN] feat(ghcd): Slice 6 live JVM DAP session pause/inspect/resume integration
- `91f9a3325` 2026-11-27 06:24 [GEN] fix(adapter): forward exact hiefile flag spellings instead of refusing them
- `6b4eddd14` 2026-11-27 06:13 [GEN] fix(closure): include GHC.Internal.CString for desugarer string-literal workers
- `bf40cbf50` 2026-11-27 06:32 [CONSOLIDATION] refactor(native-hs): fold micro-islands and update folded test paths
- `a3e216761` 2026-11-27 06:10 [PERF] perf(compiler,rts,w43): selector known-unevaluated shorten skips redundant slot acquire
- `6362cbd7d` 2026-11-27 04:44 [STACKAGE] feat(lane7d): flagship live-exec slice 2 — cabal solver + pandoc renderer kernel probes (WO-FLAGSHIP-LIVE-EXEC-SLICE2)
- `1af38e6cd` 2026-11-27 06:35 [GEN] chore(dashboard): 06:35 JST 2h refresh with 4-host live telemetry
- `2af8cf601` 2026-11-27 04:44 [PERF] feat(lane5d): BigNat fast show and medium-limb arith triad Wave42BigNatFastShowAndArithCheck (WO-RTS-BIGNAT-SUB2X)
- `2dd0f9a7e` 2026-11-27 05:40 [GEN] feat(pureth,cpp): integrate CPP + PureTH multi-module compilation Slice 5
- `2aa288965` 2026-11-27 05:30 [RTS] feat(rts,prof): Slice 5 allocation accounting and .prof summary parity
- `9eb45352a` 2026-11-27 05:12 [GEN] feat(ghcd): Slice 5 live stdio JSON-RPC integration and sub-2ms repair latency

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: active - angerman         50163   0.0  0.0 435581920   3424   ??  SN    3:50PM   0:17.96 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
