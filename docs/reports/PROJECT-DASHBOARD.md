# GHC-JVM Project Dashboard

HEAD `fb917b7a3` - master - Generated 2026-11-27 09:05 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 18 dirs (97.2% retired)
- TODO: 143 / 164 (87.2% [x]); flags: 122 permanent, 256 slated for retirement
- Fleet: 218 commits / 24h; 22 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 218 commits; 7d: 646; 14d: 956; 28d: 1733; 56d: 4933; Since 2026-08-20: 7,429 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 90% | 75% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 90% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 95% | 85% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 97% | 97% | 228 -> 18 dirs (97.2% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 94% | 80% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 98% | 88% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 95% | 70% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 55% | 35% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 65% | 50% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | UNSTARTED | 0% | 0% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Unstarted: gated on Stackage 9.14, Flagship Apps, and Consolidation stabilization before cutting public distribution channels. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |

Work-breakdown audit: 7 IN_FLIGHT, 4 READY_PARALLEL, 10 DEP_GATED across 10 incomplete tracks.

Capacity and priority: P0 unblockers: 3 slices (1 IN_FLIGHT, 2 READY_PARALLEL); class L 3, M 11, H 3, X 4; ~2020 min total (H/X serialized on build lock).

- cas-declscc: P0 - 0 slices [complete]
- ccs-profiling: P2 - 1 slices [X 240m]
- pure-th: P0 - 1 slices [M 30m]
- zero-io-pkg-cas: P0 - 2 slices [M 30m, M 25m]
- ghcd-daemon: P0 - 0 slices [complete]
- qual-consolidation: P2 - 2 slices [L 20m, L 15m]
- jvm-performance: P2 - 2 slices [H 90m, H 120m]
- testsuite-pixel: P1 - 2 slices [X 240m, M 30m]
- mstg-multibackend: P1 - 2 slices [H 180m, M 30m]
- stackage-conformance: P2 - 2 slices [X 300m, X 240m]
- flagship-apps: P2 - 3 slices [M 30m, M 90m, M 120m]
- release-distribution: P2 - 4 slices [M 45m, L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]

## Open & Distant TODOs (UNSTARTED)

16 unchecked items in TODO.md, tracked as UNSTARTED.

- JVM backend performance experiments & ADR amendments:
  - [UNSTARTED] Fix `copyAddrToAddr#` span bounds bug in NoFib `fannkuch-redux` (`MallocOps.java`)
  - [UNSTARTED] Wave 32 (Fault-Reverting `OptimisticEval` — Runtime Force-Rate Speculative Thunk Elision) (`OptimisticEval.java`, `Thunk.java`...
  - [UNSTARTED] Wave 33 (Graal Partial Escape Analysis, Project Valhalla `value class` Flattened `Con`/`Pap` `ValhallaValueCarriers.java`, & Leyden Tier-4...
  - [UNSTARTED] Wave 41 (Creative General Lazy-Haskell Breakthroughs — Breaking the Thunk, `Fiber`-Escape, & Megamorphic `eval` Walls Without Overfitting —...
  - [UNSTARTED] Extended Real-World Haskell Benchmark Suite (`benchmarks/suite/tier5/` — Layers 1 & 2, measurement gated strictly until `< 2.0×` across the...
- Multi-Target Managed Backend Track: `MSTG 3.0` (*Managed STG*) & CLR Target (`clr-unknown-net10-ghc`):
  - [UNSTARTED] Phase 3 (`[SuppressGCTransition]` Native C FFI, `clr-unknown-net10-ghc` Driver, Cabal `clr-sources`, Warm Daemon, & Perf Dashboard...
  - [UNSTARTED] Phase 4 (NoFib-114, Upstream GHC Testsuite, Self-Hosted `ghc.dll`, & `.NET NativeAOT` `clr-unknown-net10-aot-ghc`)
- Lofty Compiler Architecture Goals:
  - [UNSTARTED] Zero-Temp-File In-Memory Compiler Pipeline, `-dynamic-too` Abolition, & Zero-Copy `mmap` Package Interface/Atom Packs (`.pkg-cas` —...
- Upstream / Stable-GHC Native Backend Track: ARMv7-A & z/Linux `s390x` Native Code Generators (`-fasm`):
  - [UNSTARTED] z/Linux `s390x` Native Code Generator (`-fasm` `GHC.CmmToAsm.S390X.` & `MSTG 3.0 -> s390x` Direct Big-Endian `ELF64` `EM_S390`) (low...
- Pre-Release Cleanup & Hardening:
  - [UNSTARTED] Industrial-Grade Upstream-GHC Consolidation, `native-hs/` Island Retirement, Totality/`Note [...]` Gate, & Adversarial Qualification...
  - [UNSTARTED] Flag Sprawl Audit & Branch Simplification (`-Dghcjvm.`, compiler `-f` toggles, & experimental ISO/wave switches)
  - [UNSTARTED] Massive Stackage 9.14 Snapshot Build & Differential Package Test-Suite Conformance Campaign (`native-hs/stackage-conformance/`...
  - [UNSTARTED] End-to-End Demo Highlights & Flagship Application Suite (`ghcup`, `cabal-install`, `pandoc`, `simplex-chat`, `cardano-node`, `alex`...
- Ambitious Goals:
  - [UNSTARTED] Dependent Haskell (` (strictly isolated add-on branch `feat/dependent-haskell-slice1` — NEVER merge into `master`)
- Upstream Rebase & Low-Friction Maintainability:
  - [UNSTARTED] Additive-First GHC Customisations & Low-Friction Upstream Rebase Discipline
- High-Fidelity Packaging & Multi-Platform Distribution:
  - [UNSTARTED] Production-Grade Multi-Platform Distribution & Package Repositories


## Recent master Landings

- `fb917b7a3` 2026-11-27 17:36 [GEN] feat(ghcd): Slice 11 workspace symbol search, document symbols and call hierarchy
- `f6a200ecd` 2026-11-27 17:58 [PERF] test(testsuite): close Batch 23B perf/safeHaskell/codeGen pixel bucket (Slot 2A)
- `0fb305af8` 2026-11-27 17:58 [PERF] test(testsuite): close Batch 22B perf/compiler pixel bucket via tarball-backed closure (Slot 2A)
- `8771dcd12` 2026-11-27 17:31 [PERF] perf(compiler,w43): merge single-use chained-add constants into one ldc
- `2679bde96` 2026-11-27 17:15 [PERF] perf(rts,w43): outline ByteArray double epoch+locked tail under FreqInlineSize
- `f58a375cd` 2026-11-27 17:55 [GEN] dashboard: add L4 Release & Distribution tier to Dependency Graph
- `5df81804b` 2026-11-27 17:42 [GEN] chore(dashboard): render inline Markdown (code/bold/italic) in Open & Distant TODOs Section and Item cells
- `6d7364ac1` 2026-11-27 17:41 [GEN] docs(todo): check off 5 completed TODOs and classify remaining open items truthfully on dashboard
- `bf3420233` 2026-11-27 17:31 [GEN] fix(dashboard): enforce >=6-day gap before final heatmap date label so 11-26/11-27 never overlap
- `1c26d7f35` 2026-11-27 17:30 [GEN] feat(dashboard): add live-parsed Open & Distant TODOs (UNSTARTED) section from TODO.md
- `5ce16812d` 2026-11-27 17:26 [GEN] chore(dashboard): full-scale horizontally scrollable taller Gantt + right-aligned SVG moon/sun theme button
- `d3874bec5` 2026-11-27 17:09 [PIXEL] chore(testsuite): ingest darwin-3 jvm-temurin optasm-j8 10,796-test run
- `bb891203e` 2026-11-27 17:07 [STACKAGE] feat(gantt): self-calibrating model + afternoon calibration sync + record CLI
- `b7c1be510` 2026-11-27 16:47 [CAS/IR] feat(pkg-cas): Slice 7 incremental transitive dep cache and lock-free read validation
- `29cb9f319` 2026-11-27 17:01 [PERF] perf(compiler,w43): fold single-use +0 identity adds to survivor copy
- `f4663ed05` 2026-11-27 16:52 [PERF] perf(rts,w43): outline ByteArray int32 epoch+locked tail under FreqInlineSize
- `79a666a82` 2026-11-27 17:00 [GEN] docs(todo): add high-fidelity multi-platform packaging and distribution roadmap
- `0edf468a4` 2026-11-27 16:54 [PIXEL] chore(testsuite): ingest darwin-3 optasm-j8 and darwin-4 O2-j8 10,796-test runs
- `cd7d57e73` 2026-11-27 16:18 [GEN] feat(ghcd): Slice 10 cross-module rename and semantic tokens
- `d0af69512` 2026-11-27 16:04 [PERF] perf(compiler,w43): fold single-use const+const adds to one ldc
- `27699e109` 2026-11-27 15:55 [PERF] perf(rts,w43): outline ByteArray int64 epoch+locked tail under FreqInlineSize
- `e255234f2` 2026-11-27 16:38 [PIXEL] chore(reports): 16:35 JST ingest remote -j8 pixel runs and refresh dashboard
- `62bdb5b08` 2026-11-27 15:43 [GEN] fix(frontend): home-unit aliases for synthesized manifest constants (Slot 2B)
- `4e16512f3` 2026-11-27 15:27 [PIXEL] feat(pureth,cpp): Slice 8 name hygiene and versioned CPP matrix
- `7f8bbbc40` 2026-11-27 15:36 [PERF] perf(compiler,w43): chain single-use intermediate adds on operand stack
- `9b5154da2` 2026-11-27 15:30 [PERF] perf(rts,w43): outline ByteArray int8 epoch+locked tail under FreqInlineSize
- `671d2c2a8` 2026-11-27 14:55 [RTS] feat(ecosystem): flagship slice 8 live closure — STM retry/orElse queue, streaming checksums, masked teardown 23-4B
- `fb33b4917` 2026-11-27 14:56 [GEN] feat(ghcd): Slice 9 transitive multi-package and 207-boot invalidation
- `46874e980` 2026-11-27 14:57 [PERF] perf(compiler,w43): forward single-use IR leaves past spill slots in emitInline
- `c3df3ca4b` 2026-11-27 14:41 [PERF] perf(rts,w43): outline Apply.combineDrained deep-stack fold under FreqInlineSize
- `b17317251` 2026-11-27 14:38 [CONSOLIDATION] chore(dashboard): 14:38 JST 2h refresh (32/32 parallel merges, native-hs 17 dirs)
- `99072fe0a` 2026-11-27 14:38 [STACKAGE] feat(lane40): flagship cabal freeze-plan and pandoc richdoc probes with differential triad
- `7021da78a` 2026-11-27 14:38 [PERF] feat(lane39): perf-unwind O(1) catch-unwind stress and differential triad
- `46c7f30a3` 2026-11-27 14:38 [GEN] Lane 38: unified GHC.* umbrella hierarchy check (INV-QUAL-001)
- `bc41f0e22` 2026-11-27 14:38 [PIXEL] Lane 36: PureTH testsuite-matrix bridge unblocks th/qq pixels
- `6f37a74f1` 2026-11-27 14:17 [GEN] fix(dashboard): remove DOM appendChild in Gantt mousemove so hover resets cleanly on mouseleave

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100 · P0)"]
    ccs-profiling["CCS & -prof Ways (90/75 · P2)"]
    pure-th["PureTH (Zero iserv) (100/90 · P0)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (95/85 · P0)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100 · P0)"]
    qual-consolidation["Island + Flag Consolidation (97/97 · P2)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (94/80 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (98/88 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (95/70 · P1)"]
    stackage-conformance["Stackage 9.14 Campaign (55/35 · P2)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (65/50 · P2)"]
    release-distribution["Release & Distribution (0/0 · P2)"]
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
    testsuite-pixel --> flagship-apps
    mstg-multibackend --> flagship-apps
    stackage-conformance --> release-distribution
    flagship-apps --> release-distribution
    qual-consolidation --> release-distribution
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 19.8h (done ~2026-11-28 04:55 UTC); total work: 48.5h; effective parallelism: 2.4x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.73x median actual/est over 41 samples (MAE 20.7m); calibrated ETA ~14.5h.

- mstg-multibackend/mb-canon-exec: +0h00m -> +3h00m on BuildLock-1 [P1 H 180m]
- zero-io-pkg-cas/pkgcas-p1-default: +0h00m -> +0h19m on Local-1 [P0 M 19m (raw 30m · M 0.65x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h19m on Local-2 [P1 M 19m (raw 30m · M 0.65x)]
- qual-consolidation/qual-folds: +0h00m -> +0h15m on Local-3 [P2 L 15m (raw 20m · L 0.75x)]
- qual-consolidation/qual-flags: +0h00m -> +0h11m on Local-4 [P2 L 11m (raw 15m · L 0.75x)]
- pure-th/pureth-default-on: +0h00m -> +0h19m on Local-5 [P0 M 19m (raw 30m · M 0.65x)]
- zero-io-pkg-cas/pkgcas-cpp-ci: +0h00m -> +0h16m on Local-6 [P0 M 16m (raw 25m · M 0.65x)]
- stackage-conformance/stackage-wave5: +0h00m -> +10h23m on Remote-1 [P2 X 623m (raw 300m · X 2.08x)] [critical]
- testsuite-pixel/pixel-graal-o2: +0h00m -> +8h19m on Remote-2 [P1 X 499m (raw 240m · X 2.08x)]
- jvm-performance/perf-w41-promo: +3h00m -> +4h30m on BuildLock-1 [P2 H 90m]
- mstg-multibackend/mb-dotnet: +3h00m -> +3h19m on Local-1 [P1 M 19m (raw 30m · M 0.65x)]
- jvm-performance/perf-tier5: +4h30m -> +6h30m on BuildLock-1 [P2 H 120m]
- flagship-apps/flag-cardano: +8h19m -> +9h37m on Local-1 [P2 M 78m (raw 120m · M 0.65x)]
- flagship-apps/flag-simplex: +8h19m -> +9h17m on Local-2 [P2 M 58m (raw 90m · M 0.65x)]
- ccs-profiling/ccs-prof-ways: +8h19m -> +16h38m on Remote-2 [P2 X 499m (raw 240m · X 2.08x)]
- flagship-apps/flag-ghcup: +10h23m -> +10h42m on Local-1 [P2 M 19m (raw 30m · M 0.65x)]
- stackage-conformance/stackage-pixel: +10h23m -> +18h42m on Remote-1 [P2 X 499m (raw 240m · X 2.08x)] [critical]
- release-distribution/dist-relocatable-archives: +18h42m -> +19h11m on Local-1 [P2 M 29m (raw 45m · M 0.65x)] [critical]
- release-distribution/dist-deb-rpm-repos: +19h11m -> +19h50m on Local-1 [P2 M 39m (raw 60m · M 0.65x)] [critical]
- release-distribution/dist-windows-macos-installers: +19h11m -> +19h50m on Local-2 [P2 M 39m (raw 60m · M 0.65x)] [critical]
- release-distribution/dist-ghcup-channel: +19h11m -> +19h30m on Local-3 [P2 L 19m (raw 25m · L 0.75x)]

## Recent master Landings

- `fb917b7a3` 2026-11-27 17:36 [GEN] feat(ghcd): Slice 11 workspace symbol search, document symbols and call hierarchy
- `f6a200ecd` 2026-11-27 17:58 [PERF] test(testsuite): close Batch 23B perf/safeHaskell/codeGen pixel bucket (Slot 2A)
- `0fb305af8` 2026-11-27 17:58 [PERF] test(testsuite): close Batch 22B perf/compiler pixel bucket via tarball-backed closure (Slot 2A)
- `8771dcd12` 2026-11-27 17:31 [PERF] perf(compiler,w43): merge single-use chained-add constants into one ldc
- `2679bde96` 2026-11-27 17:15 [PERF] perf(rts,w43): outline ByteArray double epoch+locked tail under FreqInlineSize
- `f58a375cd` 2026-11-27 17:55 [GEN] dashboard: add L4 Release & Distribution tier to Dependency Graph
- `5df81804b` 2026-11-27 17:42 [GEN] chore(dashboard): render inline Markdown (code/bold/italic) in Open & Distant TODOs Section and Item cells
- `6d7364ac1` 2026-11-27 17:41 [GEN] docs(todo): check off 5 completed TODOs and classify remaining open items truthfully on dashboard
- `bf3420233` 2026-11-27 17:31 [GEN] fix(dashboard): enforce >=6-day gap before final heatmap date label so 11-26/11-27 never overlap
- `1c26d7f35` 2026-11-27 17:30 [GEN] feat(dashboard): add live-parsed Open & Distant TODOs (UNSTARTED) section from TODO.md
- `5ce16812d` 2026-11-27 17:26 [GEN] chore(dashboard): full-scale horizontally scrollable taller Gantt + right-aligned SVG moon/sun theme button
- `d3874bec5` 2026-11-27 17:09 [PIXEL] chore(testsuite): ingest darwin-3 jvm-temurin optasm-j8 10,796-test run
- `bb891203e` 2026-11-27 17:07 [STACKAGE] feat(gantt): self-calibrating model + afternoon calibration sync + record CLI
- `b7c1be510` 2026-11-27 16:47 [CAS/IR] feat(pkg-cas): Slice 7 incremental transitive dep cache and lock-free read validation
- `29cb9f319` 2026-11-27 17:01 [PERF] perf(compiler,w43): fold single-use +0 identity adds to survivor copy
- `f4663ed05` 2026-11-27 16:52 [PERF] perf(rts,w43): outline ByteArray int32 epoch+locked tail under FreqInlineSize
- `79a666a82` 2026-11-27 17:00 [GEN] docs(todo): add high-fidelity multi-platform packaging and distribution roadmap
- `0edf468a4` 2026-11-27 16:54 [PIXEL] chore(testsuite): ingest darwin-3 optasm-j8 and darwin-4 O2-j8 10,796-test runs
- `cd7d57e73` 2026-11-27 16:18 [GEN] feat(ghcd): Slice 10 cross-module rename and semantic tokens
- `d0af69512` 2026-11-27 16:04 [PERF] perf(compiler,w43): fold single-use const+const adds to one ldc
- `27699e109` 2026-11-27 15:55 [PERF] perf(rts,w43): outline ByteArray int64 epoch+locked tail under FreqInlineSize
- `e255234f2` 2026-11-27 16:38 [PIXEL] chore(reports): 16:35 JST ingest remote -j8 pixel runs and refresh dashboard
- `62bdb5b08` 2026-11-27 15:43 [GEN] fix(frontend): home-unit aliases for synthesized manifest constants (Slot 2B)
- `4e16512f3` 2026-11-27 15:27 [PIXEL] feat(pureth,cpp): Slice 8 name hygiene and versioned CPP matrix
- `7f8bbbc40` 2026-11-27 15:36 [PERF] perf(compiler,w43): chain single-use intermediate adds on operand stack
- `9b5154da2` 2026-11-27 15:30 [PERF] perf(rts,w43): outline ByteArray int8 epoch+locked tail under FreqInlineSize
- `671d2c2a8` 2026-11-27 14:55 [RTS] feat(ecosystem): flagship slice 8 live closure — STM retry/orElse queue, streaming checksums, masked teardown 23-4B
- `fb33b4917` 2026-11-27 14:56 [GEN] feat(ghcd): Slice 9 transitive multi-package and 207-boot invalidation
- `46874e980` 2026-11-27 14:57 [PERF] perf(compiler,w43): forward single-use IR leaves past spill slots in emitInline
- `c3df3ca4b` 2026-11-27 14:41 [PERF] perf(rts,w43): outline Apply.combineDrained deep-stack fold under FreqInlineSize
- `b17317251` 2026-11-27 14:38 [CONSOLIDATION] chore(dashboard): 14:38 JST 2h refresh (32/32 parallel merges, native-hs 17 dirs)
- `99072fe0a` 2026-11-27 14:38 [STACKAGE] feat(lane40): flagship cabal freeze-plan and pandoc richdoc probes with differential triad
- `7021da78a` 2026-11-27 14:38 [PERF] feat(lane39): perf-unwind O(1) catch-unwind stress and differential triad
- `46c7f30a3` 2026-11-27 14:38 [GEN] Lane 38: unified GHC.* umbrella hierarchy check (INV-QUAL-001)
- `bc41f0e22` 2026-11-27 14:38 [PIXEL] Lane 36: PureTH testsuite-matrix bridge unblocks th/qq pixels
- `6f37a74f1` 2026-11-27 14:17 [GEN] fix(dashboard): remove DOM appendChild in Gantt mousemove so hover resets cleanly on mouseleave

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-graal-normal: 6,448/10,796 (59.7%)
- aarch64-darwin-4.lan: active - angerman         57247   0.0  0.0 435580208   4160   ??  SN    8:03PM   0:46.65 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
