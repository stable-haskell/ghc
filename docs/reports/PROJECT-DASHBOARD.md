# GHC-JVM Project Dashboard

HEAD `906e8b3cc` - master - Generated 2026-11-26 17:35 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/6,069 stock-passing (94.4%) on normal (-O0)
- Island consolidation: 228 -> 40 dirs (87.0% retired)
- TODO: 138 / 162 (85.2% [x]); flags: 122 permanent, 254 slated for retirement
- Fleet: 117 commits / 24h; 22 worktrees tracked

## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 65% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 75% | 55% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof slice landed (8a00c36a7) | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 65% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired (e04200dbe, d57a93f4f) | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 80% | 62% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 50% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 87% | 87% | 228 -> 40 dirs (87.0% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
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

Work-breakdown audit: 9 IN_FLIGHT, 16 READY_PARALLEL, 11 DEP_GATED across 11 incomplete tracks.

## Recent master Landings

- `906e8b3cc` 2026-11-27 02:35 [CONSOLIDATION] chore(flag-sprawl): refresh registry after Lanes 5B-7B
- `f0bcf6b72` 2026-11-27 00:45 [CAS/IR] feat(lane7b): opt-in CAS phase-hook wire (CoreSemCasHook + CasPhaseHookAdapter + triad)
- `5de79e0ec` 2026-11-27 00:47 [GEN] feat(lane6b): PureTH TH/QQ burndown classifier and zero-iserv verification runner
- `462fb0ec2` 2026-11-27 00:45 [PERF] feat(lane5b): O(1) catch-unwind triad Wave42O1CatchUnwindCheck (WO-RTS-O1-CATCH-UNWIND)
- `b233d2f2f` 2026-11-27 01:45 [GEN] feat(pureth): Slice 4 instance/reify/location splices in PureThPhaseHook
- `cb9200fcc` 2026-11-27 01:49 [GEN] fix(driver): caller-relative frontend source spelling (bucket-14b)
- `4d0455454` 2026-11-27 01:24 [GEN] fix(frontend): entity-keyed JSTG ns for type-data constructors (bucket-14a)
- `9683748b1` 2026-11-27 01:01 [CONSOLIDATION] fix(tests,flag-sprawl): register profOutput and update folded native-hs test paths
- `ca79117dd` 2026-11-27 00:10 [RTS] feat(rts,prof): Slice 3 multi-module CCS/-p/-xc attribution and reporting
- `50321048c` 2026-11-27 00:42 [GEN] feat(ghcd): harden Slice 3 latency, workspace navigation, conditional pause
- `3ace7bb86` 2026-11-27 00:16 [CAS/IR] feat(pkg-cas): deterministic multi-module .pkg-cas build cache (Slice 3)
- `c42f0d1ff` 2026-11-27 00:31 [RTS] fix(frontend): link frontend with -rtsopts for +RTS argv (WO-13-1A)

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/65)"]
    ccs-profiling["CCS & -prof Ways (75/55)"]
    pure-th["PureTH (Zero iserv) (100/65)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (80/62)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (85/50)"]
    qual-consolidation["Island + Flag Consolidation (87/87)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (88/70)"]
    testsuite-pixel["Pixel Matrix (10,796) (96/84)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (90/58)"]
    stackage-conformance["Stackage 9.14 Campaign (45/28)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (45/28)"]
    dependent-haskell["Dependent Haskell (Iso) (90/90)"]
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
    class ccs-profiling ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```

## Recent master Landings

- `906e8b3cc` 2026-11-27 02:35 [CONSOLIDATION] chore(flag-sprawl): refresh registry after Lanes 5B-7B
- `f0bcf6b72` 2026-11-27 00:45 [CAS/IR] feat(lane7b): opt-in CAS phase-hook wire (CoreSemCasHook + CasPhaseHookAdapter + triad)
- `5de79e0ec` 2026-11-27 00:47 [GEN] feat(lane6b): PureTH TH/QQ burndown classifier and zero-iserv verification runner
- `462fb0ec2` 2026-11-27 00:45 [PERF] feat(lane5b): O(1) catch-unwind triad Wave42O1CatchUnwindCheck (WO-RTS-O1-CATCH-UNWIND)
- `b233d2f2f` 2026-11-27 01:45 [GEN] feat(pureth): Slice 4 instance/reify/location splices in PureThPhaseHook
- `cb9200fcc` 2026-11-27 01:49 [GEN] fix(driver): caller-relative frontend source spelling (bucket-14b)
- `4d0455454` 2026-11-27 01:24 [GEN] fix(frontend): entity-keyed JSTG ns for type-data constructors (bucket-14a)
- `9683748b1` 2026-11-27 01:01 [CONSOLIDATION] fix(tests,flag-sprawl): register profOutput and update folded native-hs test paths
- `ca79117dd` 2026-11-27 00:10 [RTS] feat(rts,prof): Slice 3 multi-module CCS/-p/-xc attribution and reporting
- `50321048c` 2026-11-27 00:42 [GEN] feat(ghcd): harden Slice 3 latency, workspace navigation, conditional pause
- `3ace7bb86` 2026-11-27 00:16 [CAS/IR] feat(pkg-cas): deterministic multi-module .pkg-cas build cache (Slice 3)
- `c42f0d1ff` 2026-11-27 00:31 [RTS] fix(frontend): link frontend with -rtsopts for +RTS argv (WO-13-1A)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-temurin-O2: 3,914/10,796 (36.3%)
- aarch64-darwin-4.lan: active - scripts/run_native_vs_jvm_bench.py --tier 1,2,3 --mode warm --jvm both --opt O1 --reuse-native-from /private/tmp/w42-run
- aarch64-darwin-5.lan: idle - reachable, queue idle
