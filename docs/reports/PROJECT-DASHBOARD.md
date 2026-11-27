# GHC-JVM Project Dashboard

HEAD `99072fe0a` - master - Generated 2026-11-27 05:38 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 18 dirs (97.2% retired)
- TODO: 138 / 163 (84.7% [x]); flags: 122 permanent, 256 slated for retirement
- Fleet: 204 commits / 24h; 22 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 204 commits; 7d: 615; 14d: 925; 28d: 1702; 56d: 4902; Since 2026-08-20: 7,398 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 80% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 85% | 68% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 80% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 90% | 75% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 95% | 72% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 97% | 97% | 228 -> 18 dirs (97.2% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 88% | 70% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 96% | 84% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 92% | 65% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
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

Work-breakdown audit: 8 IN_FLIGHT, 15 READY_PARALLEL, 11 DEP_GATED across 11 incomplete tracks.

Capacity and priority: P0 unblockers: 5 slices (1 IN_FLIGHT, 4 READY_PARALLEL); class L 4, M 22, H 3, X 5; ~2600 min total (H/X serialized on build lock).

- cas-declscc: P0 - 2 slices [L 20m, M 30m]
- ccs-profiling: P2 - 2 slices [M 25m, X 240m]
- pure-th: P0 - 2 slices [X 75m, M 30m]
- zero-io-pkg-cas: P0 - 3 slices [M 30m, M 25m, M 45m]
- ghcd-daemon: P0 - 2 slices [M 30m, M 25m]
- qual-consolidation: P2 - 4 slices [L 20m, L 15m, L 15m, M 45m]
- jvm-performance: P2 - 5 slices [H 90m, M 30m, M 30m, M 30m, H 120m]
- testsuite-pixel: P1 - 2 slices [X 300m, M 60m]
- mstg-multibackend: P1 - 3 slices [H 180m, M 30m, M 60m]
- stackage-conformance: P2 - 3 slices [X 300m, M 40m, X 240m]
- flagship-apps: P2 - 6 slices [M 60m, M 60m, M 60m, M 90m, M 120m, M 30m]
- dependent-haskell: P2 - 0 slices [complete]

## Recent master Landings

- `99072fe0a` 2026-11-27 14:38 [STACKAGE] feat(lane40): flagship cabal freeze-plan and pandoc richdoc probes with differential triad
- `7021da78a` 2026-11-27 14:38 [PERF] feat(lane39): perf-unwind O(1) catch-unwind stress and differential triad
- `46c7f30a3` 2026-11-27 14:38 [GEN] Lane 38: unified GHC.* umbrella hierarchy check (INV-QUAL-001)
- `bc41f0e22` 2026-11-27 14:38 [PIXEL] Lane 36: PureTH testsuite-matrix bridge unblocks th/qq pixels
- `6f37a74f1` 2026-11-27 14:17 [GEN] fix(dashboard): remove DOM appendChild in Gantt mousemove so hover resets cleanly on mouseleave
- `5931a7cb6` 2026-11-27 14:12 [GEN] Gantt interactive UX v2: titles, hover auto-expand, dep highlight, live progress
- `1f6b7edac` 2026-11-27 13:44 [GEN] feat(ghcd): Slice 8 cross-module definition, references and completion
- `eeb006fff` 2026-11-27 13:43 [CAS/IR] feat(pkg-cas): Slice 6 deterministic GC and corruption fuzzing
- `1b163460b` 2026-11-27 13:37 [PERF] perf(rts,w43): delegate StmTxn.scrubForPool cold arms to shared reset helpers
- `588d889e4` 2026-11-27 14:01 [GEN] Lane 34: PowerPC64 NCG Slice 2 (IEEE-754 FPR, tail calls, ELFv2 frames)
- `d342542cc` 2026-11-27 14:01 [GEN] Lane 33: additive-first GHC upstream rebase patch-surface auditor
- `0ec88f94b` 2026-11-27 14:01 [PERF] feat(lane32): perf-bignum & perf-conc RTS fast-path verification & contention stress triad
- `14108425f` 2026-11-27 13:36 [CAS/IR] chore(integrate): reconcile cas-ghc-lib docstring, remove got-info-table, pin 21b baseline
- `f99e3e869` 2026-11-27 13:24 [CONSOLIDATION] feat(fold,22-1B): fold boot/metadata into driver, core-sem-cas into mstg
- `04f4fb360` 2026-11-27 13:26 [GEN] test(dashboard): verify 5-segment forward-entry S-bend connectors in GanttZeroOverlapAndArrowsTest
- `46f0ccb08` 2026-11-27 13:26 [GEN] chore(dashboard): S-bend Gantt arrows when pred end == succ start + animated [////] stripes on IN_FLIGHT bars
- `27dbe6aa2` 2026-11-27 13:01 [MULTIBACKEND] feat(multibackend): canonical live-exec slice 2, external manifest constants 22-4A
- `f57e70008` 2026-11-27 13:03 [PIXEL] chore(testsuite): ingest darwin-4 jvm-temurin normal -j8 run (2nd longitudinal commit)
- `0f9fa6817` 2026-11-27 12:43 [GEN] Dashboard: zero-overlap Gantt sub-row packing and clean forward connectors
- `800be44a8` 2026-11-27 12:38 [GEN] feat(lane30): flagship ShellCheck lexer/AST/linter kernel probe with differential triad
- `c8fb3acd9` 2026-11-27 12:38 [GEN] feat(lane29): -prof/-xc multi-module qual corpus with .prof differential oracle
- `1325f049c` 2026-11-27 12:38 [CAS/IR] feat(lane28): prebuilt .pkg-cas multi-way unit loader & -dynamic-too abolition
- `9533f5895` 2026-11-27 12:38 [CAS/IR] feat(lane27): default-on intra-unit CAS hash cache with pin verification (cas-default-on)
- `48c4566a3` 2026-11-27 11:36 [PIXEL] fix(pixels): elide wired global void# actual in pure-worker multi calls (Slot 2B)
- `1849e5512` 2026-11-27 12:00 [PERF] perf(rts,w43): canonicalize ApplyBootstrap onto Apply's sealed lane readers
- `446b901b1` 2026-11-27 12:15 [GEN] Dashboard: unshaded Tufte pace sparkline and past 6h completed work bars on Gantt
- `d6b1a6977` 2026-11-27 12:03 [GEN] Dashboard: Day-1 heatmap since 2026-08-20 with total pill, full-hour Gantt axis
- `17839c768` 2026-11-27 11:51 [GEN] docs(todo): add additive-first GHC customisations and low-friction upstream rebase goal
- `1b367dfaf` 2026-11-27 11:50 [STACKAGE] feat(lane26): Stackage C-FFI zlib/cbor/sqlite FFM shims with differential triad
- `d42d6a5f8` 2026-11-27 11:50 [GEN] feat(lane25): expand Note cross-ref linter to .py, repair dangling See Note refs
- `2e6e9cf9e` 2026-11-27 11:50 [STACKAGE] feat(lane24): unified prefix installer for drop-in ghc/ghc-pkg/cabal/hls backed by ghcd
- `8b443ee28` 2026-11-27 11:50 [CAS/IR] feat(lane23): unified GHC.Core.Cas / GHC.Driver.DeclScc namespace (cas-ghc-lib)
- `877f46b39` 2026-11-27 11:50 [GEN] feat(lane22): 207-boot-module GreenCst random-edit commutation fuzzer (ghcd-fuzz207)
- `dd31af926` 2026-11-27 11:39 [GEN] chore(dashboard): rotate heatmap X-axis labels -45deg and add live soft-red Gantt Now line
- `99c7595ae` 2026-11-27 11:37 [GEN] chore(dashboard): extend micro-heatmap to 90d x 24h with one-line top pace sparkline
- `94513bdce` 2026-11-27 11:28 [STACKAGE] chore(integrate): reconcile Batch-21 SourceDriver.Request overload, native-cli libdir, and triad checks

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/80 · P0)"]
    ccs-profiling["CCS & -prof Ways (85/68 · P2)"]
    pure-th["PureTH (Zero iserv) (100/80 · P0)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (90/75 · P0)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (95/72 · P0)"]
    qual-consolidation["Island + Flag Consolidation (97/97 · P2)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (88/70 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (96/84 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (92/65 · P1)"]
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
    class flagship-apps ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 11.0h (done ~2026-11-27 16:38 UTC); total work: 43.3h; effective parallelism: 3.9x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.54x median actual/est over 20 samples (MAE 17.6m); calibrated ETA ~6.0h.

- mstg-multibackend/mb-canon-exec: +0h00m -> +3h00m on BuildLock-1 [P1 H 180m]
- zero-io-pkg-cas/pkgcas-p1-default: +0h00m -> +0h30m on Local-1 [P0 M 30m]
- testsuite-pixel/pixel-triage: +0h00m -> +1h00m on Local-2 [P1 M 60m]
- qual-consolidation/qual-folds: +0h00m -> +0h20m on Local-3 [P2 L 20m]
- qual-consolidation/qual-flags: +0h00m -> +0h15m on Local-4 [P2 L 15m]
- qual-consolidation/qual-notes: +0h00m -> +0h15m on Local-5 [P2 L 15m]
- ghcd-daemon/ghcd-fuzz207: +0h00m -> +0h30m on Local-6 [P0 M 30m]
- stackage-conformance/stackage-wave5: +0h00m -> +5h00m on Remote-1 [P2 X 300m] [critical]
- pure-th/pureth-pixel-unblock: +0h00m -> +1h15m on Remote-2 [P0 X 75m]
- cas-declscc/cas-ghc-lib: +0h15m -> +0h35m on Local-4 [P0 L 20m]
- zero-io-pkg-cas/pkgcas-cpp-ci: +0h15m -> +0h40m on Local-5 [P0 M 25m]
- mstg-multibackend/mb-s390x-slice2: +0h20m -> +0h50m on Local-3 [P1 M 30m]
- zero-io-pkg-cas/pkgcas-dynamic-too: +0h30m -> +1h15m on Local-1 [P0 M 45m]
- ghcd-daemon/ghcd-install-cutover: +0h30m -> +0h55m on Local-6 [P0 M 25m]
- cas-declscc/cas-default-on: +0h35m -> +1h05m on Local-4 [P0 M 30m]
- stackage-conformance/stackage-ffi: +0h40m -> +1h20m on Local-5 [P2 M 40m]
- ccs-profiling/ccs-qual-corpus: +0h50m -> +1h15m on Local-3 [P2 M 25m]
- qual-consolidation/qual-unified: +0h55m -> +1h40m on Local-6 [P2 M 45m]
- flagship-apps/flag-shellcheck: +1h00m -> +1h30m on Local-2 [P2 M 30m]
- jvm-performance/perf-bignum: +1h05m -> +1h35m on Local-4 [P2 M 30m]
- pure-th/pureth-default-on: +1h15m -> +1h45m on Local-1 [P0 M 30m]
- jvm-performance/perf-conc: +1h15m -> +1h45m on Local-3 [P2 M 30m]
- testsuite-pixel/pixel-graal-o2: +1h15m -> +6h15m on Remote-2 [P1 X 300m]
- jvm-performance/perf-unwind: +1h20m -> +1h50m on Local-5 [P2 M 30m]
- jvm-performance/perf-w41-promo: +3h00m -> +4h30m on BuildLock-1 [P2 H 90m]
- mstg-multibackend/mb-dotnet: +3h00m -> +4h00m on Local-1 [P1 M 60m]
- jvm-performance/perf-tier5: +4h30m -> +6h30m on BuildLock-1 [P2 H 120m]
- flagship-apps/flag-cabal: +5h00m -> +6h00m on Local-1 [P2 M 60m]
- flagship-apps/flag-ghcup: +5h00m -> +6h00m on Local-2 [P2 M 60m]
- flagship-apps/flag-pandoc: +5h00m -> +6h00m on Local-3 [P2 M 60m]
- stackage-conformance/stackage-pixel: +5h00m -> +9h00m on Remote-1 [P2 X 240m] [critical]
- ccs-profiling/ccs-prof-ways: +6h15m -> +10h15m on Remote-2 [P2 X 240m]
- flagship-apps/flag-cardano: +9h00m -> +11h00m on Local-1 [P2 M 120m] [critical]
- flagship-apps/flag-simplex: +9h00m -> +10h30m on Local-2 [P2 M 90m]

## Recent master Landings

- `99072fe0a` 2026-11-27 14:38 [STACKAGE] feat(lane40): flagship cabal freeze-plan and pandoc richdoc probes with differential triad
- `7021da78a` 2026-11-27 14:38 [PERF] feat(lane39): perf-unwind O(1) catch-unwind stress and differential triad
- `46c7f30a3` 2026-11-27 14:38 [GEN] Lane 38: unified GHC.* umbrella hierarchy check (INV-QUAL-001)
- `bc41f0e22` 2026-11-27 14:38 [PIXEL] Lane 36: PureTH testsuite-matrix bridge unblocks th/qq pixels
- `6f37a74f1` 2026-11-27 14:17 [GEN] fix(dashboard): remove DOM appendChild in Gantt mousemove so hover resets cleanly on mouseleave
- `5931a7cb6` 2026-11-27 14:12 [GEN] Gantt interactive UX v2: titles, hover auto-expand, dep highlight, live progress
- `1f6b7edac` 2026-11-27 13:44 [GEN] feat(ghcd): Slice 8 cross-module definition, references and completion
- `eeb006fff` 2026-11-27 13:43 [CAS/IR] feat(pkg-cas): Slice 6 deterministic GC and corruption fuzzing
- `1b163460b` 2026-11-27 13:37 [PERF] perf(rts,w43): delegate StmTxn.scrubForPool cold arms to shared reset helpers
- `588d889e4` 2026-11-27 14:01 [GEN] Lane 34: PowerPC64 NCG Slice 2 (IEEE-754 FPR, tail calls, ELFv2 frames)
- `d342542cc` 2026-11-27 14:01 [GEN] Lane 33: additive-first GHC upstream rebase patch-surface auditor
- `0ec88f94b` 2026-11-27 14:01 [PERF] feat(lane32): perf-bignum & perf-conc RTS fast-path verification & contention stress triad
- `14108425f` 2026-11-27 13:36 [CAS/IR] chore(integrate): reconcile cas-ghc-lib docstring, remove got-info-table, pin 21b baseline
- `f99e3e869` 2026-11-27 13:24 [CONSOLIDATION] feat(fold,22-1B): fold boot/metadata into driver, core-sem-cas into mstg
- `04f4fb360` 2026-11-27 13:26 [GEN] test(dashboard): verify 5-segment forward-entry S-bend connectors in GanttZeroOverlapAndArrowsTest
- `46f0ccb08` 2026-11-27 13:26 [GEN] chore(dashboard): S-bend Gantt arrows when pred end == succ start + animated [////] stripes on IN_FLIGHT bars
- `27dbe6aa2` 2026-11-27 13:01 [MULTIBACKEND] feat(multibackend): canonical live-exec slice 2, external manifest constants 22-4A
- `f57e70008` 2026-11-27 13:03 [PIXEL] chore(testsuite): ingest darwin-4 jvm-temurin normal -j8 run (2nd longitudinal commit)
- `0f9fa6817` 2026-11-27 12:43 [GEN] Dashboard: zero-overlap Gantt sub-row packing and clean forward connectors
- `800be44a8` 2026-11-27 12:38 [GEN] feat(lane30): flagship ShellCheck lexer/AST/linter kernel probe with differential triad
- `c8fb3acd9` 2026-11-27 12:38 [GEN] feat(lane29): -prof/-xc multi-module qual corpus with .prof differential oracle
- `1325f049c` 2026-11-27 12:38 [CAS/IR] feat(lane28): prebuilt .pkg-cas multi-way unit loader & -dynamic-too abolition
- `9533f5895` 2026-11-27 12:38 [CAS/IR] feat(lane27): default-on intra-unit CAS hash cache with pin verification (cas-default-on)
- `48c4566a3` 2026-11-27 11:36 [PIXEL] fix(pixels): elide wired global void# actual in pure-worker multi calls (Slot 2B)
- `1849e5512` 2026-11-27 12:00 [PERF] perf(rts,w43): canonicalize ApplyBootstrap onto Apply's sealed lane readers
- `446b901b1` 2026-11-27 12:15 [GEN] Dashboard: unshaded Tufte pace sparkline and past 6h completed work bars on Gantt
- `d6b1a6977` 2026-11-27 12:03 [GEN] Dashboard: Day-1 heatmap since 2026-08-20 with total pill, full-hour Gantt axis
- `17839c768` 2026-11-27 11:51 [GEN] docs(todo): add additive-first GHC customisations and low-friction upstream rebase goal
- `1b367dfaf` 2026-11-27 11:50 [STACKAGE] feat(lane26): Stackage C-FFI zlib/cbor/sqlite FFM shims with differential triad
- `d42d6a5f8` 2026-11-27 11:50 [GEN] feat(lane25): expand Note cross-ref linter to .py, repair dangling See Note refs
- `2e6e9cf9e` 2026-11-27 11:50 [STACKAGE] feat(lane24): unified prefix installer for drop-in ghc/ghc-pkg/cabal/hls backed by ghcd
- `8b443ee28` 2026-11-27 11:50 [CAS/IR] feat(lane23): unified GHC.Core.Cas / GHC.Driver.DeclScc namespace (cas-ghc-lib)
- `877f46b39` 2026-11-27 11:50 [GEN] feat(lane22): 207-boot-module GreenCst random-edit commutation fuzzer (ghcd-fuzz207)
- `dd31af926` 2026-11-27 11:39 [GEN] chore(dashboard): rotate heatmap X-axis labels -45deg and add live soft-red Gantt Now line
- `99c7595ae` 2026-11-27 11:37 [GEN] chore(dashboard): extend micro-heatmap to 90d x 24h with one-line top pace sparkline
- `94513bdce` 2026-11-27 11:28 [STACKAGE] chore(integrate): reconcile Batch-21 SourceDriver.Request overload, native-cli libdir, and triad checks

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-temurin-optasm-j8: 10,043/10,796 (93.0%)
- aarch64-darwin-4.lan: active - angerman         57247   0.0  0.1 435578672  19968   ??  SN    8:03PM   0:30.96 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
