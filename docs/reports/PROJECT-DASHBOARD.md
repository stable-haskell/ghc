# GHC-JVM Project Dashboard

HEAD `65b661149` - master - Generated 2026-11-27 01:28 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 23 dirs (94.9% retired)
- TODO: 138 / 162 (85.2% [x]); flags: 122 permanent, 256 slated for retirement
- Fleet: 189 commits / 24h; 22 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 189 commits; 72h: 331; 14d: 874; peak 20/hr at 2026-11-14T01.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 65% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 75% | 55% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof slice landed (8a00c36a7) | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 65% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired (e04200dbe, d57a93f4f) | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 80% | 62% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 50% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 95% | 95% | 228 -> 23 dirs (94.9% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 88% | 70% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 96% | 84% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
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

- `65b661149` 2026-11-27 10:27 [PERF] Dashboard: compact 1/4-size hourly heatmap + Geomean-style 72h sparkline + estimate calibration
- `eb859df88` 2026-11-27 10:15 [GEN] Dashboard: commit-feed overflow clip + full hover card, estimated DAG Gantt timeline
- `2c2adc4be` 2026-11-27 10:11 [PIXEL] fix(testsuite): strip (way) suffix on stock junit ingest (7,776 PASS + verbatim summary, 67/67 tests OK)
- `1bc457286` 2026-11-27 10:09 [PIXEL] feat(testsuite): ingest real upstream stock-ghc-oracle runtests.py -j8 baseline (7,780 PASS + verbatim summary)
- `b4395f1f4` 2026-11-27 10:08 [GEN] feat(lane19): drop-in hls wrapper backed by ghcd --lsp
- `dd41d2429` 2026-11-27 10:08 [RTS] feat(ccs): Lane 18 wire -prof/-fprof-auto/-xc CLI flags via DriverPhaseHooks
- `c73ae1354` 2026-11-27 10:08 [GEN] feat(ghcd): Lane 17 weak-memory concurrency and safe-point litmus suite
- `c3c94d951` 2026-11-27 10:08 [CAS/IR] feat(lane16): NativeHsCpp vs clang -E -traditional differential oracle (pkgcas-cpp-oracle)
- `2270097e4` 2026-11-27 10:08 [GEN] feat(pureth): Slice 7 multi-module real-corpus aeson/lens qualification
- `f0a32e8eb` 2026-11-27 10:08 [CAS/IR] feat(lane14): 207-boot-module DeclSCC/CoreSemHasher qualification (cas-boot207)
- `9866aca49` 2026-11-27 10:04 [GEN] Dashboard: hourly commit activity heatmap and 72h bar chart
- `2ce50adda` 2026-11-27 09:53 [STACKAGE] feat(ecosystem): flagship strict-State/CPS-parser live parity Slice 7
- `4d032d7e8` 2026-11-27 09:53 [GEN] feat(ghcd): Slice 7 multi-module check and cross-module DAP stepping
- `d16ac54e7` 2026-11-27 09:02 [PIXEL] fix(driver): close driver pixel FAIL cluster without test-name special-casing
- `238aff36c` 2026-11-27 09:01 [PERF] perf(rts,w43): enterFromStack reads shared sealed count tables, back under FreqInlineSize
- `fd8f12c69` 2026-11-27 09:48 [GEN] chore(dashboard): extend Recent master Landings feed from 12 to 36 commits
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
    class ccs-profiling ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 26.0h (done ~2026-11-28 03:28 UTC); total work: 54.6h; effective parallelism: 2.1x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.54x median actual/est over 20 samples (MAE 17.6m); calibrated ETA ~14.2h.

- zero-io-pkg-cas/pkgcas-p1-cutover: +0h00m -> +1h30m on BuildLock-1 [P0 H 90m]
- cas-declscc/cas-wire-driver: +0h00m -> +0h45m on Local-1 [P0 M 45m]
- cas-declscc/cas-ghc-lib: +0h00m -> +0h20m on Local-2 [P0 L 20m]
- zero-io-pkg-cas/pkgcas-cpp-oracle: +0h00m -> +0h25m on Local-3 [P0 L 25m]
- ghcd-daemon/ghcd-jcstress: +0h00m -> +0h45m on Local-4 [P0 M 45m]
- pure-th/pureth-burndown: +0h00m -> +3h00m on Remote-1 [P0 X 180m] [critical]
- cas-declscc/cas-boot207: +1h30m -> +3h30m on BuildLock-1 [P0 H 120m]
- pure-th/pureth-corpus: +3h00m -> +4h00m on Local-1 [P0 M 60m] [critical]
- mstg-multibackend/mb-canon-exec: +3h30m -> +6h30m on BuildLock-1 [P1 H 180m]
- mstg-multibackend/mb-s390x: +3h30m -> +4h15m on Local-2 [P1 M 45m]
- jvm-performance/perf-bignum: +3h30m -> +4h00m on Local-3 [P2 M 30m]
- jvm-performance/perf-conc: +3h30m -> +4h00m on Local-4 [P2 M 30m]
- jvm-performance/perf-unwind: +3h30m -> +4h00m on Local-5 [P2 M 30m]
- jvm-performance/perf-w41-promo: +6h30m -> +8h00m on BuildLock-1 [P2 H 90m]
- zero-io-pkg-cas/pkgcas-dynamic-too: +8h00m -> +9h30m on BuildLock-1 [P0 H 90m]
- ghcd-daemon/ghcd-fuzz207: +9h30m -> +11h30m on BuildLock-1 [P0 H 120m]
- testsuite-pixel/pixel-triage: +9h30m -> +10h30m on Local-1 [P1 M 60m]
- testsuite-pixel/pixel-graal-o2: +9h30m -> +14h30m on Remote-1 [P1 X 300m] [critical]
- ghcd-daemon/ghcd-single-binary: +11h30m -> +12h30m on BuildLock-1 [P0 H 60m]
- mstg-multibackend/mb-dotnet: +12h30m -> +15h00m on BuildLock-1 [P1 H 150m]
- ghcd-daemon/ghcd-hls-wrapper: +12h30m -> +12h50m on Local-1 [P0 L 20m]
- ccs-profiling/ccs-frontend-wire: +12h50m -> +13h20m on Local-1 [P2 M 30m]
- qual-consolidation/qual-folds: +12h50m -> +13h10m on Local-2 [P2 L 20m]
- qual-consolidation/qual-flags: +12h50m -> +13h05m on Local-3 [P2 L 15m]
- qual-consolidation/qual-notes: +12h50m -> +13h05m on Local-4 [P2 L 15m]
- qual-consolidation/qual-unified: +13h10m -> +13h55m on Local-2 [P2 M 45m]
- ccs-profiling/ccs-prof-ways: +13h20m -> +17h20m on Remote-2 [P2 X 240m]
- jvm-performance/perf-tier5: +15h00m -> +17h00m on BuildLock-1 [P2 H 120m]
- stackage-conformance/stackage-ffi: +15h00m -> +15h40m on Local-1 [P2 M 40m]
- stackage-conformance/stackage-wave5: +15h00m -> +20h00m on Remote-1 [P2 X 300m] [critical]
- stackage-conformance/stackage-pixel: +20h00m -> +24h00m on Remote-1 [P2 X 240m] [critical]
- flagship-apps/flag-cardano: +24h00m -> +26h00m on Local-1 [P2 M 120m] [critical]
- flagship-apps/flag-simplex: +24h00m -> +25h30m on Local-2 [P2 M 90m]
- flagship-apps/flag-cabal: +24h00m -> +25h00m on Local-3 [P2 M 60m]
- flagship-apps/flag-ghcup: +24h00m -> +25h00m on Local-4 [P2 M 60m]
- flagship-apps/flag-pandoc: +24h00m -> +25h00m on Local-5 [P2 M 60m]
- flagship-apps/flag-shellcheck: +24h00m -> +24h30m on Local-6 [P2 M 30m]

## Recent master Landings

- `65b661149` 2026-11-27 10:27 [PERF] Dashboard: compact 1/4-size hourly heatmap + Geomean-style 72h sparkline + estimate calibration
- `eb859df88` 2026-11-27 10:15 [GEN] Dashboard: commit-feed overflow clip + full hover card, estimated DAG Gantt timeline
- `2c2adc4be` 2026-11-27 10:11 [PIXEL] fix(testsuite): strip (way) suffix on stock junit ingest (7,776 PASS + verbatim summary, 67/67 tests OK)
- `1bc457286` 2026-11-27 10:09 [PIXEL] feat(testsuite): ingest real upstream stock-ghc-oracle runtests.py -j8 baseline (7,780 PASS + verbatim summary)
- `b4395f1f4` 2026-11-27 10:08 [GEN] feat(lane19): drop-in hls wrapper backed by ghcd --lsp
- `dd41d2429` 2026-11-27 10:08 [RTS] feat(ccs): Lane 18 wire -prof/-fprof-auto/-xc CLI flags via DriverPhaseHooks
- `c73ae1354` 2026-11-27 10:08 [GEN] feat(ghcd): Lane 17 weak-memory concurrency and safe-point litmus suite
- `c3c94d951` 2026-11-27 10:08 [CAS/IR] feat(lane16): NativeHsCpp vs clang -E -traditional differential oracle (pkgcas-cpp-oracle)
- `2270097e4` 2026-11-27 10:08 [GEN] feat(pureth): Slice 7 multi-module real-corpus aeson/lens qualification
- `f0a32e8eb` 2026-11-27 10:08 [CAS/IR] feat(lane14): 207-boot-module DeclSCC/CoreSemHasher qualification (cas-boot207)
- `9866aca49` 2026-11-27 10:04 [GEN] Dashboard: hourly commit activity heatmap and 72h bar chart
- `2ce50adda` 2026-11-27 09:53 [STACKAGE] feat(ecosystem): flagship strict-State/CPS-parser live parity Slice 7
- `4d032d7e8` 2026-11-27 09:53 [GEN] feat(ghcd): Slice 7 multi-module check and cross-module DAP stepping
- `d16ac54e7` 2026-11-27 09:02 [PIXEL] fix(driver): close driver pixel FAIL cluster without test-name special-casing
- `238aff36c` 2026-11-27 09:01 [PERF] perf(rts,w43): enterFromStack reads shared sealed count tables, back under FreqInlineSize
- `fd8f12c69` 2026-11-27 09:48 [GEN] chore(dashboard): extend Recent master Landings feed from 12 to 36 commits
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

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: active - angerman         50163   0.0  0.0 435581920   3424   ??  SN    3:50PM   0:17.96 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
