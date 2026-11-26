# GHC-JVM Project Dashboard

HEAD `a16f051aa` - master - Generated 2026-11-26 09:35 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/6,069 stock-passing (94.4%) on normal (-O0)
- Island consolidation: 228 -> 43 dirs (85.6% retired)
- TODO: 138 / 162 (85.2% [x]); flags: 120 permanent, 264 slated for retirement
- Fleet: 84 commits / 24h; 22 worktrees tracked

## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 65% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 55% | 40% | Zero-byte lexical CID + JFR ThunkForce/SpaceLeak 199/199 green | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 45% | PureThBcoV2Eval + ImpurityGate 1047/1047 green, 7-target parity | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 80% | 50% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 50% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 86% | 86% | 228 -> 43 dirs (85.6% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 88% | 70% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 92% | 78% | 5,729/6,069 stock (94.4%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 90% | 58% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 45% | 28% | Wave 4 exitcode-stdio-1.0 differential runner landed | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 35% | 20% | CLI differential harness + alex/happy/hscolour slices landed | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |

Work-breakdown audit: 9 IN_FLIGHT, 18 READY_PARALLEL, 14 DEP_GATED across 11 incomplete tracks.

## Recent master Landings

- `a16f051aa` 2026-11-26 18:32 [PIXEL] chore(pixel-matrix): ingest full 10,796-test jvm-temurin opt (-O1) facet
- `e2b681da5` 2026-11-26 18:30 [CONSOLIDATION] chore(flag-sprawl): refresh registry after Batch-6 Big-Ticket commits
- `f0ed3b07f` 2026-11-26 18:28 [CAS/IR] test(pkg-cas,core-sem-cas): wire .pkg-cas projection and H_sem hook verification
- `d85a05457` 2026-11-26 18:12 [GEN] w42-3b: outline forceDirect body arms + saveAndUnmount overflow under C2 budget
- `8a00c36a7` 2026-11-26 17:52 [RTS] WO-CCS-PROF-SLICE1: cost-centre stacks, -xc traces, and .prof reports
- `d57a93f4f` 2026-11-26 18:05 [GEN] test(pureth): compile and verify PureTH phase hook on upstream TH/QQ patterns (6-1B)
- `e04200dbe` 2026-11-26 17:57 [GEN] feat(pureth): wire PureTH into DriverPhaseHooks and fphSplicePureTh (WO-PURETH-DRIVER-HOOK)
- `35e5b0993` 2026-11-26 17:43 [STACKAGE] feat(eco): flagship admission closures for simplex-chat and cardano-node
- `381bf0b64` 2026-11-26 17:33 [PERF] chore(perf): ingest Wave 41 Round-2 A/B results (iso-w41-01 & iso-w41-05)
- `6a2ff9c5c` 2026-11-26 17:26 [CONSOLIDATION] chore(flag-sprawl): refresh registry after Batch-5 domain folds and W42
- `539297c22` 2026-11-26 16:45 [GEN] WO-STDERR-FRONTEND-DIAGNOSTICS: ghc-identical CLI diagnostics in frontend and drivers
- `2d4fbf24b` 2026-11-26 16:29 [CONSOLIDATION] WO-Q5-DOMAIN-FINAL: bank 2A Q5 domain fold (native-hs domain layout + triad)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: idle - reachable, queue idle
