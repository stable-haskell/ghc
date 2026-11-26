# GHC-JVM Project Dashboard

HEAD `d7819e88a` - master - Generated 2026-11-26 07:36 UTC.

Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/6,069 stock-passing (94.4%) on normal (-O0)
- Island consolidation: 228 -> 53 dirs (81.0% retired)
- TODO: 138 / 162 (85.2% [x]); flags: 120 permanent, 263 slated for retirement
- Fleet: 79 commits / 24h; 22 worktrees tracked

## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 65% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green | Wire CoreSemHasher/MstgSccHasher into the default intra-unit ghc driver path and cut 207 boot-archive modules over to DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 55% | 40% | Zero-byte lexical CID + JFR ThunkForce/SpaceLeak 199/199 green | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | PROD CUTOVER | 100% | 45% | PureThBcoV2Eval + ImpurityGate 1047/1047 green, 7-target parity | Splice PureTH hook directly into the jvm-unknown-java25-ghc driver and burn down the ~334 BLOCKED TH/QuasiQuote testsuite cells. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 80% | 50% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 50% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack | Prove GreenCst edit-script commutation over all 207 boot modules and clear JCStress litmus on the DAP runtime gate. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 81% | 81% | 228 -> 53 dirs (81.0% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 88% | 70% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 92% | 78% | 5,729/6,069 stock (94.4%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 90% | 58% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 45% | 28% | Wave 4 exitcode-stdio-1.0 differential runner landed | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 35% | 20% | CLI differential harness + alex/happy/hscolour slices landed | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |

Work-breakdown audit: 9 IN_FLIGHT, 18 READY_PARALLEL, 14 DEP_GATED across 11 incomplete tracks.

## Recent master Landings

- `d7819e88a` 2026-11-26 16:18 [PERF] test(canon-mb5): tier2 + NoFib-kernel live canonical triad (WO-CANON-MB-PHASE5)
- `55e224864` 2026-11-26 15:50 [PIXEL] Pixel warm batch worker: resident compile JVM + matrix wiring
- `9d8444e79` 2026-11-26 15:38 [GEN] feat(driver): add modular FrontendPhaseHooks and DriverPhaseHooks seams (WO-DRIVER-PHASE-HOOKS)
- `87aa4db50` 2026-11-26 15:29 [CONSOLIDATION] chore(flag-sprawl): sync registry metrics after Batch-3 commits
- `ea581375b` 2026-11-26 15:15 [PIXEL] fix(testsuite-matrix): link only the primary source and canonicalize runner spellings
- `bc5a83ff9` 2026-11-26 15:00 [PERF] chore(flag-sprawl): retire committed-on Wave 21/22B/28F/33B/33C/34F/34M kill switches
- `c677788bd` 2026-11-26 15:00 [PIXEL] test(canon-mb4): full-tier1-matrix live canonical triad (WO-CANON-MB-PHASE4)
- `bd548f820` 2026-11-26 14:59 [PERF] feat(canon-mb4/stackage-w4): constructor-priority lowering, prune-externals fix, wave4 triage triad
- `4e7b0429c` 2026-11-26 14:55 [RTS] rts(w42): Pap saturation fast path (devirtualized counts + outlined bulk install)
- `9c363a508` 2026-11-26 14:52 [GEN] feat(dashboard): add aarch64-darwin-1.lan and aarch64-darwin-5.lan to remote fleet
- `e0afbfc4e` 2026-11-26 14:38 [GEN] chore(dashboard): refresh live fleet, Batch-3 slots, and remote progress
- `53e8f2832` 2026-11-26 14:32 [CONSOLIDATION] chore(flag-sprawl): refresh metric refs after Batch-2 cherry-picks

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-temurin-optasm: 8,611/10,796 (79.8%)
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: idle - reachable, queue idle
