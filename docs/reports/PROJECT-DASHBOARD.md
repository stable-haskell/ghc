# GHC-JVM Project Dashboard

HEAD `c0cfb0fee` - master - Generated 2026-11-29 12:09 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 9/9 apps PASS (flagship 10/10 probes pass; stackage 408 cells PENDING)
- TODO: 147 / 184 (79.9% [x]); flags: 126 permanent, 258 slated for retirement
- Fleet: 207 commits / 24h; 26 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 207 commits; 7d: 1130; 14d: 1386; 28d: 1973; 56d: 5472; Since 2026-08-20: 8,005 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 98% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 96% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Close remaining mb-dotnet (.NET 10 full 35/35 + NoFib-114 live parity; collatz $wgo$fiber CLR StackOverflow next) |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | ACTIVE | 95% | 75% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built (95% engine); live signed/notarized multi-OS artifact publication (Apple notarization, live APT/DNF hosting, Windows .msi verification, live ghcup release cut) remains open for alpha.1. |
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | ACTIVE | 90% | 65% | Initial standalone liblink + TimerManager + declarative toolchain plan + triads (34 tests OK) landed on master; remaining: wire directly into live stable-ghc-ng-9.14 hadrian/CI build. | Upstreamable slices landed in repo + patches; awaiting live stable-ghc-ng-9.14 CI/hadrian cutover verification. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | ACTIVE | 85% | 10% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | Kernel probes are complete (flagship-probes); full upstream executable builds + upstream test-suites across canonical variants remain open per app. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes restored (d13b6a56c) + 384 flag-sprawl registry verified via audit --check. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | DONE | 100% | 100% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Complete: perf-tier5 and perf-w41-promo landed and verified (18300eef6, 3c62da1cf). |
| Flagship Kernel Probes & FFM Boundary Admission Harness (10/10 Probes) | DONE | 100% | 100% | 10/10 kernel probes byte-identical + FFM boundary contract pins + flagship-dashboard telemetry matrix (54/72 probed, 18/18 triad green). | Complete (kernel probes & harness done; full upstream app builds tracked individually under flagship-apps). |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |
| Native Codegen & Image Writer Hardening (AArch64 PAC/BTI, s390x VX/TLS, PowerPC64 ELFv2, DWARFv5) | DONE | 100% | 100% | AArch64 S6-8 (PAC/BTI, SVE, chained-fixup GOT) + s390x S8-10 (VX SIMD, FMA, stack-clash, dynamic CFA) + PowerPC64 S11 (ELFv2 PLT/IFUNC/TLS) + image-writer DWARFv5/Universal Mach-O |  |
| .pkg-cas v2 — Distributed CAS, Merkle Sync, SLSA Provenance & Trained Compression | DONE | 100% | 100% | .pkg-cas Slices 14-17 (Merkle proofs, signed tombstone GC, self-healing mirror, SLSA/in-toto provenance, trained-dict compression) + DeclSCC 1,000-module .hie cache |  |

Work-breakdown audit: 5 IN_FLIGHT, 10 READY_PARALLEL, 1 DEP_GATED across 7 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 0, M 8, H 1, X 7; ~1010 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 1 slices [M 30m]
- stackage-conformance: P2 - 1 slices [X 90m]
- flagship-apps: P1 - 9 slices [M 45m, M 45m, M 35m, X 60m, X 90m, X 90m, X 60m, X 120m, X 120m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- toolchain-liblink-alpha1: P1 - 1 slices [H 60m]

## Open & Distant TODOs (UNSTARTED)

32 unchecked items in TODO.md, tracked as UNSTARTED.

- JVM backend performance experiments & ADR amendments:
  - [UNSTARTED] Wave 32 (Fault-Reverting `OptimisticEval` — Runtime Force-Rate Speculative Thunk Elision) (`OptimisticEval.java`, `Thunk.java`...
  - [UNSTARTED] Wave 33 (Graal Partial Escape Analysis, Project Valhalla `value class` Flattened `Con`/`Pap` `ValhallaValueCarriers.java`, & Leyden Tier-4...
  - [UNSTARTED] Wave 41 (Creative General Lazy-Haskell Breakthroughs — Breaking the Thunk, `Fiber`-Escape, & Megamorphic `eval` Walls Without Overfitting —...
  - [UNSTARTED] Extended Real-World Haskell Benchmark Suite (`benchmarks/suite/tier5/` — Layers 1 & 2, measurement gated strictly until `< 2.0×` across the...
- Multi-Target Managed Backend Track: `MSTG 3.0` (*Managed STG*) & CLR Target (`clr-unknown-net10-ghc`):
  - [UNSTARTED] Phase 3 (`[SuppressGCTransition]` Native C FFI, `clr-unknown-net10-ghc` Driver, Cabal `clr-sources`, Warm Daemon, & Perf Dashboard...
  - [UNSTARTED] Phase 4 (NoFib-114, Upstream GHC Testsuite, Self-Hosted `ghc.dll`, & `.NET NativeAOT` `clr-unknown-net10-aot-ghc`)
- Upstream / Stable-GHC Native Backend Track: ARMv7-A & z/Linux `s390x` Native Code Generators (`-fasm`):
  - [UNSTARTED] z/Linux `s390x` Native Code Generator (`-fasm` `GHC.CmmToAsm.S390X.` & `MSTG 3.0 -> s390x` Direct Big-Endian `ELF64` `EM_S390`) (low...
- Pre-Release Cleanup & Hardening:
  - [UNSTARTED] Massive Stackage 9.14 Snapshot Build & Differential Package Test-Suite Conformance Campaign (`native-hs/stackage-conformance/`...
  - [UNSTARTED] End-to-End Demo Highlights & Flagship Application Suite (`ghcup`, `cabal-install`, `pandoc`, `simplex-chat`, `cardano-node`, `alex`...
- Ambitious Goals:
  - [UNSTARTED] Dependent Haskell (` (strictly isolated add-on branch `feat/dependent-haskell-slice1` — NEVER merge into `master`)
- Upstream Rebase & Low-Friction Maintainability:
  - [UNSTARTED] Additive-First GHC Customisations & Low-Friction Upstream Rebase Discipline
- High-Fidelity Packaging & Multi-Platform Distribution:
  - [UNSTARTED] Production-Grade Multi-Platform Distribution & Package Repositories
- Upstream Issues to File:
  - [UNSTARTED] File `upstream/issues/1.md` on `gitlab.haskell.org/ghc/nofib` (`shootout/fannkuch-redux` 1-byte OOB read)
- Post-Alpha.1 Hardening & Redeye Codebase Audit:
  - [UNSTARTED] Port `~/Projects/input-output-hk/redeye` audit skills/logic/analysis after `alpha.1` release for stratified bug, defect & simplification...
- Stable-Haskell & Toolchain Ergonomics (`stable-haskell/ghc`):
  - [UNSTARTED] Delete Hadrian (`cabal-install`-Only Build & Zero-Hadrian Testsuite)
  - [UNSTARTED] MicroHs-Bootstrappable Stage 1 (Zero `BOOT_GHC`) & Slim Stage 1 (`stable-haskell/ghc#207`, `#205`, `#208`, `#59`)
  - [UNSTARTED] ARMv6 (32-bit ARM) NCG & Cross-Compiler Testsuite Runner (`stable-haskell/ghc#198`, `#53`, `#203`)
  - [UNSTARTED] Relocatable `${dbroot}`, Unit Stores, ABI-Qualified Profiling Target, Reinstallable Boot Libraries & Explicit `base`...
  - [UNSTARTED] Abolish `system-cxx-std-lib` & Replace `ghc-toolchain` / Platform-Toolchain Probing (`stable-haskell/ghc#10`, `#20`, `#18`, `#13`)
  - [UNSTARTED] Standalone `liblink` RTS Linker Extraction & `TimerManager` Strict Queue Fix (`stable-haskell/ghc` `PR #202`, `PR #201`)
  - [UNSTARTED] Compiler `[UX]` & Diagnostics (`stable-haskell/ghc#26`, `#21`, `#19`, `#50`)
  - [UNSTARTED] Platform Abstraction Layer, Clean RTS/Tool Boundaries, End-User OS Matrix CI & Inverse-Fragile Tracking (`stable-haskell/ghc#17`, `#16`...
  - [UNSTARTED] 100% Bit-for-Bit Reproducible Builds Across `-jN` Threads (Eliminate `UniqSupply`-Split Non-Determinism)
- Wave 2 Extensions & Follow-On Features (Idle-Slot Filler — After Wave 1):
  - [UNSTARTED] `.pkg-cas` v2 — Distributed CAS, Merkle Sync, SLSA/in-toto Provenance & Trained-Dict Compression
  - [UNSTARTED] Native Codegen & Binary Image Writer Hardening (`AArch64` PAC/BTI, `s390x` VX/TLS, `PowerPC64` ELFv2 IFUNC, `DWARFv5`)
  - [UNSTARTED] `ghcd` v2 IDE/Debugger & `PureTH + NativeHsCpp` v2 Follow-On Polish
  - [UNSTARTED] Closed-Loop `P2`/`P3` Perf & Testsuite Remediation Queue (`remediation-backlog.json`)
  - [UNSTARTED] North Star 7-Axis Spider / Radar Scorecard on `project-dashboard.html` (`stable-ghc-ng-9.14` vs `stock` + Upstream HLS)
  - [UNSTARTED] Provable, Reproducible Evidence Pack for Every Claim in the GHC-NG Technical Manual (`docs/reports/ghc-ng-architecture.html`)
  - [UNSTARTED] Nix + `.pkg-cas` Early-Cutoff Integration & Cost-Aware Remote CAS Cache
- Distant Goals (Long-Horizon Research & Next-Gen Foundations):
  - [UNSTARTED] Linear Haskell, Linear RTS & Linear `base` (Full Linearity-Aware Compiler, Runtime & Standard Library)
  - [UNSTARTED] Cosmopolitan Libc / Actually Portable Executable (APE) Target (`cosmocc` / Fat `x86_64`+`aarch64` Single-Binary Haskell)


## Recent master Landings

- `c0cfb0fee` 2026-11-29 20:58 [PERF] project-dashboard: classify Distant Goals & Wave 2 as UNSTARTED, add Milestone column (alpha.1 / post-alpha.1 / upstream), tag Delete Hadrian as alpha.1
- `1fd4991d5` 2026-11-29 20:52 [PIXEL] testsuite-pixel: SIP-safe MAKE/SHELL, scoped argv guard, read-only store staging
- `89529d8ec` 2026-11-29 20:54 [GEN] cockpit-live: Lane 76 server-owned remote build queue (scripts/remote_queue.py) + live Remote Build Queue panel & flicker-free SSE DOM patching
- `6a3d5e466` 2026-11-29 20:30 [PERF] nofib: fix non-linker W43 failures toward 118/118 (revcomp stdin, maillist CPU, dep staging)
- `2a65a9ee6` 2026-11-29 20:38 [GEN] docs(rca): stock-stable-ghc +589 verbatim RCA against real dist binary
- `e4525e805` 2026-11-29 20:32 [GEN] Batch 81 Slot 11 (toolchain-liblink-alpha1 P1): unified check-alpha1-toolchain CI gate
- `63f16f851` 2026-11-29 20:22 [STACKAGE] dashboards: refresh Project Cockpit with live remote status, KPI sparklines, and Ecosystem Readiness
- `5ad7e73a4` 2026-11-29 20:20 [PIXEL] testsuite-pixel: Lane 75 unify legacy stock-ghc-oracle into canonical stock row in Conformance Matrix
- `595ab1974` 2026-11-29 20:19 [PIXEL] project-dashboard: Lane 74 add KPI sparklines (Testsuite, Flag Sprawl, Roadmap Closure, Ecosystem Readiness) and replace Island Consolidation KPI with Ecosystem Readiness
- `7dd736cff` 2026-11-29 20:20 [GEN] cockpit-live: wire probe_remotes() to render_project_dashboard.py --probe-remotes so live server auto-updates active/idle Mac status
- `7a2d661e9` 2026-11-29 19:53 [GEN] Lane 73: coalesced event-driven coordinator wakeup (wake_coordinator.py) + dual-queue playbook update
- `bdc15d28f` 2026-11-29 19:56 [STACKAGE] docs(calibration): record Batch 80 P0/P1 harvested slices (slot3, slot6, slot7)
- `f7029cfde` 2026-11-29 19:52 [GEN] project-dashboard: sort Open & Distant TODOs by IN PROGRESS > BLOCKED > ISOLATED/PARKED > UNSTARTED
- `71c2e0a28` 2026-11-29 19:42 [GEN] project-dashboard: fix zoomed Gantt bar borders (vector-effect: non-scaling-stroke), move corner stars on hover expand, zoom-scale expand width & clipPath rx
- `7ab094dc8` 2026-11-29 18:48 [MULTIBACKEND] Batch 80 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B 35 next-cluster triad
- `ee0268c3e` 2026-11-29 19:02 [GEN] mstg: strict-fusion closure capture-list gates + in-tree libdir preflight
- `4adb38ea5` 2026-11-29 18:56 [PERF] compiler/dispatch: restore RUN_SHARD_BLOCKS 250 to fix W39->W40 integer-divmod 7x + NoFib +55% regression
- `6c627252d` 2026-11-29 18:07 [GEN] flagship-real-builds: finish Nix/iohk-nix WIP + INV-FFI-004 triad
- `795a35d1e` 2026-11-29 18:21 [GEN] opt: add closure-env-slim pass pruning dead Closure.free entries + triad
- `10b437b56` 2026-11-29 17:56 [PERF] nofib-link: close reference docs transitively and ensure testsuite closure
- `a33c5443d` 2026-11-29 17:48 [PIXEL] testsuite-pixel: ingest stock --way O2 (15 runs) and calibrate Batch 79 slices
- `26bb3a928` 2026-11-29 17:47 [PIXEL] docs(rca): forensic RCA of stock (134 FAIL) & stock-stable-ghc (723 FAIL) validation testsuite failures (zero Hadrian)
- `ed7855449` 2026-11-29 17:43 [GEN] project-dashboard: give 1-3 bar crown stars 0/45/90deg air (r=13) and counter-scale rect rx on X-zoom so rounded corners stay circular
- `b2c895799` 2026-11-29 17:25 [MULTIBACKEND] wasmgc: lifted-representation push (generic closure sort + constructor completion + void dummy word + 64-bit rows) + triad
- `1c77133c3` 2026-11-29 17:13 [MULTIBACKEND] Batch 77 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B 35 push triad
- `2a0cb01ee` 2026-11-29 17:09 [PERF] fix(bench): equalize cold page-cache priming, GM-consistent cold ms, rescale Tier 2
- `8c0d8b721` 2026-11-29 16:56 [PIXEL] testsuite-pixel: ingest temurin-jar opt, graal-jar opt, and graal-jar O2 (14 runs)
- `81fd75d79` 2026-11-29 16:51 [GEN] project-dashboard: move gantt-bar-crown CSS var() into inner style so 1-3 corner stars render + add Delete Hadrian to TODO.md
- `f559fb605` 2026-11-29 16:28 [PIXEL] testsuite-pixel: clean opt/O2 upstream runtests ingestion via --source-way
- `146ce4975` 2026-11-29 16:27 [GEN] project-dashboard: Lane 71 fix Gantt div balance, move x-axis back to top, add 00:00 midnight dashed markers, and move 1-3 golden sparkly star crowns onto completed bar corners
- `321cbd244` 2026-11-29 16:06 [STACKAGE] docs(calibration): record Batch 76/78 harvested slices (slot1C, slot5, slot7)
- `9bb13052e` 2026-11-29 13:59 [MULTIBACKEND] llvm-phase-b: lower addWordC\#/subWordC\#/timesWord2\# with exact unsigned semantics
- `2bec56369` 2026-11-29 14:35 [PIXEL] Batch 76 Slot 5 (testsuite-pixel): WasmGC WASI paired-CLI legs over really-compiled kernels
- `42743578b` 2026-11-29 15:54 [CAS/IR] dashboard-chrome: show clean LIVE badge without inline commit hash (move HEAD hash to hover tooltip)
- `cc385e87f` 2026-11-29 15:43 [GEN] project-dashboard: Lane 70 Gantt fixed-width labels, adaptive tilted x-ticks, sparkly quarter-circle corner stars + remove duplicate P<N> on DAG cards
- `30e60e6e5` 2026-11-29 14:38 [GEN] cockpit-live: Lane 69 local SSE live cockpit server (make cockpit-live) + Gantt git-log trailing-gap auto-fill

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (100/100)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (100/100)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100)"]
    qual-consolidation["Island + Flag Consolidation (100/100)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (100/100)"]
    testsuite-pixel["Pixel Matrix (10,796) (99/99 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (99/96 · P1)"]
    stackage-conformance["Stackage 9.14 Campaign (99/98 · P2)"]
    flagship-probes["Flagship Probes (10/10) (100/100)"]
    flagship-apps["Flagship Apps (Upstream) (85/10 · P1)"]
    release-distribution["Release & Distribution (95/75 · P2)"]
    dependent-haskell["Dependent Haskell (Iso) (90/90 · P2)"]
    done-core-jvm-rts["Core JVM RTS (DONE) (100/100)"]
    done-resumable-irs["Resumable IRs (DONE) (100/100)"]
    done-llvm-bitcode-got["LLVM Bitcode + GOT (DONE) (100/100)"]
    done-direct-native-images["Direct Native Images (DONE) (100/100)"]
    done-artifact-abi["ArtifactABI Reuse (DONE) (100/100)"]
    done-host-vm-ffi["Host-VM FFI (DONE) (100/100)"]
    done-perf-provenance-auditor["Perf Auditor (DONE) (100/100)"]
    done-transcript-archiver["Transcript Archiver (DONE) (100/100)"]
    ncg-image-writer-depth["NCG & Image Writer Depth (100/100)"]
    closed-loop-remediation["Closed-Loop Remediations (70/60 · P2)"]
    pkgcas-v2-distributed[".pkg-cas v2 (SLSA/Merkle) (100/100)"]
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (90/65 · P1)"]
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
    testsuite-pixel --> flagship-probes
    mstg-multibackend --> flagship-probes
    flagship-probes --> flagship-apps
    stackage-conformance --> release-distribution
    flagship-apps --> release-distribution
    qual-consolidation --> release-distribution
    done-direct-native-images --> ncg-image-writer-depth
    cas-declscc --> ncg-image-writer-depth
    done-core-jvm-rts --> closed-loop-remediation
    done-perf-provenance-auditor --> closed-loop-remediation
    zero-io-pkg-cas --> pkgcas-v2-distributed
    cas-declscc --> pkgcas-v2-distributed
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class closed-loop-remediation mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 3.4h (done ~2026-11-29 15:30 UTC); total work: 9.3h; effective parallelism: 2.8x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.70x median actual/est over 217 samples (MAE 21.2m); calibrated ETA ~2.3h.

- toolchain-liblink-alpha1/alpha1-stable-ghc-ng-cutover: +0h00m -> +0h37m on BuildLock-1 [P1 H 37m (raw 60m · H 0.62x)]
- mstg-multibackend/mb-dotnet: -1h00m -> +0h05m on Local-1 [P1 M 20m (raw 30m · M 0.67x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h20m on Local-2 [P1 M 20m (raw 30m · M 0.67x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h27m on Local-3 [P2 M 27m (raw 40m · M 0.67x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h23m on Local-4 [P2 M 23m (raw 35m · M 0.67x)]
- flagship-apps/flagship:alex: +0h00m -> +0h30m on Local-5 [P1 M 30m (raw 45m · M 0.67x)]
- flagship-apps/flagship:happy: +0h00m -> +0h30m on Local-6 [P1 M 30m (raw 45m · M 0.67x)]
- stackage-conformance/stackage-w6-full-diff: +0h00m -> +0h44m on Remote-1 [P2 X 44m (raw 90m · X 0.49x)]
- flagship-apps/flagship:cardano-node: +0h00m -> +0h59m on Remote-2 [P1 X 59m (raw 120m · X 0.49x)] [critical]
- flagship-apps/flagship:hscolour: +0h20m -> +0h43m on Local-1 [P1 M 23m (raw 35m · M 0.67x)]
- flagship-apps/flagship:simplex-chat: +0h44m -> +1h43m on Remote-1 [P1 X 59m (raw 120m · X 0.49x)] [critical]
- flagship-apps/flagship:cabal-install: +0h59m -> +1h43m on Remote-2 [P1 X 44m (raw 90m · X 0.49x)]
- flagship-apps/flagship:pandoc: +1h43m -> +2h27m on Remote-1 [P1 X 44m (raw 90m · X 0.49x)]
- flagship-apps/flagship:ShellCheck: +1h43m -> +2h12m on Remote-2 [P1 X 29m (raw 60m · X 0.49x)]
- flagship-apps/flagship:ghcup: +2h12m -> +2h41m on Remote-2 [P1 X 29m (raw 60m · X 0.49x)]
- release-distribution/dist-live-signed-release-cut: +2h41m -> +3h21m on Local-1 [P2 M 40m (raw 60m · M 0.67x)] [critical]

## Recent master Landings

- `c0cfb0fee` 2026-11-29 20:58 [PERF] project-dashboard: classify Distant Goals & Wave 2 as UNSTARTED, add Milestone column (alpha.1 / post-alpha.1 / upstream), tag Delete Hadrian as alpha.1
- `1fd4991d5` 2026-11-29 20:52 [PIXEL] testsuite-pixel: SIP-safe MAKE/SHELL, scoped argv guard, read-only store staging
- `89529d8ec` 2026-11-29 20:54 [GEN] cockpit-live: Lane 76 server-owned remote build queue (scripts/remote_queue.py) + live Remote Build Queue panel & flicker-free SSE DOM patching
- `6a3d5e466` 2026-11-29 20:30 [PERF] nofib: fix non-linker W43 failures toward 118/118 (revcomp stdin, maillist CPU, dep staging)
- `2a65a9ee6` 2026-11-29 20:38 [GEN] docs(rca): stock-stable-ghc +589 verbatim RCA against real dist binary
- `e4525e805` 2026-11-29 20:32 [GEN] Batch 81 Slot 11 (toolchain-liblink-alpha1 P1): unified check-alpha1-toolchain CI gate
- `63f16f851` 2026-11-29 20:22 [STACKAGE] dashboards: refresh Project Cockpit with live remote status, KPI sparklines, and Ecosystem Readiness
- `5ad7e73a4` 2026-11-29 20:20 [PIXEL] testsuite-pixel: Lane 75 unify legacy stock-ghc-oracle into canonical stock row in Conformance Matrix
- `595ab1974` 2026-11-29 20:19 [PIXEL] project-dashboard: Lane 74 add KPI sparklines (Testsuite, Flag Sprawl, Roadmap Closure, Ecosystem Readiness) and replace Island Consolidation KPI with Ecosystem Readiness
- `7dd736cff` 2026-11-29 20:20 [GEN] cockpit-live: wire probe_remotes() to render_project_dashboard.py --probe-remotes so live server auto-updates active/idle Mac status
- `7a2d661e9` 2026-11-29 19:53 [GEN] Lane 73: coalesced event-driven coordinator wakeup (wake_coordinator.py) + dual-queue playbook update
- `bdc15d28f` 2026-11-29 19:56 [STACKAGE] docs(calibration): record Batch 80 P0/P1 harvested slices (slot3, slot6, slot7)
- `f7029cfde` 2026-11-29 19:52 [GEN] project-dashboard: sort Open & Distant TODOs by IN PROGRESS > BLOCKED > ISOLATED/PARKED > UNSTARTED
- `71c2e0a28` 2026-11-29 19:42 [GEN] project-dashboard: fix zoomed Gantt bar borders (vector-effect: non-scaling-stroke), move corner stars on hover expand, zoom-scale expand width & clipPath rx
- `7ab094dc8` 2026-11-29 18:48 [MULTIBACKEND] Batch 80 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B 35 next-cluster triad
- `ee0268c3e` 2026-11-29 19:02 [GEN] mstg: strict-fusion closure capture-list gates + in-tree libdir preflight
- `4adb38ea5` 2026-11-29 18:56 [PERF] compiler/dispatch: restore RUN_SHARD_BLOCKS 250 to fix W39->W40 integer-divmod 7x + NoFib +55% regression
- `6c627252d` 2026-11-29 18:07 [GEN] flagship-real-builds: finish Nix/iohk-nix WIP + INV-FFI-004 triad
- `795a35d1e` 2026-11-29 18:21 [GEN] opt: add closure-env-slim pass pruning dead Closure.free entries + triad
- `10b437b56` 2026-11-29 17:56 [PERF] nofib-link: close reference docs transitively and ensure testsuite closure
- `a33c5443d` 2026-11-29 17:48 [PIXEL] testsuite-pixel: ingest stock --way O2 (15 runs) and calibrate Batch 79 slices
- `26bb3a928` 2026-11-29 17:47 [PIXEL] docs(rca): forensic RCA of stock (134 FAIL) & stock-stable-ghc (723 FAIL) validation testsuite failures (zero Hadrian)
- `ed7855449` 2026-11-29 17:43 [GEN] project-dashboard: give 1-3 bar crown stars 0/45/90deg air (r=13) and counter-scale rect rx on X-zoom so rounded corners stay circular
- `b2c895799` 2026-11-29 17:25 [MULTIBACKEND] wasmgc: lifted-representation push (generic closure sort + constructor completion + void dummy word + 64-bit rows) + triad
- `1c77133c3` 2026-11-29 17:13 [MULTIBACKEND] Batch 77 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B 35 push triad
- `2a0cb01ee` 2026-11-29 17:09 [PERF] fix(bench): equalize cold page-cache priming, GM-consistent cold ms, rescale Tier 2
- `8c0d8b721` 2026-11-29 16:56 [PIXEL] testsuite-pixel: ingest temurin-jar opt, graal-jar opt, and graal-jar O2 (14 runs)
- `81fd75d79` 2026-11-29 16:51 [GEN] project-dashboard: move gantt-bar-crown CSS var() into inner style so 1-3 corner stars render + add Delete Hadrian to TODO.md
- `f559fb605` 2026-11-29 16:28 [PIXEL] testsuite-pixel: clean opt/O2 upstream runtests ingestion via --source-way
- `146ce4975` 2026-11-29 16:27 [GEN] project-dashboard: Lane 71 fix Gantt div balance, move x-axis back to top, add 00:00 midnight dashed markers, and move 1-3 golden sparkly star crowns onto completed bar corners
- `321cbd244` 2026-11-29 16:06 [STACKAGE] docs(calibration): record Batch 76/78 harvested slices (slot1C, slot5, slot7)
- `9bb13052e` 2026-11-29 13:59 [MULTIBACKEND] llvm-phase-b: lower addWordC\#/subWordC\#/timesWord2\# with exact unsigned semantics
- `2bec56369` 2026-11-29 14:35 [PIXEL] Batch 76 Slot 5 (testsuite-pixel): WasmGC WASI paired-CLI legs over really-compiled kernels
- `42743578b` 2026-11-29 15:54 [CAS/IR] dashboard-chrome: show clean LIVE badge without inline commit hash (move HEAD hash to hover tooltip)
- `cc385e87f` 2026-11-29 15:43 [GEN] project-dashboard: Lane 70 Gantt fixed-width labels, adaptive tilted x-ticks, sparkly quarter-circle corner stars + remove duplicate P<N> on DAG cards
- `30e60e6e5` 2026-11-29 14:38 [GEN] cockpit-live: Lane 69 local SSE live cockpit server (make cockpit-live) + Gantt git-log trailing-gap auto-fill

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: active - -B -u /private/tmp/ghc-src-914-rw/testsuite/driver/runtests.py --config-file /private/tmp/ghc-src-914-rw/testsuite/confi
- aarch64-darwin-5.lan: idle - reachable, queue idle

## Remote Build Queue

Running 0, queued 0, done 0, failed 0, cancelled 0.

