# GHC-JVM Project Dashboard

HEAD `b96bce981` - master - Generated 2026-12-02 07:23 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.48x vs ghc -O2 (13/37 < 1.0x, 24/37 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 190 (77.4% [x]); flags: 122 permanent, 264 slated for retirement
- Fleet: 82 commits / 24h; 30 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 82 commits; 7d: 1184; 14d: 1634; 28d: 2252; 56d: 5786; Since 2026-08-20: 8,328 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 78% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | INV-TEST-004/005 real .hs -> MSTG -> Target qualification across CoreCLR .NET 10 (P0 slot8), LLVM Phase B (slot6), WasmGC (slot10), and s390x (slot9) |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | ACTIVE | 95% | 75% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built (95% engine); live signed/notarized multi-OS artifact publication (Apple notarization, live APT/DNF hosting, Windows .msi verification, live ghcup release cut) remains open for alpha.1. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 60% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 25% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | ACTIVE | 85% | 10% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | Kernel probes are complete (flagship-probes); full upstream executable builds + upstream test-suites across canonical variants remain open per app. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | DONE | 100% | 100% | Both patches git apply --check clean with zero offset against live stable-ghc-9.14@7eb9fecf6; patched tree shows no system-cxx-std-lib/try_libs/INVOKE_GHC_TOOLCHAIN probing; standalone TU compiles -Werror with libc-only undefs and 3-symbol ABI; dlopen smoke + refusal legs green; 32/32 triad tests OK (2 honest ghc-absent skips). | Complete: cutover verified inside live stable-ghc-9.14 tree; full Hadrian/Cabal build remains future remote-builder work, not a cutover gate. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes restored (d13b6a56c) + 384 flag-sprawl registry verified via audit --check. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | DONE | 100% | 100% | 1.48x warm 37/37 Temurin (13/37 <1.0x, 24/37 <2.0x) - NoFib 24.04x | Complete: perf-tier5 and perf-w41-promo landed and verified (18300eef6, 3c62da1cf). |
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

Work-breakdown audit: 9 IN_FLIGHT, 9 READY_PARALLEL, 4 DEP_GATED across 6 incomplete tracks.

Capacity and priority: P0 unblockers: 4 slices (4 IN_FLIGHT, 0 READY_PARALLEL); class L 0, M 11, H 0, X 11; ~3555 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 2 slices [X 90m, M 180m]
- mstg-multibackend: P0 - 4 slices [M 120m, M 120m, M 120m, M 90m]
- stackage-conformance: P2 - 4 slices [X 90m, X 180m, X 240m, X 360m]
- flagship-apps: P1 - 9 slices [M 90m, M 90m, M 90m, X 120m, X 240m, X 240m, X 180m, X 300m, X 480m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]

## Open & Distant TODOs (UNSTARTED)

38 unchecked items in TODO.md, tracked as UNSTARTED.

- JVM backend performance experiments & ADR amendments:
  - [UNSTARTED] Wave 32 (Fault-Reverting `OptimisticEval` — Runtime Force-Rate Speculative Thunk Elision) (`OptimisticEval.java`, `Thunk.java`...
  - [UNSTARTED] Wave 33 (Graal Partial Escape Analysis, Project Valhalla `value class` Flattened `Con`/`Pap` `ValhallaValueCarriers.java`, & Leyden Tier-4...
  - [UNSTARTED] Wave 41 (Creative General Lazy-Haskell Breakthroughs — Breaking the Thunk, `Fiber`-Escape, & Megamorphic `eval` Walls Without Overfitting —...
  - [UNSTARTED] Extended Real-World Haskell Benchmark Suite (`benchmarks/suite/tier5/` — Layers 1 & 2, measurement gated strictly until `< 2.0×` across the...
- Multi-Target Managed Backend Track: `MSTG 3.0` (*Managed STG*) & CLR Target (`clr-unknown-net10-ghc`):
  - [UNSTARTED] Phase 3 (`[SuppressGCTransition]` Native C FFI, `clr-unknown-net10-ghc` Driver, Cabal `clr-sources`, Warm Daemon, & Perf Dashboard...
  - [UNSTARTED] Phase 4 (NoFib-114, Upstream GHC Testsuite, Self-Hosted `ghc.dll`, & `.NET NativeAOTclr-unknown-net10-aot-ghc`)
- Upstream / Stable-GHC Native Backend Track: ARMv7-A & z/Linux `s390x` Native Code Generators (`-fasm`):
  - [UNSTARTED] z/Linux `s390x` Native Code Generator (`-fasmGHC.CmmToAsm.S390X.` & `MSTG 3.0 -> s390x` Direct Big-Endian `ELF64EM_S390`) (low priority...
- Pre-Release Cleanup & Hardening:
  - [UNSTARTED] Testsuite Driver Consolidation & Upstream-Native Cleanup (`scripts/run_upstream_runtests.py`, `testsuite/mk/test.mk`)
  - [UNSTARTED] Massive Layered Stackage 9.14 Differential Smoke-Test & Conformance Campaign (`L0 → L1 → L2 → L3`, `scripts/run_stackage_matrix.py`...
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
  - [UNSTARTED] Conservative / Minimal Compiler Memory Use & Strict RSS Budgets (Lean Compiler)
  - [UNSTARTED] MicroHs-Bootstrappable Stage 1 (Zero `BOOT_GHC`) & Slim Stage 1 (`stable-haskell/ghc#207`, `#205`, `#208`, `#59`)
  - [UNSTARTED] ARMv6 (32-bit ARM) NCG & Cross-Compiler Testsuite Runner (`stable-haskell/ghc#198`, `#53`, `#203`)
  - [UNSTARTED] Relocatable `${dbroot}`, Unit Stores, ABI-Qualified Profiling Target, Reinstallable Boot Libraries & Explicit `base`...
  - [UNSTARTED] Abolish `system-cxx-std-lib` & Replace `ghc-toolchain` / Platform-Toolchain Probing (`stable-haskell/ghc#10`, `#20`, `#18`, `#13`)
  - [UNSTARTED] Standalone `liblink` RTS Linker Extraction & `TimerManager` Strict Queue Fix (`stable-haskell/ghcPR #202`, `PR #201`)
  - [UNSTARTED] Evaluate Safe C (Lean-Proven Memory-Safety Macros) for the `.c` Parts of RTS & `liblink`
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
  - [UNSTARTED] Study & Evaluate Simon Marlow's Concurrency Substrate Paper (`conc-substrate.pdf`)
  - [UNSTARTED] Silent-on-Success, High-Context-on-Failure Builds, Tests & Tooling (Zero Success-Spam Logging)
  - [UNSTARTED] Expand Conformance Matrix (`testsuite-pixel-normal.html` Target × Way) to Cross-Target Backends (`CoreCLR .NET 10`, `LLVM BC`, `WasmGC`...


## Recent master Landings

- `b96bce981` 2026-12-02 15:18 [GEN] s390x NCG audit: fix dangling Note cross-references, add xref triad
- `be038f77e` 2026-12-02 14:21 [GEN] Lane aarch64-ncg: normalize Note [Title] cross-references to See Note form
- `3ff9eedf5` 2026-12-02 14:26 [GEN] Host-VM-FFI triad: totality repairs + strict-build/live/negative gate
- `ca5a2af0e` 2026-12-02 14:09 [GEN] test(x86-64-ncg): audit triad for X86_64 codegen backend
- `07dda21a6` 2026-12-02 13:50 [GEN] fix(frontend-tools): explicit Main export list and INV-QUAL-007 triad
- `12c69a8c5` 2026-12-02 14:46 [PERF] fix(rts,bench): fix RealFastOps.plusPairToScratch args and kill bench child process groups
- `1310dd1b1` 2026-12-02 13:52 [PIXEL] reports(pixel): remove 6 duplicate pre-Lane-112 buggy stock rows (keep verbatim 04ebbc3e0)
- `e774ce346` 2026-12-02 13:51 [PIXEL] fix(pixel): auto-resolve ingest --commit from git HEAD, refuse UNKNOWN, backfill 5 legacy rows
- `89a147771` 2026-12-02 13:43 [GEN] test(ghcd): build lane-24 ghcd with -j2 under mandated parallel cap
- `07c99e10e` 2026-12-02 13:34 [RTS] feat(bcov2): co-located sibling imports in ghc-bcov2 driver + triad pins
- `ccd822546` 2026-12-02 13:39 [PERF] Stackage Wave 10 package expansion (86 -> 92)
- `17e15275a` 2026-12-02 13:18 [GEN] test(rv64-ncg): fail-closed comparison lowering and INV-QUAL-007 triad
- `a8e9f24c8` 2026-12-02 13:10 [PERF] Stackage Wave 9 package expansion (80 -> 86)
- `8f176999e` 2026-12-02 12:35 [PERF] declscc boot-wave: lint handoff Note scope across bridge modules
- `999d86c71` 2026-12-02 12:38 [PERF] Stackage Wave 8: add 6 pure/CPP-only packages to overlay
- `a3d25b5c8` 2026-12-02 12:27 [GEN] ops(grooming): log Pass #5 (12:26 JST)
- `557de7afb` 2026-12-02 12:13 [GEN] test(w43): resync stale slice10-15 triad pins to W13 enrollment + slices 18/20
- `62f911b13` 2026-12-02 12:00 [CONSOLIDATION] test(arm32): track reloc/unwind fold members in island-fold pin
- `74acbac4c` 2026-12-02 12:00 [PIXEL] Lane 113: fail-closed foreign-testsuite tree guard for run_upstream_runtests
- `793992bf7` 2026-12-02 11:47 [MULTIBACKEND] test(wasmgc): pin parallel cold-build budget for canonical e2e gate
- `a2304ef20` 2026-12-02 11:44 [PIXEL] reports(pixel): re-ingest stock 9.14.1 6 ways with verbatim runtests.py verdicts (Lane 112)
- `04ebbc3e0` 2026-12-02 11:35 [PIXEL] pixel-matrix: keep upstream runtests.py verdicts verbatim on ingest
- `82f901736` 2026-12-02 11:27 [GEN] test(pureth): extend purity-determinism triad to all twelve PureTh modules
- `628dadb5f` 2026-12-02 11:19 [GEN] build(ncg): parallelize check-ppc64-ncg GHC build (-j4, 600s budget)
- `c7e4e3b86` 2026-12-02 10:34 [GEN] test(flagship): add real-workload differential triad
- `fa788200b` 2026-12-02 10:38 [PERF] Stackage Wave 7: add 6 pure/CPP-only packages to overlay
- `5f940b59b` 2026-12-02 10:23 [GEN] test(w43): resync stale slice{7,8,16,22,23,26,28} triad pins to superseding improvements
- `1f5d559d6` 2026-12-02 09:56 [PERF] Stackage Wave 6: add 6 pure CPP-only packages to overlay
- `328c0ea7e` 2026-12-02 10:06 [RTS] fix(rts-triads): stabilize b66 stale-decline, W13 write enrollment, JMM publication triads
- `411838d9a` 2026-12-02 09:39 [GEN] chore(flag-audit): sync GHC_PKG/GHC_SRC/GHC_JVM_NATIVE_GHC test_refs counts
- `fc9310cf5` 2026-12-02 09:13 [PERF] fix(wave13): isolate OSR/C2 warmup in slim.alloc-nulladdr steady-state pin
- `3e7bfba84` 2026-12-02 09:24 [GEN] test(primops): temurin primop triage triad (Word2Float64, unaligned Addr, Unlifted*)
- `794d7ca30` 2026-12-02 09:17 [GEN] mb-s390x: shape-table fuel contract, hardening scrub, e2e pipeline triad
- `ee3c5c35c` 2026-12-02 09:17 [PERF] Lane 111: NoFib dashboard UX (118 denominator, 4b spider, missing-cell badges) + triad
- `4d371a510` 2026-12-02 09:05 [GEN] ui(gantt): raise default local/remote slots (12/3) and anchor active IN_FLIGHT bars across Now
- `f04394063` 2026-12-02 08:35 [MULTIBACKEND] feat(wasmgc): fail-closed link symbols for linear-memory exports, full-depth writer battery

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
    testsuite-pixel["Pixel Matrix (10,796) (99/60 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (99/78 · P0)"]
    stackage-conformance["Stackage 9.14 Campaign (99/25 · P2)"]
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
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (100/100 · P1)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed toolchain-liblink-alpha1 doneC
    class closed-loop-remediation ghcd-daemon jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 23.0h (done ~2026-12-03 06:24 UTC); total work: 51.0h; effective parallelism: 2.2x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.53x median actual/est over 341 samples (MAE 25.6m); calibrated ETA ~12.3h; P50 (nominal) ETA ~23.0h / P80 (conservative) ETA ~43.2h (80th-pct ratio 1.00x).

- mstg-multibackend/mb-dotnet: -9h53m -> +0h05m on Local-1 [P0 M 62m (raw 120m · M 0.52x)]
- mstg-multibackend/mb-llvm: -9h53m -> +0h05m on Local-10 [P0 M 62m (raw 120m · M 0.52x)]
- mstg-multibackend/mb-wasmgc: -9h53m -> +0h05m on Local-11 [P0 M 62m (raw 120m · M 0.52x)]
- mstg-multibackend/mb-s390x: -10h36m -> +0h05m on Local-12 [P0 M 47m (raw 90m · M 0.52x)]
- testsuite-pixel/pixel-jvm-conformance-triage: -10h23m -> +0h05m on Local-2 [P1 M 94m (raw 180m · M 0.52x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -9h53m -> +0h05m on Local-3 [P2 M 21m (raw 40m · M 0.52x)]
- closed-loop-remediation/rem-p3-pixel-clusters: -9h53m -> +0h05m on Local-4 [P2 M 18m (raw 35m · M 0.52x)]
- flagship-apps/flagship:alex: +0h00m -> +0h47m on Local-5 [P1 M 47m (raw 90m · M 0.52x)]
- flagship-apps/flagship:happy: +0h00m -> +0h47m on Local-6 [P1 M 47m (raw 90m · M 0.52x)]
- flagship-apps/flagship:hscolour: +0h00m -> +0h47m on Local-7 [P1 M 47m (raw 90m · M 0.52x)]
- testsuite-pixel/pixel-stock-100pct: -17h23m -> +0h05m on Remote-1 [P1 X 90m]
- stackage-conformance/stackage-l0-core-71: -9h53m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- flagship-apps/flagship:cardano-node: +0h00m -> +8h00m on Remote-3 [P1 X 480m]
- flagship-apps/flagship:simplex-chat: +1h30m -> +6h30m on Remote-1 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +1h30m -> +5h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:pandoc: +5h30m -> +9h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:ghcup: +6h30m -> +9h30m on Remote-1 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +8h00m -> +10h00m on Remote-3 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +9h30m -> +12h30m on Remote-1 [P2 X 180m] [critical]
- stackage-conformance/stackage-l2-midtier-1000: +12h30m -> +16h30m on Remote-1 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +16h30m -> +22h30m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +22h30m -> +23h01m on Local-1 [P2 M 31m (raw 60m · M 0.52x)] [critical]

## Recent master Landings

- `b96bce981` 2026-12-02 15:18 [GEN] s390x NCG audit: fix dangling Note cross-references, add xref triad
- `be038f77e` 2026-12-02 14:21 [GEN] Lane aarch64-ncg: normalize Note [Title] cross-references to See Note form
- `3ff9eedf5` 2026-12-02 14:26 [GEN] Host-VM-FFI triad: totality repairs + strict-build/live/negative gate
- `ca5a2af0e` 2026-12-02 14:09 [GEN] test(x86-64-ncg): audit triad for X86_64 codegen backend
- `07dda21a6` 2026-12-02 13:50 [GEN] fix(frontend-tools): explicit Main export list and INV-QUAL-007 triad
- `12c69a8c5` 2026-12-02 14:46 [PERF] fix(rts,bench): fix RealFastOps.plusPairToScratch args and kill bench child process groups
- `1310dd1b1` 2026-12-02 13:52 [PIXEL] reports(pixel): remove 6 duplicate pre-Lane-112 buggy stock rows (keep verbatim 04ebbc3e0)
- `e774ce346` 2026-12-02 13:51 [PIXEL] fix(pixel): auto-resolve ingest --commit from git HEAD, refuse UNKNOWN, backfill 5 legacy rows
- `89a147771` 2026-12-02 13:43 [GEN] test(ghcd): build lane-24 ghcd with -j2 under mandated parallel cap
- `07c99e10e` 2026-12-02 13:34 [RTS] feat(bcov2): co-located sibling imports in ghc-bcov2 driver + triad pins
- `ccd822546` 2026-12-02 13:39 [PERF] Stackage Wave 10 package expansion (86 -> 92)
- `17e15275a` 2026-12-02 13:18 [GEN] test(rv64-ncg): fail-closed comparison lowering and INV-QUAL-007 triad
- `a8e9f24c8` 2026-12-02 13:10 [PERF] Stackage Wave 9 package expansion (80 -> 86)
- `8f176999e` 2026-12-02 12:35 [PERF] declscc boot-wave: lint handoff Note scope across bridge modules
- `999d86c71` 2026-12-02 12:38 [PERF] Stackage Wave 8: add 6 pure/CPP-only packages to overlay
- `a3d25b5c8` 2026-12-02 12:27 [GEN] ops(grooming): log Pass #5 (12:26 JST)
- `557de7afb` 2026-12-02 12:13 [GEN] test(w43): resync stale slice10-15 triad pins to W13 enrollment + slices 18/20
- `62f911b13` 2026-12-02 12:00 [CONSOLIDATION] test(arm32): track reloc/unwind fold members in island-fold pin
- `74acbac4c` 2026-12-02 12:00 [PIXEL] Lane 113: fail-closed foreign-testsuite tree guard for run_upstream_runtests
- `793992bf7` 2026-12-02 11:47 [MULTIBACKEND] test(wasmgc): pin parallel cold-build budget for canonical e2e gate
- `a2304ef20` 2026-12-02 11:44 [PIXEL] reports(pixel): re-ingest stock 9.14.1 6 ways with verbatim runtests.py verdicts (Lane 112)
- `04ebbc3e0` 2026-12-02 11:35 [PIXEL] pixel-matrix: keep upstream runtests.py verdicts verbatim on ingest
- `82f901736` 2026-12-02 11:27 [GEN] test(pureth): extend purity-determinism triad to all twelve PureTh modules
- `628dadb5f` 2026-12-02 11:19 [GEN] build(ncg): parallelize check-ppc64-ncg GHC build (-j4, 600s budget)
- `c7e4e3b86` 2026-12-02 10:34 [GEN] test(flagship): add real-workload differential triad
- `fa788200b` 2026-12-02 10:38 [PERF] Stackage Wave 7: add 6 pure/CPP-only packages to overlay
- `5f940b59b` 2026-12-02 10:23 [GEN] test(w43): resync stale slice{7,8,16,22,23,26,28} triad pins to superseding improvements
- `1f5d559d6` 2026-12-02 09:56 [PERF] Stackage Wave 6: add 6 pure CPP-only packages to overlay
- `328c0ea7e` 2026-12-02 10:06 [RTS] fix(rts-triads): stabilize b66 stale-decline, W13 write enrollment, JMM publication triads
- `411838d9a` 2026-12-02 09:39 [GEN] chore(flag-audit): sync GHC_PKG/GHC_SRC/GHC_JVM_NATIVE_GHC test_refs counts
- `fc9310cf5` 2026-12-02 09:13 [PERF] fix(wave13): isolate OSR/C2 warmup in slim.alloc-nulladdr steady-state pin
- `3e7bfba84` 2026-12-02 09:24 [GEN] test(primops): temurin primop triage triad (Word2Float64, unaligned Addr, Unlifted*)
- `794d7ca30` 2026-12-02 09:17 [GEN] mb-s390x: shape-table fuel contract, hardening scrub, e2e pipeline triad
- `ee3c5c35c` 2026-12-02 09:17 [PERF] Lane 111: NoFib dashboard UX (118 denominator, 4b spider, missing-cell badges) + triad
- `4d371a510` 2026-12-02 09:05 [GEN] ui(gantt): raise default local/remote slots (12/3) and anchor active IN_FLIGHT bars across Now
- `f04394063` 2026-12-02 08:35 [MULTIBACKEND] feat(wasmgc): fail-closed link symbols for linear-memory exports, full-depth writer battery

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - scripts/run_native_vs_jvm_bench.py --tier 1,2,3 --mode warm --opt O1 --jvm temurin --budget-seconds 2400 --out /tmp/bq-p
- aarch64-darwin-4.lan: active - scripts/run_native_vs_jvm_bench.py --tier 1,2,3 --mode cold --opt O1 --jvm graal --budget-seconds 2400 --out /tmp/d4-pos
- aarch64-darwin-5.lan: active - -m unittest tests.bench.test_slot2_mvar_dispatch_trim_triad tests.bench.test_slice_a_exc_unwind_triad tests.rts_conc.tes

## Remote Build Queue

Running 3, queued 2, done 6, failed 14, cancelled 0.
- job-0618: [P0] d4-w94z27d-clean-graal-cold-only on aarch64-darwin-4.lan: running
- job-0646: [P0] d5-w94z122b-bench-rts-packages-300x-soak on aarch64-darwin-5.lan: running
- job-0648: [P2] standing perf-freshness snapshot (auto) [latest snapshot 18.8h old] on aarch64-darwin-3.lan: running
- job-0647: [P0] d4-w94z29b-nofib-norm-graal-only on aarch64-darwin-4.lan: queued
- job-0649: [P0] d4-w94z26e-clean-temurin-cold-post-rfo-fix on aarch64-darwin-4.lan: queued

