# GHC-JVM Project Dashboard

HEAD `68599395f` - master - Generated 2026-11-28 22:51 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 12 dirs (100.0% retired)
- TODO: 147 / 180 (81.7% [x]); flags: 126 permanent, 257 slated for retirement
- Fleet: 230 commits / 24h; 26 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 230 commits; 7d: 1046; 14d: 1302; 28d: 1889; 56d: 5388; Since 2026-08-20: 7,921 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 98% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 96% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Close remaining mb-dotnet (.NET 10 full 35/35 + NoFib-114 live parity; collatz $wgo$fiber CLR StackOverflow next) |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | ACTIVE | 95% | 75% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built (95% engine); live signed/notarized multi-OS artifact publication (Apple notarization, live APT/DNF hosting, Windows .msi verification, live ghcup release cut) remains open for alpha.1. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | ACTIVE | 85% | 10% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | Kernel probes are complete (flagship-probes); full upstream executable builds + upstream test-suites across canonical variants remain open per app. |
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | ACTIVE | 0% | 0% | Promoted into alpha.1 scope (2026-11-29): standalone liblink (stable-haskell/ghc PR #202, #201) + abolish system-cxx-std-lib & ghc-toolchain (#10, #20, #18, #13). | Queued for alpha.1 implementation on spare local muse lanes. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes + 381 flag-sprawl registry verified across 51 tests + audit --check. |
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

Work-breakdown audit: 5 IN_FLIGHT, 11 READY_PARALLEL, 1 DEP_GATED across 7 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 0, M 10, H 0, X 7; ~1070 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 1 slices [M 30m]
- stackage-conformance: P2 - 1 slices [X 90m]
- flagship-apps: P1 - 9 slices [M 45m, M 45m, M 35m, X 60m, X 90m, X 90m, X 60m, X 120m, X 120m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- toolchain-liblink-alpha1: P1 - 2 slices [M 60m, M 60m]

## Open & Distant TODOs (UNSTARTED)

28 unchecked items in TODO.md, tracked as UNSTARTED.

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
- Distant Goals (Long-Horizon Research & Next-Gen Foundations):
  - [UNSTARTED] Linear Haskell, Linear RTS & Linear `base` (Full Linearity-Aware Compiler, Runtime & Standard Library)
  - [UNSTARTED] Cosmopolitan Libc / Actually Portable Executable (APE) Target (`cosmocc` / Fat `x86_64`+`aarch64` Single-Binary Haskell)


## Recent master Landings

- `68599395f` 2026-11-29 07:44 [GEN] fix(suite35,tier5): use os.path.lexists in suite35 stage_support_harness and track skipped layer2 families
- `de7459d9e` 2026-11-29 07:33 [GEN] Lane 60: split conformance row into table + progress-over-time dot-line chart
- `2a81113ad` 2026-11-29 05:57 [MULTIBACKEND] Batch 73 Slot 4 (mstg-multibackend mb-dotnet): live boxed-Integer carriers on .NET 10 + suite-ext triad
- `e63fa0620` 2026-11-29 07:22 [GEN] Batch 74 Slot 6: tier5 layer2 hindley-milner-typeinfer + lz77-sliding-codec corpus
- `5dcf94cfd` 2026-11-29 07:31 [GEN] tracks/dashboards: demote flagship-apps to honest ACTIVE (35% probes-only) and promote liblink + ghc-toolchain abolition for alpha.1
- `e715b4197` 2026-11-29 07:20 [GEN] docs(AGENTS): specify input-output-hk/iohk-nix for cardano-node blst/secp256k1/sodium
- `ed917dd6a` 2026-11-29 07:19 [GEN] docs(AGENTS): encode INV-FFI-004 — provision all native libraries exclusively via Nix flakes
- `a51138de0` 2026-11-29 07:02 [PERF] Batch 73 Slot 6 (closed-loop-remediation P2 rem-p2-perf-sub2x): general divmod/show fast paths
- `2e5835ac0` 2026-11-29 06:48 [GEN] Batch 74 Slot 10: tier5 layer2 sat-cdcl-solver + mini-sql-planner corpus
- `8c28ce8c7` 2026-11-29 07:03 [GEN] dashboard: calibrate Batch 74 slot5/slot7 & ingest darwin-4 ghci (20 runs)
- `aa28683f4` 2026-11-29 06:45 [PIXEL] Batch 73 Slot 7 (testsuite-pixel): identity-stable no-op opt passes for -O2 concurrent/deSugar timeouts
- `edf3fd35c` 2026-11-29 06:41 [PIXEL] Batch 74 Slot 5 (testsuite-pixel): fix nested-basename JUnit boot1..3 ingest mapping
- `c4bdd4f0e` 2026-11-29 06:59 [GEN] dashboard: calibrate Batch 73 slices & ingest darwin-3 threaded2/ghci-opt (19 runs)
- `2b5549e5d` 2026-11-29 06:37 [GEN] dashboards: 06:35 JST unified 6-dashboard refresh (--probe-remotes)
- `0857674f2` 2026-11-29 05:59 [GEN] Batch 73 Slot 11 (higher-order-pap, P2): box-actual HOF specialization
- `51c503e85` 2026-11-29 06:02 [CAS/IR] Batch 73 Slot 10: ghcd daemon and shared CAS -j1 == -j8 determinism
- `1e7edf5ef` 2026-11-29 05:47 [PIXEL] Batch 73 Slot 5 (testsuite-pixel): fix child-env haddock leak & upstream runtests variant parity
- `496138137` 2026-11-29 05:59 [GEN] Batch 73 Slot 1: sync native CLI schema pin 28acda00 -> 840136148b
- `6a3347df8` 2026-11-29 05:40 [GEN] dashboard: calibrate Batch 72 slices (slot3/slot5/slot6) & refresh all 6 dashboards
- `779f7f201` 2026-11-29 04:53 [PERF] Batch 72 Slot 6 (stackage-conformance): Wave-6 full-diff live campaign & closeout
- `29a831f72` 2026-11-29 05:15 [PIXEL] Batch 72 slot5 (testsuite-pixel): dual-style threaded/SMP -e facts; explicit ghc-pkg fail-closed
- `9c1e00e13` 2026-11-29 05:01 [PIXEL] Batch 72 Slot 3 (testsuite-pixel): helper-subdir staging + sandbox confinement + triad
- `eb9a83ada` 2026-11-29 04:54 [CONSOLIDATION] flag-sprawl: sync registry after Batch 71 slot5 TH adapter harvest
- `dfc3ffa85` 2026-11-29 04:39 [PIXEL] testsuite-pixel slot5: forward cluster output/dump/diagnostic flag shapes in adapter
- `b746a66b9` 2026-11-29 03:51 [PIXEL] testsuite-pixel slot5: forward TH flag shape in adapter; quote-mask parity on Python+Haskell gates
- `1d9c98d3b` 2026-11-29 04:42 [GEN] dashboard: calibrate 5 Batch 71 slices, promote release-distribution DONE, ingest threaded1
- `368c2c004` 2026-11-29 04:31 [PIXEL] Batch 71 Slot 3 (testsuite-pixel): way-gated parity for gap clusters + triad
- `7a3f4c5e7` 2026-11-29 04:03 [GEN] Slot 2 (module-envelope): retire dead-end and singleton admission gates + triad
- `42bdaebb7` 2026-11-29 04:29 [PERF] stackage: hide other-modules from wave unit registration; close w5a-core-text WIP
- `b9b5538af` 2026-11-29 04:23 [MULTIBACKEND] CLR: Pap-mediated tail-cycle trampoline fix (PapApply2 -> fiber -> main2)
- `fed722c8c` 2026-11-29 02:49 [CAS/IR] dist(windows-macos-installers): WiX/winget + Cask/PackageInfo + OCI/Nix + SLSA/SBOM bound to real bundles
- `86c8840f6` 2026-11-29 04:36 [GEN] dashboards: 04:35 JST unified 6-dashboard refresh (--probe-remotes)
- `a7b5750af` 2026-11-29 04:15 [PERF] dashboard: ingest Post-Wave-43 perf + Batch 70 calibrations (release-distribution 75%)
- `dce45f8c0` 2026-11-29 03:47 [PIXEL] Batch 70 Slot 3 (testsuite-pixel, P3): general -O2 codeGen COMPILE_TIMEOUT speedup via union freshness scope
- `ffa13b698` 2026-11-29 03:42 [GEN] Batch 70 Slot 10 (Retained Author Fix: boot-archive receipt contract + LC_LOAD_DYLINKER 8-byte alignment)
- `fa7a3a8e8` 2026-11-29 02:49 [GEN] Batch 69 Slot 10 (User-Promoted #1: Bit-for-Bit Reproducible -jN Boot Archive & UniqSupply Determinization)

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
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (0/0 · P1)"]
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
    class ccs-profiling closed-loop-remediation jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 4.5h (done ~2026-11-29 03:20 UTC); total work: 12.0h; effective parallelism: 2.7x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.67x median actual/est over 176 samples (MAE 21.1m); calibrated ETA ~3.0h.

- mstg-multibackend/mb-dotnet: -0h08m -> +0h11m on Local-1 [P1 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: -0h49m -> +0h05m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h26m on Local-3 [P2 M 26m (raw 40m · M 0.64x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h22m on Local-4 [P2 M 22m (raw 35m · M 0.64x)]
- flagship-apps/flagship:alex: +0h00m -> +0h29m on Local-5 [P1 M 29m (raw 45m · M 0.64x)]
- flagship-apps/flagship:happy: +0h00m -> +0h29m on Local-6 [P1 M 29m (raw 45m · M 0.64x)]
- stackage-conformance/stackage-w6-full-diff: +0h00m -> +1h03m on Remote-1 [P2 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:cardano-node: +0h00m -> +1h24m on Remote-2 [P1 X 84m (raw 120m · X 0.70x)] [critical]
- flagship-apps/flagship:hscolour: +0h19m -> +0h41m on Local-1 [P1 M 22m (raw 35m · M 0.64x)]
- toolchain-liblink-alpha1/alpha1-abolish-ghc-toolchain: +0h19m -> +0h57m on Local-2 [P1 M 38m (raw 60m · M 0.64x)]
- toolchain-liblink-alpha1/alpha1-liblink-timermanager: +0h22m -> +1h00m on Local-4 [P1 M 38m (raw 60m · M 0.64x)]
- flagship-apps/flagship:simplex-chat: +1h03m -> +2h27m on Remote-1 [P1 X 84m (raw 120m · X 0.70x)] [critical]
- flagship-apps/flagship:cabal-install: +1h24m -> +2h27m on Remote-2 [P1 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:pandoc: +2h27m -> +3h30m on Remote-1 [P1 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:ShellCheck: +2h27m -> +3h09m on Remote-2 [P1 X 42m (raw 60m · X 0.70x)]
- flagship-apps/flagship:ghcup: +3h09m -> +3h51m on Remote-2 [P1 X 42m (raw 60m · X 0.70x)]
- release-distribution/dist-live-signed-release-cut: +3h51m -> +4h29m on Local-1 [P2 M 38m (raw 60m · M 0.64x)] [critical]

## Recent master Landings

- `68599395f` 2026-11-29 07:44 [GEN] fix(suite35,tier5): use os.path.lexists in suite35 stage_support_harness and track skipped layer2 families
- `de7459d9e` 2026-11-29 07:33 [GEN] Lane 60: split conformance row into table + progress-over-time dot-line chart
- `2a81113ad` 2026-11-29 05:57 [MULTIBACKEND] Batch 73 Slot 4 (mstg-multibackend mb-dotnet): live boxed-Integer carriers on .NET 10 + suite-ext triad
- `e63fa0620` 2026-11-29 07:22 [GEN] Batch 74 Slot 6: tier5 layer2 hindley-milner-typeinfer + lz77-sliding-codec corpus
- `5dcf94cfd` 2026-11-29 07:31 [GEN] tracks/dashboards: demote flagship-apps to honest ACTIVE (35% probes-only) and promote liblink + ghc-toolchain abolition for alpha.1
- `e715b4197` 2026-11-29 07:20 [GEN] docs(AGENTS): specify input-output-hk/iohk-nix for cardano-node blst/secp256k1/sodium
- `ed917dd6a` 2026-11-29 07:19 [GEN] docs(AGENTS): encode INV-FFI-004 — provision all native libraries exclusively via Nix flakes
- `a51138de0` 2026-11-29 07:02 [PERF] Batch 73 Slot 6 (closed-loop-remediation P2 rem-p2-perf-sub2x): general divmod/show fast paths
- `2e5835ac0` 2026-11-29 06:48 [GEN] Batch 74 Slot 10: tier5 layer2 sat-cdcl-solver + mini-sql-planner corpus
- `8c28ce8c7` 2026-11-29 07:03 [GEN] dashboard: calibrate Batch 74 slot5/slot7 & ingest darwin-4 ghci (20 runs)
- `aa28683f4` 2026-11-29 06:45 [PIXEL] Batch 73 Slot 7 (testsuite-pixel): identity-stable no-op opt passes for -O2 concurrent/deSugar timeouts
- `edf3fd35c` 2026-11-29 06:41 [PIXEL] Batch 74 Slot 5 (testsuite-pixel): fix nested-basename JUnit boot1..3 ingest mapping
- `c4bdd4f0e` 2026-11-29 06:59 [GEN] dashboard: calibrate Batch 73 slices & ingest darwin-3 threaded2/ghci-opt (19 runs)
- `2b5549e5d` 2026-11-29 06:37 [GEN] dashboards: 06:35 JST unified 6-dashboard refresh (--probe-remotes)
- `0857674f2` 2026-11-29 05:59 [GEN] Batch 73 Slot 11 (higher-order-pap, P2): box-actual HOF specialization
- `51c503e85` 2026-11-29 06:02 [CAS/IR] Batch 73 Slot 10: ghcd daemon and shared CAS -j1 == -j8 determinism
- `1e7edf5ef` 2026-11-29 05:47 [PIXEL] Batch 73 Slot 5 (testsuite-pixel): fix child-env haddock leak & upstream runtests variant parity
- `496138137` 2026-11-29 05:59 [GEN] Batch 73 Slot 1: sync native CLI schema pin 28acda00 -> 840136148b
- `6a3347df8` 2026-11-29 05:40 [GEN] dashboard: calibrate Batch 72 slices (slot3/slot5/slot6) & refresh all 6 dashboards
- `779f7f201` 2026-11-29 04:53 [PERF] Batch 72 Slot 6 (stackage-conformance): Wave-6 full-diff live campaign & closeout
- `29a831f72` 2026-11-29 05:15 [PIXEL] Batch 72 slot5 (testsuite-pixel): dual-style threaded/SMP -e facts; explicit ghc-pkg fail-closed
- `9c1e00e13` 2026-11-29 05:01 [PIXEL] Batch 72 Slot 3 (testsuite-pixel): helper-subdir staging + sandbox confinement + triad
- `eb9a83ada` 2026-11-29 04:54 [CONSOLIDATION] flag-sprawl: sync registry after Batch 71 slot5 TH adapter harvest
- `dfc3ffa85` 2026-11-29 04:39 [PIXEL] testsuite-pixel slot5: forward cluster output/dump/diagnostic flag shapes in adapter
- `b746a66b9` 2026-11-29 03:51 [PIXEL] testsuite-pixel slot5: forward TH flag shape in adapter; quote-mask parity on Python+Haskell gates
- `1d9c98d3b` 2026-11-29 04:42 [GEN] dashboard: calibrate 5 Batch 71 slices, promote release-distribution DONE, ingest threaded1
- `368c2c004` 2026-11-29 04:31 [PIXEL] Batch 71 Slot 3 (testsuite-pixel): way-gated parity for gap clusters + triad
- `7a3f4c5e7` 2026-11-29 04:03 [GEN] Slot 2 (module-envelope): retire dead-end and singleton admission gates + triad
- `42bdaebb7` 2026-11-29 04:29 [PERF] stackage: hide other-modules from wave unit registration; close w5a-core-text WIP
- `b9b5538af` 2026-11-29 04:23 [MULTIBACKEND] CLR: Pap-mediated tail-cycle trampoline fix (PapApply2 -> fiber -> main2)
- `fed722c8c` 2026-11-29 02:49 [CAS/IR] dist(windows-macos-installers): WiX/winget + Cask/PackageInfo + OCI/Nix + SLSA/SBOM bound to real bundles
- `86c8840f6` 2026-11-29 04:36 [GEN] dashboards: 04:35 JST unified 6-dashboard refresh (--probe-remotes)
- `a7b5750af` 2026-11-29 04:15 [PERF] dashboard: ingest Post-Wave-43 perf + Batch 70 calibrations (release-distribution 75%)
- `dce45f8c0` 2026-11-29 03:47 [PIXEL] Batch 70 Slot 3 (testsuite-pixel, P3): general -O2 codeGen COMPILE_TIMEOUT speedup via union freshness scope
- `ffa13b698` 2026-11-29 03:42 [GEN] Batch 70 Slot 10 (Retained Author Fix: boot-archive receipt contract + LC_LOAD_DYLINKER 8-byte alignment)
- `fa7a3a8e8` 2026-11-29 02:49 [GEN] Batch 69 Slot 10 (User-Promoted #1: Bit-for-Bit Reproducible -jN Boot Archive & UniqSupply Determinization)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: idle - reachable, queue idle
