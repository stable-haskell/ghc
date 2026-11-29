# GHC-JVM Project Dashboard

HEAD `44a039569` - master - Generated 2026-11-29 02:21 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 15 dirs (98.6% retired)
- TODO: 147 / 182 (80.8% [x]); flags: 126 permanent, 258 slated for retirement
- Fleet: 228 commits / 24h; 26 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 228 commits; 7d: 1073; 14d: 1329; 28d: 1916; 56d: 5415; Since 2026-08-20: 7,948 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | ACTIVE | 99% | 99% | 228 -> 15 dirs (98.6% retired toward GHC.* hierarchy) | 3 new native-hs/* dirs crept in (12 -> 15, 98.6% retired); fold back into unified GHC.* homes per INV-QUAL-001. |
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

Work-breakdown audit: 5 IN_FLIGHT, 12 READY_PARALLEL, 1 DEP_GATED across 8 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 0, M 11, H 0, X 7; ~1100 min total (H/X serialized on build lock).

- qual-consolidation: P2 - 1 slices [M 30m]
- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 1 slices [M 30m]
- stackage-conformance: P2 - 1 slices [X 90m]
- flagship-apps: P1 - 9 slices [M 45m, M 45m, M 35m, X 60m, X 90m, X 90m, X 60m, X 120m, X 120m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- toolchain-liblink-alpha1: P1 - 2 slices [M 60m, M 60m]

## Open & Distant TODOs (UNSTARTED)

30 unchecked items in TODO.md, tracked as UNSTARTED.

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
  - [UNSTARTED] North Star 7-Axis Spider / Radar Scorecard on `project-dashboard.html` (`stable-ghc-ng-9.14` vs `stock` + Upstream HLS)
  - [UNSTARTED] Provable, Reproducible Evidence Pack for Every Claim in the GHC-NG Technical Manual (`docs/reports/ghc-ng-architecture.html`)
- Distant Goals (Long-Horizon Research & Next-Gen Foundations):
  - [UNSTARTED] Linear Haskell, Linear RTS & Linear `base` (Full Linearity-Aware Compiler, Runtime & Standard Library)
  - [UNSTARTED] Cosmopolitan Libc / Actually Portable Executable (APE) Target (`cosmocc` / Fat `x86_64`+`aarch64` Single-Binary Haskell)


## Recent master Landings

- `44a039569` 2026-11-29 11:21 [GEN] project-dashboard: Lane 63 Gantt idle-gap compression, DEP_GATED connectors, and estimation-accuracy SVG stars
- `ef395496f` 2026-11-29 10:22 [MULTIBACKEND] Batch 76 Slot 7A (aot-warmup-ffi): FFI downcall/upcall warmup training in AotWarmupMain
- `380db5877` 2026-11-29 10:25 [PIXEL] Batch 76 Slot 6 (ncg-armv6-32bit): ARMv6 hard-float image-writer depth + cross testsuite execution
- `df3d3c563` 2026-11-29 10:16 [PIXEL] testsuite-pixel: JUnit ANSI control-byte sanitization for temurin-jar ingest
- `90c1a0a2a` 2026-11-29 10:44 [GEN] docs: Pass-4 editorial polish with clickable footnotes and zero process jargon
- `ba1312765` 2026-11-29 10:41 [CONSOLIDATION] dashboards: 10:35 JST refresh + demote qual-consolidation to ACTIVE (98.6%, 15 native-hs dirs)
- `bc0e2a0bc` 2026-11-29 10:30 [GEN] docs(TODO): require provable reproducible evidence (instructions/outputs/artifacts/Jupyter notebooks) for every GHC-NG manual claim
- `8500f718e` 2026-11-29 10:17 [PERF] perf(dashboard): ingest real INV-TEST-004 darwin-3 LLVM Phase-B (14) and .NET 10 CLR (4) cells
- `dac366ac5` 2026-11-29 09:50 [GEN] docs(ghc-ng): declutter Figure 0.1 title and make 7-axis radar outward=better direction explicit
- `ed475349f` 2026-11-29 08:50 [PERF] rem-p2-perf-sub2x: general catch/unwind fast-path triad + harness
- `19b6e10c9` 2026-11-29 09:33 [GEN] docs: add concentric lineage and stage-by-stage pipeline diff SVGs to Ch00
- `15b3f0188` 2026-11-29 09:30 [CONSOLIDATION] docs(reports): resync flag-sprawl registry after Batch 75 harvests
- `ed5a6f7e1` 2026-11-29 08:11 [PERF] Batch 74 Slot 7 (rem-p2-perf-sub2x): general zero-alloc pointer+scalar FFI downcall fast paths
- `1e0c7d130` 2026-11-29 08:11 [GEN] Batch 75 Slot 6B (toolchain-liblink-alpha1 P1): standalone liblink + TimerManager strict queue
- `1b2a3a179` 2026-11-29 08:06 [PIXEL] Batch 75 Slot 3A (testsuite-pixel): drain pinned-ness pixel cluster + triad
- `ebb03ab58` 2026-11-29 08:24 [GEN] Batch 75 Slot 2 (toolchain-liblink-alpha1 P1): abolish system-cxx-std-lib and ghc-toolchain probing
- `5b2cdd31c` 2026-11-29 08:19 [PERF] Batch 74 Slot 1 (rem-p2-perf-sub2x, P2): verified-window MVar miss entries
- `b4e6ca7ae` 2026-11-29 09:13 [PIXEL] dashboards: wire GHC-NG Guide as 7th pixel-locked cockpit tab across all 7 dashboards
- `f9fc056ea` 2026-11-29 08:27 [GEN] docs: apply Pass-3 source-truth audit revisions to GHC-NG manual
- `8dd086a52` 2026-11-29 08:07 [GEN] docs: add 10-chapter GHC-NG technical manual dashboard and verifier
- `2352864db` 2026-11-29 07:54 [PIXEL] Batch 74 Slot 5 (testsuite-pixel): identity-stable no-op opt passes for rts timeouts + '--' argv parity
- `54458dce7` 2026-11-29 07:58 [PERF] Batch 75 Slot 2 (rem-p2-perf-sub2x): general Ratio/integerGcd fast paths + Intrinsics
- `7d09fba6d` 2026-11-29 08:00 [GEN] SourceToJar: grant symlinked entry source roots in stage sandboxes
- `d79061644` 2026-11-29 08:05 [CAS/IR] docs(TODO): add 7-axis North Star Spider Scorecard (incl. Compile/Runtime, HLS latency vs upstream, DeclSCC DCE)
- `81cc119c5` 2026-11-29 07:54 [PIXEL] Lane 61: canonical target order + faint dividers in unified matrix
- `01dd661ef` 2026-11-29 07:53 [STACKAGE] docs(AGENTS): encode INV-TEST-005 — periodic skeptical DONE audit & sub-card decomposition
- `0cc0d9004` 2026-11-29 07:51 [GEN] tracks/dashboards: split flagship-probes (DONE) vs 9 per-app flagship:* cards and demote release-distribution to honest 75%
- `68599395f` 2026-11-29 07:44 [GEN] fix(suite35,tier5): use os.path.lexists in suite35 stage_support_harness and track skipped layer2 families
- `de7459d9e` 2026-11-29 07:33 [GEN] Lane 60: split conformance row into table + progress-over-time dot-line chart
- `2a81113ad` 2026-11-29 05:57 [MULTIBACKEND] Batch 73 Slot 4 (mstg-multibackend mb-dotnet): live boxed-Integer carriers on .NET 10 + suite-ext triad
- `e63fa0620` 2026-11-29 07:22 [GEN] Batch 74 Slot 6: tier5 layer2 hindley-milner-typeinfer + lz77-sliding-codec corpus
- `5dcf94cfd` 2026-11-29 07:31 [GEN] tracks/dashboards: demote flagship-apps to honest ACTIVE (35% probes-only) and promote liblink + ghc-toolchain abolition for alpha.1
- `e715b4197` 2026-11-29 07:20 [GEN] docs(AGENTS): specify input-output-hk/iohk-nix for cardano-node blst/secp256k1/sodium
- `ed917dd6a` 2026-11-29 07:19 [GEN] docs(AGENTS): encode INV-FFI-004 — provision all native libraries exclusively via Nix flakes
- `a51138de0` 2026-11-29 07:02 [PERF] Batch 73 Slot 6 (closed-loop-remediation P2 rem-p2-perf-sub2x): general divmod/show fast paths
- `2e5835ac0` 2026-11-29 06:48 [GEN] Batch 74 Slot 10: tier5 layer2 sat-cdcl-solver + mini-sql-planner corpus

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (100/100)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (100/100)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100)"]
    qual-consolidation["Island + Flag Consolidation (99/99 · P2)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon jvm-performance flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class ccs-profiling closed-loop-remediation flagship-apps jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 4.5h (done ~2026-11-29 06:50 UTC); total work: 12.3h; effective parallelism: 2.8x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.67x median actual/est over 176 samples (MAE 21.1m); calibrated ETA ~3.0h.

- mstg-multibackend/mb-dotnet: -1h14m -> +0h05m on Local-1 [P1 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h19m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h26m on Local-3 [P2 M 26m (raw 40m · M 0.64x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h22m on Local-4 [P2 M 22m (raw 35m · M 0.64x)]
- flagship-apps/flagship:alex: +0h00m -> +0h29m on Local-5 [P1 M 29m (raw 45m · M 0.64x)]
- flagship-apps/flagship:happy: +0h00m -> +0h29m on Local-6 [P1 M 29m (raw 45m · M 0.64x)]
- stackage-conformance/stackage-w6-full-diff: +0h00m -> +1h03m on Remote-1 [P2 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:cardano-node: +0h00m -> +1h24m on Remote-2 [P1 X 84m (raw 120m · X 0.70x)] [critical]
- flagship-apps/flagship:hscolour: +0h19m -> +0h41m on Local-1 [P1 M 22m (raw 35m · M 0.64x)]
- toolchain-liblink-alpha1/alpha1-abolish-ghc-toolchain: +0h19m -> +0h57m on Local-2 [P1 M 38m (raw 60m · M 0.64x)]
- toolchain-liblink-alpha1/alpha1-liblink-timermanager: +0h22m -> +1h00m on Local-4 [P1 M 38m (raw 60m · M 0.64x)]
- qual-consolidation/qual-fold-3-stray-dirs: +0h26m -> +0h45m on Local-3 [P2 M 19m (raw 30m · M 0.64x)]
- flagship-apps/flagship:simplex-chat: +1h03m -> +2h27m on Remote-1 [P1 X 84m (raw 120m · X 0.70x)] [critical]
- flagship-apps/flagship:cabal-install: +1h24m -> +2h27m on Remote-2 [P1 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:pandoc: +2h27m -> +3h30m on Remote-1 [P1 X 63m (raw 90m · X 0.70x)]
- flagship-apps/flagship:ShellCheck: +2h27m -> +3h09m on Remote-2 [P1 X 42m (raw 60m · X 0.70x)]
- flagship-apps/flagship:ghcup: +3h09m -> +3h51m on Remote-2 [P1 X 42m (raw 60m · X 0.70x)]
- release-distribution/dist-live-signed-release-cut: +3h51m -> +4h29m on Local-1 [P2 M 38m (raw 60m · M 0.64x)] [critical]

## Recent master Landings

- `44a039569` 2026-11-29 11:21 [GEN] project-dashboard: Lane 63 Gantt idle-gap compression, DEP_GATED connectors, and estimation-accuracy SVG stars
- `ef395496f` 2026-11-29 10:22 [MULTIBACKEND] Batch 76 Slot 7A (aot-warmup-ffi): FFI downcall/upcall warmup training in AotWarmupMain
- `380db5877` 2026-11-29 10:25 [PIXEL] Batch 76 Slot 6 (ncg-armv6-32bit): ARMv6 hard-float image-writer depth + cross testsuite execution
- `df3d3c563` 2026-11-29 10:16 [PIXEL] testsuite-pixel: JUnit ANSI control-byte sanitization for temurin-jar ingest
- `90c1a0a2a` 2026-11-29 10:44 [GEN] docs: Pass-4 editorial polish with clickable footnotes and zero process jargon
- `ba1312765` 2026-11-29 10:41 [CONSOLIDATION] dashboards: 10:35 JST refresh + demote qual-consolidation to ACTIVE (98.6%, 15 native-hs dirs)
- `bc0e2a0bc` 2026-11-29 10:30 [GEN] docs(TODO): require provable reproducible evidence (instructions/outputs/artifacts/Jupyter notebooks) for every GHC-NG manual claim
- `8500f718e` 2026-11-29 10:17 [PERF] perf(dashboard): ingest real INV-TEST-004 darwin-3 LLVM Phase-B (14) and .NET 10 CLR (4) cells
- `dac366ac5` 2026-11-29 09:50 [GEN] docs(ghc-ng): declutter Figure 0.1 title and make 7-axis radar outward=better direction explicit
- `ed475349f` 2026-11-29 08:50 [PERF] rem-p2-perf-sub2x: general catch/unwind fast-path triad + harness
- `19b6e10c9` 2026-11-29 09:33 [GEN] docs: add concentric lineage and stage-by-stage pipeline diff SVGs to Ch00
- `15b3f0188` 2026-11-29 09:30 [CONSOLIDATION] docs(reports): resync flag-sprawl registry after Batch 75 harvests
- `ed5a6f7e1` 2026-11-29 08:11 [PERF] Batch 74 Slot 7 (rem-p2-perf-sub2x): general zero-alloc pointer+scalar FFI downcall fast paths
- `1e0c7d130` 2026-11-29 08:11 [GEN] Batch 75 Slot 6B (toolchain-liblink-alpha1 P1): standalone liblink + TimerManager strict queue
- `1b2a3a179` 2026-11-29 08:06 [PIXEL] Batch 75 Slot 3A (testsuite-pixel): drain pinned-ness pixel cluster + triad
- `ebb03ab58` 2026-11-29 08:24 [GEN] Batch 75 Slot 2 (toolchain-liblink-alpha1 P1): abolish system-cxx-std-lib and ghc-toolchain probing
- `5b2cdd31c` 2026-11-29 08:19 [PERF] Batch 74 Slot 1 (rem-p2-perf-sub2x, P2): verified-window MVar miss entries
- `b4e6ca7ae` 2026-11-29 09:13 [PIXEL] dashboards: wire GHC-NG Guide as 7th pixel-locked cockpit tab across all 7 dashboards
- `f9fc056ea` 2026-11-29 08:27 [GEN] docs: apply Pass-3 source-truth audit revisions to GHC-NG manual
- `8dd086a52` 2026-11-29 08:07 [GEN] docs: add 10-chapter GHC-NG technical manual dashboard and verifier
- `2352864db` 2026-11-29 07:54 [PIXEL] Batch 74 Slot 5 (testsuite-pixel): identity-stable no-op opt passes for rts timeouts + '--' argv parity
- `54458dce7` 2026-11-29 07:58 [PERF] Batch 75 Slot 2 (rem-p2-perf-sub2x): general Ratio/integerGcd fast paths + Intrinsics
- `7d09fba6d` 2026-11-29 08:00 [GEN] SourceToJar: grant symlinked entry source roots in stage sandboxes
- `d79061644` 2026-11-29 08:05 [CAS/IR] docs(TODO): add 7-axis North Star Spider Scorecard (incl. Compile/Runtime, HLS latency vs upstream, DeclSCC DCE)
- `81cc119c5` 2026-11-29 07:54 [PIXEL] Lane 61: canonical target order + faint dividers in unified matrix
- `01dd661ef` 2026-11-29 07:53 [STACKAGE] docs(AGENTS): encode INV-TEST-005 — periodic skeptical DONE audit & sub-card decomposition
- `0cc0d9004` 2026-11-29 07:51 [GEN] tracks/dashboards: split flagship-probes (DONE) vs 9 per-app flagship:* cards and demote release-distribution to honest 75%
- `68599395f` 2026-11-29 07:44 [GEN] fix(suite35,tier5): use os.path.lexists in suite35 stage_support_harness and track skipped layer2 families
- `de7459d9e` 2026-11-29 07:33 [GEN] Lane 60: split conformance row into table + progress-over-time dot-line chart
- `2a81113ad` 2026-11-29 05:57 [MULTIBACKEND] Batch 73 Slot 4 (mstg-multibackend mb-dotnet): live boxed-Integer carriers on .NET 10 + suite-ext triad
- `e63fa0620` 2026-11-29 07:22 [GEN] Batch 74 Slot 6: tier5 layer2 hindley-milner-typeinfer + lz77-sliding-codec corpus
- `5dcf94cfd` 2026-11-29 07:31 [GEN] tracks/dashboards: demote flagship-apps to honest ACTIVE (35% probes-only) and promote liblink + ghc-toolchain abolition for alpha.1
- `e715b4197` 2026-11-29 07:20 [GEN] docs(AGENTS): specify input-output-hk/iohk-nix for cardano-node blst/secp256k1/sodium
- `ed917dd6a` 2026-11-29 07:19 [GEN] docs(AGENTS): encode INV-FFI-004 — provision all native libraries exclusively via Nix flakes
- `a51138de0` 2026-11-29 07:02 [PERF] Batch 73 Slot 6 (closed-loop-remediation P2 rem-p2-perf-sub2x): general divmod/show fast paths
- `2e5835ac0` 2026-11-29 06:48 [GEN] Batch 74 Slot 10: tier5 layer2 sat-cdcl-solver + mini-sql-planner corpus

## Remote Hosts

- aarch64-darwin-1.lan: offline
- aarch64-darwin-3.lan: offline
- aarch64-darwin-4.lan: offline
- aarch64-darwin-5.lan: offline
