# GHC-JVM Project Dashboard

HEAD `f04394063` - master - Generated 2026-12-02 00:04 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.48x vs ghc -O2 (13/37 < 1.0x, 24/37 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 190 (77.4% [x]); flags: 122 permanent, 264 slated for retirement
- Fleet: 68 commits / 24h; 31 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 68 commits; 7d: 1149; 14d: 1599; 28d: 2217; 56d: 5751; Since 2026-08-20: 8,293 commits; peak 203/hr at 2026-09-21T20.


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

- `f04394063` 2026-12-02 08:35 [MULTIBACKEND] feat(wasmgc): fail-closed link symbols for linear-memory exports, full-depth writer battery
- `806b0d306` 2026-12-02 08:27 [GEN] ops(grooming): log Pass #4 (08:26 JST)
- `1ed83936d` 2026-12-02 08:18 [GEN] fix(ppc64-ncg): emit SHT_RELA for .rela.dyn, add shtype refusal triad
- `bb163bbac` 2026-12-02 08:07 [RTS] docs(rts): capitalize See Note [Shared pure abort cell] in Fiber.java:1011 for Note linter
- `3240012e9` 2026-12-02 07:23 [GEN] flagship-apps: total probes plus upstream CLI parity triad
- `1775936ca` 2026-12-02 07:21 [STACKAGE] Lane 107: Test-Infra Slice 4 pinned cabal-install flagship guard + triad
- `f43fcde21` 2026-12-02 06:59 [PIXEL] Lane 106: bind probed native --info capabilities in testsuite adapter
- `b2322ae10` 2026-12-02 07:18 [PERF] docs(perf): ingest clean-host darwin-4 Temurin NoFib slow (s1+s2+s3, 108/118) into post-865aa0f49
- `9b90e5a39` 2026-12-02 06:59 [PERF] feat(stackage-wave5): overlay Wave5 Diff/dlist, fix zlib classification + triad
- `807d1f0ed` 2026-12-02 06:41 [GEN] Lane 109: silent-on-success runner with high-context failure packets
- `e9ee66ca2` 2026-12-02 06:40 [PERF] Lane 108: prefer real unlit for nofib JVM twins, lock provenance triad
- `58c3f570f` 2026-12-02 06:23 [GEN] chore(flag-audit): sync ghcjvm.fastRuntime reference counts for SLICE D triad
- `20333cd0e` 2026-12-02 06:22 [PERF] perf(rts): SLICE D chained dispatch, direct MVar resume, WaitEdge release wake, and trim
- `ac35838d7` 2026-12-02 06:14 [PERF] Lane 105: separate AOT training from perf timings
- `4f2c5411f` 2026-12-02 05:47 [GEN] ops(tracks): put mb-s390x backend rebase & triad verification IN_FLIGHT per cockpit feedback
- `b58facab3` 2026-12-02 05:42 [PERF] perf(rts,leyden): SLICE F slim cold AOT (--train-boot-core) and startup trim
- `2020a0fc4` 2026-12-02 05:13 [PERF] chore(master): sync flag registry, Slice-B test base rev, and 24h perf-freshness cooldown
- `106c430ed` 2026-12-02 04:48 [RTS] slot2: fix slice-B Throwable StackMap frame killing stm-contended-bank wired image
- `a340b9f27` 2026-12-02 04:51 [GEN] slot3 slice C: fail-closed word-bit wrapper pure-rec guards
- `fe87d7fdd` 2026-12-02 04:27 [GEN] ops(grooming): log Pass #3 (04:26 JST)
- `fa85c1fb8` 2026-12-02 02:36 [PERF] docs(perf): ingest clean-host darwin-4 GraalVM NoFib norm results into post-865aa0f49 snapshot
- `1ba6af240` 2026-12-02 01:16 [PIXEL] reports(pixel): ingest unmodified stock GHC 9.14.1 ghci/ghci-opt (6/6 ways complete, runs=35)
- `bf035cc1c` 2026-12-02 01:11 [PERF] docs(perf): ingest clean-host darwin-4 Temurin NoFib norm results into post-865aa0f49 snapshot
- `17600bd1d` 2026-12-02 00:38 [GEN] ops(grooming): log Pass #2 + ingest unmodified stock GHC 9.14.1 threaded2 (runs=33)
- `d457aca7a` 2026-12-02 00:10 [PIXEL] reports(pixel): ingest unmodified stock GHC 9.14.1 normal/optasm/threaded1 (--use-test-mk)
- `4714a858a` 2026-12-01 23:59 [PERF] docs(perf): ingest clean-host darwin-4 Temurin+Graal NoFib fast results into post-865aa0f49 snapshot
- `f2733c238` 2026-12-01 23:25 [PERF] test(wave29): graduate test_neighbor_wave34a_out_of_slice after Wave34A healed
- `9197985e9` 2026-12-01 22:43 [PERF] docs(perf): ingest real same-source suite35 multibackend receipt (llvm 29, clr 5, wasmgc 5)
- `c32688e6b` 2026-12-01 22:32 [PIXEL] reports(pixel): re-render log-near-100% progress & N/M labels + fix real-store stock check
- `f4b0c5ebf` 2026-12-01 22:30 [PERF] docs(perf): ingest clean-host darwin-4 post-865aa0f49 Temurin+Graal warm+cold snapshots
- `0d20028b7` 2026-12-01 22:22 [PIXEL] ui(testsuite): add log-near-100% progress Y-axis toggle and actual N/M labels (Lane 104)
- `9c442b56f` 2026-12-01 22:04 [PIXEL] ui(testsuite): explain catalog total vs per-way eligible M and skipped/platform-gated tests
- `b8ba7a87e` 2026-12-01 22:02 [CONSOLIDATION] fix(native-hs): guard remaining Data.List foldl' imports with !MIN_VERSION_base(4,20,0) for GHC 9.14 -Werror
- `260cf3431` 2026-12-01 21:54 [PIXEL] docs(todo): include CoreCLR (.NET 10) in Conformance Matrix cross-target distant goal
- `41046f73c` 2026-12-01 21:52 [PIXEL] docs(todo): add LLVM BC, WasmGC, and s390x cross-targets to Conformance Matrix distant goals
- `d5e49dff1` 2026-12-01 21:24 [CONSOLIDATION] fix(mstg): guard Data.List foldl' import with !MIN_VERSION_base(4,20,0) for GHC 9.14 -Werror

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
    class cas-declscc closed-loop-remediation ghcd-daemon jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 23.0h (done ~2026-12-02 23:06 UTC); total work: 51.2h; effective parallelism: 2.2x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.56x median actual/est over 314 samples (MAE 24.9m); calibrated ETA ~12.8h; P50 (nominal) ETA ~23.0h / P80 (conservative) ETA ~41.5h (80th-pct ratio 1.00x).

- mstg-multibackend/mb-dotnet: -2h34m -> +0h05m on Local-1 [P0 M 64m (raw 120m · M 0.53x)]
- mstg-multibackend/mb-llvm: -2h34m -> +0h05m on Local-10 [P0 M 64m (raw 120m · M 0.53x)]
- mstg-multibackend/mb-wasmgc: -2h34m -> +0h05m on Local-11 [P0 M 64m (raw 120m · M 0.53x)]
- mstg-multibackend/mb-s390x: -3h17m -> +0h05m on Local-12 [P0 M 48m (raw 90m · M 0.53x)]
- testsuite-pixel/pixel-jvm-conformance-triage: -3h04m -> +0h05m on Local-2 [P1 M 96m (raw 180m · M 0.53x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -2h34m -> +0h05m on Local-3 [P2 M 21m (raw 40m · M 0.53x)]
- closed-loop-remediation/rem-p3-pixel-clusters: -2h34m -> +0h05m on Local-4 [P2 M 19m (raw 35m · M 0.53x)]
- flagship-apps/flagship:alex: +0h00m -> +0h48m on Local-5 [P1 M 48m (raw 90m · M 0.53x)]
- flagship-apps/flagship:happy: +0h00m -> +0h48m on Local-6 [P1 M 48m (raw 90m · M 0.53x)]
- flagship-apps/flagship:hscolour: +0h00m -> +0h48m on Local-7 [P1 M 48m (raw 90m · M 0.53x)]
- testsuite-pixel/pixel-stock-100pct: -10h04m -> +0h05m on Remote-1 [P1 X 90m]
- stackage-conformance/stackage-l0-core-71: -2h34m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- flagship-apps/flagship:cardano-node: +0h00m -> +8h00m on Remote-3 [P1 X 480m]
- flagship-apps/flagship:simplex-chat: +1h30m -> +6h30m on Remote-1 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +1h30m -> +5h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:pandoc: +5h30m -> +9h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:ghcup: +6h30m -> +9h30m on Remote-1 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +8h00m -> +10h00m on Remote-3 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +9h30m -> +12h30m on Remote-1 [P2 X 180m] [critical]
- stackage-conformance/stackage-l2-midtier-1000: +12h30m -> +16h30m on Remote-1 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +16h30m -> +22h30m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +22h30m -> +23h02m on Local-1 [P2 M 32m (raw 60m · M 0.53x)] [critical]

## Recent master Landings

- `f04394063` 2026-12-02 08:35 [MULTIBACKEND] feat(wasmgc): fail-closed link symbols for linear-memory exports, full-depth writer battery
- `806b0d306` 2026-12-02 08:27 [GEN] ops(grooming): log Pass #4 (08:26 JST)
- `1ed83936d` 2026-12-02 08:18 [GEN] fix(ppc64-ncg): emit SHT_RELA for .rela.dyn, add shtype refusal triad
- `bb163bbac` 2026-12-02 08:07 [RTS] docs(rts): capitalize See Note [Shared pure abort cell] in Fiber.java:1011 for Note linter
- `3240012e9` 2026-12-02 07:23 [GEN] flagship-apps: total probes plus upstream CLI parity triad
- `1775936ca` 2026-12-02 07:21 [STACKAGE] Lane 107: Test-Infra Slice 4 pinned cabal-install flagship guard + triad
- `f43fcde21` 2026-12-02 06:59 [PIXEL] Lane 106: bind probed native --info capabilities in testsuite adapter
- `b2322ae10` 2026-12-02 07:18 [PERF] docs(perf): ingest clean-host darwin-4 Temurin NoFib slow (s1+s2+s3, 108/118) into post-865aa0f49
- `9b90e5a39` 2026-12-02 06:59 [PERF] feat(stackage-wave5): overlay Wave5 Diff/dlist, fix zlib classification + triad
- `807d1f0ed` 2026-12-02 06:41 [GEN] Lane 109: silent-on-success runner with high-context failure packets
- `e9ee66ca2` 2026-12-02 06:40 [PERF] Lane 108: prefer real unlit for nofib JVM twins, lock provenance triad
- `58c3f570f` 2026-12-02 06:23 [GEN] chore(flag-audit): sync ghcjvm.fastRuntime reference counts for SLICE D triad
- `20333cd0e` 2026-12-02 06:22 [PERF] perf(rts): SLICE D chained dispatch, direct MVar resume, WaitEdge release wake, and trim
- `ac35838d7` 2026-12-02 06:14 [PERF] Lane 105: separate AOT training from perf timings
- `4f2c5411f` 2026-12-02 05:47 [GEN] ops(tracks): put mb-s390x backend rebase & triad verification IN_FLIGHT per cockpit feedback
- `b58facab3` 2026-12-02 05:42 [PERF] perf(rts,leyden): SLICE F slim cold AOT (--train-boot-core) and startup trim
- `2020a0fc4` 2026-12-02 05:13 [PERF] chore(master): sync flag registry, Slice-B test base rev, and 24h perf-freshness cooldown
- `106c430ed` 2026-12-02 04:48 [RTS] slot2: fix slice-B Throwable StackMap frame killing stm-contended-bank wired image
- `a340b9f27` 2026-12-02 04:51 [GEN] slot3 slice C: fail-closed word-bit wrapper pure-rec guards
- `fe87d7fdd` 2026-12-02 04:27 [GEN] ops(grooming): log Pass #3 (04:26 JST)
- `fa85c1fb8` 2026-12-02 02:36 [PERF] docs(perf): ingest clean-host darwin-4 GraalVM NoFib norm results into post-865aa0f49 snapshot
- `1ba6af240` 2026-12-02 01:16 [PIXEL] reports(pixel): ingest unmodified stock GHC 9.14.1 ghci/ghci-opt (6/6 ways complete, runs=35)
- `bf035cc1c` 2026-12-02 01:11 [PERF] docs(perf): ingest clean-host darwin-4 Temurin NoFib norm results into post-865aa0f49 snapshot
- `17600bd1d` 2026-12-02 00:38 [GEN] ops(grooming): log Pass #2 + ingest unmodified stock GHC 9.14.1 threaded2 (runs=33)
- `d457aca7a` 2026-12-02 00:10 [PIXEL] reports(pixel): ingest unmodified stock GHC 9.14.1 normal/optasm/threaded1 (--use-test-mk)
- `4714a858a` 2026-12-01 23:59 [PERF] docs(perf): ingest clean-host darwin-4 Temurin+Graal NoFib fast results into post-865aa0f49 snapshot
- `f2733c238` 2026-12-01 23:25 [PERF] test(wave29): graduate test_neighbor_wave34a_out_of_slice after Wave34A healed
- `9197985e9` 2026-12-01 22:43 [PERF] docs(perf): ingest real same-source suite35 multibackend receipt (llvm 29, clr 5, wasmgc 5)
- `c32688e6b` 2026-12-01 22:32 [PIXEL] reports(pixel): re-render log-near-100% progress & N/M labels + fix real-store stock check
- `f4b0c5ebf` 2026-12-01 22:30 [PERF] docs(perf): ingest clean-host darwin-4 post-865aa0f49 Temurin+Graal warm+cold snapshots
- `0d20028b7` 2026-12-01 22:22 [PIXEL] ui(testsuite): add log-near-100% progress Y-axis toggle and actual N/M labels (Lane 104)
- `9c442b56f` 2026-12-01 22:04 [PIXEL] ui(testsuite): explain catalog total vs per-way eligible M and skipped/platform-gated tests
- `b8ba7a87e` 2026-12-01 22:02 [CONSOLIDATION] fix(native-hs): guard remaining Data.List foldl' imports with !MIN_VERSION_base(4,20,0) for GHC 9.14 -Werror
- `260cf3431` 2026-12-01 21:54 [PIXEL] docs(todo): include CoreCLR (.NET 10) in Conformance Matrix cross-target distant goal
- `41046f73c` 2026-12-01 21:52 [PIXEL] docs(todo): add LLVM BC, WasmGC, and s390x cross-targets to Conformance Matrix distant goals
- `d5e49dff1` 2026-12-01 21:24 [CONSOLIDATION] fix(mstg): guard Data.List foldl' import with !MIN_VERSION_base(4,20,0) for GHC 9.14 -Werror

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: active - scripts/run_native_vs_jvm_bench.py --tier 1,2,3 --mode warm --opt O1 --jvm temurin --budget-seconds 2400 --out /tmp/d4-p
- aarch64-darwin-5.lan: active - -m unittest tests.bench.test_slice_f_cold_aot_startup_triad -v; echo "SOAK_15X_ALL_GREEN"

## Remote Build Queue

Running 3, queued 3, done 5, failed 13, cancelled 2.
- job-0552: [P0] d4-w94z26c-master-9b90e5a39-clean-temurin-warm-cold on aarch64-darwin-4.lan: running
- job-0587: [P2] standing perf-freshness snapshot (auto) [latest snapshot 11.9h old] on aarch64-darwin-3.lan: running
- job-0591: [P0] d5-w94z108-15x-slices-adf-rtsconc-soak on aarch64-darwin-5.lan: running
- job-0553: [P0] d4-w94z27c-master-9b90e5a39-clean-graal-warm-cold on aarch64-darwin-4.lan: queued
- job-0588: [P0] d4-w94z29-master-9b90e5a39-post-slices-af-nofib-norm on aarch64-darwin-4.lan: queued
- job-0589: [P0] d3-w94z-temurin-jar-normal-minted5-t4-numconcstm-codegenarr on aarch64-darwin-3.lan: queued

