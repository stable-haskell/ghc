# GHC-JVM Project Dashboard

HEAD `e27c922fb` - master - Generated 2026-12-01 11:27 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.55x vs ghc -O2 (13/38 < 1.0x, 25/38 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 189 (77.8% [x]); flags: 122 permanent, 261 slated for retirement
- Fleet: 94 commits / 24h; 25 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 94 commits; 7d: 1196; 14d: 1603; 28d: 2182; 56d: 5719; Since 2026-08-20: 8,256 commits; peak 203/hr at 2026-09-21T20.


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
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | DONE | 100% | 100% | 1.55x warm 38/38 Temurin (13/38 <1.0x, 25/38 <2.0x) | Complete: perf-tier5 and perf-w41-promo landed and verified (18300eef6, 3c62da1cf). |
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

Work-breakdown audit: 8 IN_FLIGHT, 10 READY_PARALLEL, 4 DEP_GATED across 6 incomplete tracks.

Capacity and priority: P0 unblockers: 4 slices (3 IN_FLIGHT, 1 READY_PARALLEL); class L 0, M 11, H 0, X 11; ~3555 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 2 slices [X 90m, M 180m]
- mstg-multibackend: P0 - 4 slices [M 120m, M 120m, M 120m, M 90m]
- stackage-conformance: P2 - 4 slices [X 90m, X 180m, X 240m, X 360m]
- flagship-apps: P1 - 9 slices [M 90m, M 90m, M 90m, X 120m, X 240m, X 240m, X 180m, X 300m, X 480m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]

## Open & Distant TODOs (UNSTARTED)

37 unchecked items in TODO.md, tracked as UNSTARTED.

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


## Recent master Landings

- `e27c922fb` 2026-12-01 19:25 [GEN] docs(todo): clarify minimal liveness heartbeats (spinners/dots) under silent-on-success goal
- `6b7a3e489` 2026-12-01 19:20 [GEN] docs(todo): add Silent-on-Success, High-Context-on-Failure builds/tests distant goal
- `6a64bcfb0` 2026-12-01 19:14 [GEN] docs(ops): initialize append-only 5-layer WORK-GROOMING-LOG.md
- `b3f5a4db6` 2026-12-01 18:07 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 threaded2 --use-test-mk baseline (6/6 ways refreshed)
- `501036873` 2026-12-01 17:47 [GEN] docs(tracks): close toolchain-liblink-alpha1 to 100% DONE (19/26 tracks DONE, Lane 103)
- `8e39dcb27` 2026-12-01 17:28 [GEN] lane103: alpha1 stable-ghc-ng cutover verification triad + patch refresh
- `20d294174` 2026-12-01 17:12 [MULTIBACKEND] docs(tracks): split mstg-multibackend truthfully into mb-dotnet/llvm/wasmgc/s390x (INV-TEST-005)
- `51513dcc3` 2026-12-01 17:07 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 ghci + ghci-opt --use-test-mk baselines
- `5dcc81258` 2026-12-01 16:48 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 optasm --use-test-mk baseline
- `865aa0f49` 2026-12-01 16:31 [PERF] perf(bignum): fused BigNatOps counted modular-multiply-add SLICE E
- `e76fdb234` 2026-12-01 15:46 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 threaded1 baseline (1,870 PASS / 7 FAIL = 99.63%, up from 64.68%)
- `5a41bfe24` 2026-12-01 15:25 [PERF] fix(bench): guarantee boot-archive freshness via fail-closed auto-refresh before AOT/benchmarking + triad
- `aad2b62e2` 2026-12-01 14:53 [PERF] slot12 slice A: decay stale update gate, re-stage Wave36 stale-high proof
- `45f4c7dc8` 2026-12-01 14:50 [GEN] lane102: close harness/packaging gaps toward stock baselines (process009/uniques/T17171/T14028)
- `d87423ca4` 2026-12-01 14:48 [GEN] fix(gantt): populate trailing past bars from live remote-queue done jobs and last-12h master commits
- `e8ecbc00b` 2026-12-01 12:34 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 --use-test-mk baseline (8,526 PASS / 9 FAIL = 99.895%)
- `a67784a40` 2026-12-01 12:02 [GEN] feat(cockpit): add Live Activity & Signals Log and SSE toast notification popups (Lane 101)
- `1946ac136` 2026-12-01 11:57 [GEN] chore(cockpit): auto-ingest calibration samples in refresh_all_dashboards.py
- `2b76e7ffc` 2026-12-01 11:36 [PIXEL] slot7: testsuite-adapter normalization (ProcExit chrome strip, ghc-pkg, store-path guard)
- `06c9571f8` 2026-12-01 11:35 [GEN] slot4b: guard tak/fusion sub-2x mechanisms with INV-QUAL-007 triad
- `df225217e` 2026-12-01 11:42 [GEN] compiler(direct-worker): mirror G2 fellow-target bootstrap into lifted-local path
- `47bbd489c` 2026-12-01 11:28 [CONSOLIDATION] slot11: harden triad skips/resampling, fix foldl' imports, bootstrap -j4 driver build
- `fb7034d79` 2026-12-01 10:31 [GEN] slot7: stderr silence for clean -c/link plus boot-archive reuse lane
- `35f33f0d1` 2026-12-01 10:24 [PIXEL] fix(runtests): allow /nix/store/<hash>-hadrian-source GHC checkout paths + triad
- `8612bc218` 2026-12-01 10:24 [PERF] ui(perf): fold 4 Per-cell comparison table inside <details> by default
- `7b33304a2` 2026-12-01 09:50 [PERF] perf(inv-test-004): quarantine projected NoFib scaling series (Lane 100)
- `fdf0c4af7` 2026-12-01 09:46 [RTS] Lane 99: wire rts-wo-w42-hotspot-fastpath-check into gate-jvm
- `fec0ca785` 2026-12-01 09:44 [GEN] Lane 99: retire bespoke wrappers, migrate preset and gates (part 2)
- `c0d1470c5` 2026-12-01 09:43 [PIXEL] Lane 99: retire fabricated-stats/lint-stripped stock wrapper and dead legacy testsuite runners
- `2fc617b04` 2026-12-01 09:39 [RTS] rts(litmus): fix PauseControl.onSafePoint resume-then-repause lost-ack race + triad
- `01e459782` 2026-12-01 09:39 [PERF] feat(perf): add Category Perf Spider SVG, Why N<M coverage accounting, and Commit Cohort transparency badge (Lane 98)
- `879ab9050` 2026-12-01 08:56 [PERF] perf(rts): single-guard int32 CAS cover (slot5 sub2x)
- `acb1bdfc2` 2026-12-01 08:44 [MULTIBACKEND] llvm(phaseB): land tier2/3 parity lowerings + triad with one honest gap
- `d430a00f6` 2026-12-01 08:45 [PERF] fix(buildqueue): build validator/compiler-test + refresh boot archive and shard perf-freshness-snapshot (--tier 1,2,3 --jvm temurin --budget-seconds 2400)
- `8b3059a27` 2026-12-01 07:56 [PERF] compiler(wave29): reconcile B/AP/AT/BA shape pins with evolved codegen + triad
- `aedf28c64` 2026-12-01 07:41 [RTS] fix(rts): TMC-tolerant Char replace reads in ListOps (slot5 sub2x)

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
    class ccs-profiling closed-loop-remediation jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 27.1h (done ~2026-12-02 14:33 UTC); total work: 52.4h; effective parallelism: 1.9x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.63x median actual/est over 261 samples (MAE 23.0m); calibrated ETA ~17.2h; P50 (nominal) ETA ~27.1h / P80 (conservative) ETA ~44.2h (80th-pct ratio 1.03x).

- mstg-multibackend/mb-dotnet: +0h00m -> +1h12m on Local-1 [P0 M 72m (raw 120m · M 0.60x)]
- mstg-multibackend/mb-llvm: +0h00m -> +1h12m on Local-2 [P0 M 72m (raw 120m · M 0.60x)]
- mstg-multibackend/mb-wasmgc: +0h00m -> +1h12m on Local-3 [P0 M 72m (raw 120m · M 0.60x)]
- testsuite-pixel/pixel-jvm-conformance-triage: +0h00m -> +1h48m on Local-4 [P1 M 108m (raw 180m · M 0.60x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h24m on Local-5 [P2 M 24m (raw 40m · M 0.60x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h21m on Local-6 [P2 M 21m (raw 35m · M 0.60x)]
- testsuite-pixel/pixel-stock-100pct: +0h00m -> +1h30m on Remote-1 [P1 X 90m]
- stackage-conformance/stackage-l0-core-71: +0h00m -> +1h30m on Remote-2 [P2 X 90m] [critical]
- mstg-multibackend/mb-s390x: +0h21m -> +1h15m on Local-6 [P0 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:alex: +0h24m -> +1h18m on Local-5 [P1 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:happy: +1h12m -> +2h06m on Local-1 [P1 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:hscolour: +1h12m -> +2h06m on Local-2 [P1 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:cardano-node: +1h30m -> +9h30m on Remote-1 [P1 X 480m]
- flagship-apps/flagship:simplex-chat: +1h30m -> +6h30m on Remote-2 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +6h30m -> +10h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:pandoc: +9h30m -> +13h30m on Remote-1 [P1 X 240m]
- flagship-apps/flagship:ghcup: +10h30m -> +13h30m on Remote-2 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +13h30m -> +15h30m on Remote-1 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +13h30m -> +16h30m on Remote-2 [P2 X 180m] [critical]
- stackage-conformance/stackage-l2-midtier-1000: +16h30m -> +20h30m on Remote-1 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +20h30m -> +26h30m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +26h30m -> +27h06m on Local-1 [P2 M 36m (raw 60m · M 0.60x)] [critical]

## Recent master Landings

- `e27c922fb` 2026-12-01 19:25 [GEN] docs(todo): clarify minimal liveness heartbeats (spinners/dots) under silent-on-success goal
- `6b7a3e489` 2026-12-01 19:20 [GEN] docs(todo): add Silent-on-Success, High-Context-on-Failure builds/tests distant goal
- `6a64bcfb0` 2026-12-01 19:14 [GEN] docs(ops): initialize append-only 5-layer WORK-GROOMING-LOG.md
- `b3f5a4db6` 2026-12-01 18:07 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 threaded2 --use-test-mk baseline (6/6 ways refreshed)
- `501036873` 2026-12-01 17:47 [GEN] docs(tracks): close toolchain-liblink-alpha1 to 100% DONE (19/26 tracks DONE, Lane 103)
- `8e39dcb27` 2026-12-01 17:28 [GEN] lane103: alpha1 stable-ghc-ng cutover verification triad + patch refresh
- `20d294174` 2026-12-01 17:12 [MULTIBACKEND] docs(tracks): split mstg-multibackend truthfully into mb-dotnet/llvm/wasmgc/s390x (INV-TEST-005)
- `51513dcc3` 2026-12-01 17:07 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 ghci + ghci-opt --use-test-mk baselines
- `5dcc81258` 2026-12-01 16:48 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 optasm --use-test-mk baseline
- `865aa0f49` 2026-12-01 16:31 [PERF] perf(bignum): fused BigNatOps counted modular-multiply-add SLICE E
- `e76fdb234` 2026-12-01 15:46 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 threaded1 baseline (1,870 PASS / 7 FAIL = 99.63%, up from 64.68%)
- `5a41bfe24` 2026-12-01 15:25 [PERF] fix(bench): guarantee boot-archive freshness via fail-closed auto-refresh before AOT/benchmarking + triad
- `aad2b62e2` 2026-12-01 14:53 [PERF] slot12 slice A: decay stale update gate, re-stage Wave36 stale-high proof
- `45f4c7dc8` 2026-12-01 14:50 [GEN] lane102: close harness/packaging gaps toward stock baselines (process009/uniques/T17171/T14028)
- `d87423ca4` 2026-12-01 14:48 [GEN] fix(gantt): populate trailing past bars from live remote-queue done jobs and last-12h master commits
- `e8ecbc00b` 2026-12-01 12:34 [PIXEL] data(testsuite): ingest stock-stable-ghc 9.14 --use-test-mk baseline (8,526 PASS / 9 FAIL = 99.895%)
- `a67784a40` 2026-12-01 12:02 [GEN] feat(cockpit): add Live Activity & Signals Log and SSE toast notification popups (Lane 101)
- `1946ac136` 2026-12-01 11:57 [GEN] chore(cockpit): auto-ingest calibration samples in refresh_all_dashboards.py
- `2b76e7ffc` 2026-12-01 11:36 [PIXEL] slot7: testsuite-adapter normalization (ProcExit chrome strip, ghc-pkg, store-path guard)
- `06c9571f8` 2026-12-01 11:35 [GEN] slot4b: guard tak/fusion sub-2x mechanisms with INV-QUAL-007 triad
- `df225217e` 2026-12-01 11:42 [GEN] compiler(direct-worker): mirror G2 fellow-target bootstrap into lifted-local path
- `47bbd489c` 2026-12-01 11:28 [CONSOLIDATION] slot11: harden triad skips/resampling, fix foldl' imports, bootstrap -j4 driver build
- `fb7034d79` 2026-12-01 10:31 [GEN] slot7: stderr silence for clean -c/link plus boot-archive reuse lane
- `35f33f0d1` 2026-12-01 10:24 [PIXEL] fix(runtests): allow /nix/store/<hash>-hadrian-source GHC checkout paths + triad
- `8612bc218` 2026-12-01 10:24 [PERF] ui(perf): fold 4 Per-cell comparison table inside <details> by default
- `7b33304a2` 2026-12-01 09:50 [PERF] perf(inv-test-004): quarantine projected NoFib scaling series (Lane 100)
- `fdf0c4af7` 2026-12-01 09:46 [RTS] Lane 99: wire rts-wo-w42-hotspot-fastpath-check into gate-jvm
- `fec0ca785` 2026-12-01 09:44 [GEN] Lane 99: retire bespoke wrappers, migrate preset and gates (part 2)
- `c0d1470c5` 2026-12-01 09:43 [PIXEL] Lane 99: retire fabricated-stats/lint-stripped stock wrapper and dead legacy testsuite runners
- `2fc617b04` 2026-12-01 09:39 [RTS] rts(litmus): fix PauseControl.onSafePoint resume-then-repause lost-ack race + triad
- `01e459782` 2026-12-01 09:39 [PERF] feat(perf): add Category Perf Spider SVG, Why N<M coverage accounting, and Commit Cohort transparency badge (Lane 98)
- `879ab9050` 2026-12-01 08:56 [PERF] perf(rts): single-guard int32 CAS cover (slot5 sub2x)
- `acb1bdfc2` 2026-12-01 08:44 [MULTIBACKEND] llvm(phaseB): land tier2/3 parity lowerings + triad with one honest gap
- `d430a00f6` 2026-12-01 08:45 [PERF] fix(buildqueue): build validator/compiler-test + refresh boot archive and shard perf-freshness-snapshot (--tier 1,2,3 --jvm temurin --budget-seconds 2400)
- `8b3059a27` 2026-12-01 07:56 [PERF] compiler(wave29): reconcile B/AP/AT/BA shape pins with evolved codegen + triad
- `aedf28c64` 2026-12-01 07:41 [RTS] fix(rts): TMC-tolerant Char replace reads in ListOps (slot5 sub2x)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - -B /private/tmp/jvm-ghc-pixel/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/fddf91s2rq2bgwyrg0kp
- aarch64-darwin-4.lan: active - scripts/run_native_vs_jvm_bench.py --tier all --only tail-sum,fib,tak,collatz,nqueens,thunk-sieve,rb-tree-map,higher-ord
- aarch64-darwin-5.lan: active - -c "import os,shutil,subprocess,sys\ndef _nix_ok():\n  try:\n  import shutil as _sh\n  if not (os.path.isfile('flake.nix

## Remote Build Queue

Running 3, queued 6, done 17, failed 3, cancelled 0.
- job-0396: [P0] d5-w94z51-master-ae-wave28efg-34-100x on aarch64-darwin-5.lan: running
- job-0398: [P0] d4-w94z14-master-ae-cleanhost-graal-O1 on aarch64-darwin-4.lan: running
- job-0399: [P0] d3-w94z-temurin-jar-threaded1-conc-rts-ffi on aarch64-darwin-3.lan: running
- job-0359: [P1] stock-ghc-914-threaded2-use-test-mk on aarch64-darwin-3.lan: queued
- job-0360: [P1] stock-ghc-914-ghci-use-test-mk on aarch64-darwin-3.lan: queued
- job-0361: [P1] stock-ghc-914-ghci-opt-use-test-mk on aarch64-darwin-3.lan: queued
- job-0381: [P1] standing perf-freshness snapshot (auto) [latest snapshot 8.0h old] on aarch64-darwin-3.lan: queued
- job-0397: [P1] standing stackage-next-shard (auto) [426 cells pending (e.g. Diff)] on aarch64-darwin-5.lan: queued
- job-0400: [P0] d3-w94z-temurin-jar-optasm-codegen-primops on aarch64-darwin-3.lan: queued

