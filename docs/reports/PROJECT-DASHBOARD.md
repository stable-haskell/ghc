# GHC-JVM Project Dashboard

HEAD `8149bea23` - master - Generated 2026-11-27 11:12 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 15 dirs (98.6% retired)
- TODO: 144 / 166 (86.7% [x]); flags: 124 permanent, 256 slated for retirement
- Fleet: 245 commits / 24h; 25 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 245 commits; 7d: 695; 14d: 1005; 28d: 1782; 56d: 4982; Since 2026-08-20: 7,478 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | PROD CUTOVER | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 90% | 75% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 95% | 92% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 99% | 99% | 228 -> 15 dirs (98.6% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 94% | 80% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 98% | 88% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 95% | 70% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 55% | 35% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 75% | 60% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | UNSTARTED | 0% | 0% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Unstarted: gated on Stackage 9.14, Flagship Apps, and Consolidation stabilization before cutting public distribution channels. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |

Work-breakdown audit: 7 IN_FLIGHT, 1 READY_PARALLEL, 10 DEP_GATED across 9 incomplete tracks.

Capacity and priority: P0 unblockers: 1 slices (1 IN_FLIGHT, 0 READY_PARALLEL); class L 3, M 8, H 3, X 4; ~1935 min total (H/X serialized on build lock).

- cas-declscc: P0 - 0 slices [complete]
- ccs-profiling: P2 - 1 slices [X 240m]
- zero-io-pkg-cas: P0 - 1 slices [M 30m]
- ghcd-daemon: P0 - 0 slices [complete]
- qual-consolidation: P2 - 2 slices [L 20m, L 15m]
- jvm-performance: P2 - 2 slices [H 90m, H 120m]
- testsuite-pixel: P1 - 2 slices [X 240m, M 30m]
- mstg-multibackend: P1 - 2 slices [H 180m, M 30m]
- stackage-conformance: P2 - 2 slices [X 300m, X 240m]
- flagship-apps: P2 - 2 slices [M 90m, M 120m]
- release-distribution: P2 - 4 slices [M 45m, L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]

## Open & Distant TODOs (UNSTARTED)

17 unchecked items in TODO.md, tracked as UNSTARTED.

- JVM backend performance experiments & ADR amendments:
  - [UNSTARTED] Wave 32 (Fault-Reverting `OptimisticEval` — Runtime Force-Rate Speculative Thunk Elision) (`OptimisticEval.java`, `Thunk.java`...
  - [UNSTARTED] Wave 33 (Graal Partial Escape Analysis, Project Valhalla `value class` Flattened `Con`/`Pap` `ValhallaValueCarriers.java`, & Leyden Tier-4...
  - [UNSTARTED] Wave 41 (Creative General Lazy-Haskell Breakthroughs — Breaking the Thunk, `Fiber`-Escape, & Megamorphic `eval` Walls Without Overfitting —...
  - [UNSTARTED] Extended Real-World Haskell Benchmark Suite (`benchmarks/suite/tier5/` — Layers 1 & 2, measurement gated strictly until `< 2.0×` across the...
- Multi-Target Managed Backend Track: `MSTG 3.0` (*Managed STG*) & CLR Target (`clr-unknown-net10-ghc`):
  - [UNSTARTED] Phase 3 (`[SuppressGCTransition]` Native C FFI, `clr-unknown-net10-ghc` Driver, Cabal `clr-sources`, Warm Daemon, & Perf Dashboard...
  - [UNSTARTED] Phase 4 (NoFib-114, Upstream GHC Testsuite, Self-Hosted `ghc.dll`, & `.NET NativeAOT` `clr-unknown-net10-aot-ghc`)
- Lofty Compiler Architecture Goals:
  - [UNSTARTED] Zero-Temp-File In-Memory Compiler Pipeline, `-dynamic-too` Abolition, & Zero-Copy `mmap` Package Interface/Atom Packs (`.pkg-cas` —...
- Upstream / Stable-GHC Native Backend Track: ARMv7-A & z/Linux `s390x` Native Code Generators (`-fasm`):
  - [UNSTARTED] z/Linux `s390x` Native Code Generator (`-fasm` `GHC.CmmToAsm.S390X.` & `MSTG 3.0 -> s390x` Direct Big-Endian `ELF64` `EM_S390`) (low...
- Pre-Release Cleanup & Hardening:
  - [UNSTARTED] Industrial-Grade Upstream-GHC Consolidation, `native-hs/` Island Retirement, Totality/`Note [...]` Gate, & Adversarial Qualification...
  - [UNSTARTED] Flag Sprawl Audit & Branch Simplification (`-Dghcjvm.`, compiler `-f` toggles, & experimental ISO/wave switches)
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


## Recent master Landings

- `8149bea23` 2026-11-27 20:12 [GEN] dashboard: full-history Gantt (all past + L4) and Estimation Model Loss-Over-Time dashboard
- `48b86255e` 2026-11-27 20:01 [GEN] Batch 30 Slot 10B (Class L/M): zero-Python installed toolchain shim verification triad
- `5d733c2d3` 2026-11-27 19:55 [GEN] Slot 10A (Class M): metamorphic MstgOpt fuzzing and -dmstg-lint verifier
- `67361ef51` 2026-11-27 19:59 [PIXEL] Batch 30 Slot 7B: standalone runtests.py multi-way JUnit contract triad
- `67707875e` 2026-11-27 19:49 [PIXEL] Batch 30 Slot 7A: pixel matrix regression and cluster root-cause analyzer
- `af874b126` 2026-11-27 19:44 [PERF] perf(compiler,w43): canonicalize comparison-branch tails to lconst_0/lconst_1
- `4a42cc3fc` 2026-11-27 20:03 [GEN] build: fix check-ppc64-ncg source directory in Makefile
- `6fe85d662` 2026-11-27 19:53 [GEN] Lane 34: PowerPC64 NCG Slice 3 (TOC/PLT relocations, ELF64 .eh_frame/CFI)
- `cc22e2d68` 2026-11-27 19:54 [GEN] docs(todo): add post-alpha.1 Redeye audit and stratified defect hunting item
- `1cfe21ce8` 2026-11-27 19:45 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after Batch 28/29 4 commits
- `69de88181` 2026-11-27 19:41 [GEN] Implement ARM32 ELF32 relocation encoding, unwind tables and standalone verifier
- `0901b1a12` 2026-11-27 19:35 [GEN] feat(dist): windows/macos installers + SLSA/SBOM provenance slice
- `b754f69d7` 2026-11-27 19:36 [GEN] Batch 29 Slot 6B (Class M): JDK 25 FFM native-boundary verification slice
- `57927a8be` 2026-11-27 19:36 [MULTIBACKEND] feat(multibackend): canonical CLR slice 4, runnable entry and handles/text-IO lowering
- `acf196699` 2026-11-27 19:43 [GEN] docs(upstream): track fannkuch-redux OOB read in upstream/issues/1.md and TODO queue
- `9b3018bb8` 2026-11-27 19:38 [CONSOLIDATION] dashboard: harvest qual-consolidation fold batch (pkg-cas/ppc64/s390x) + calibration
- `9dcd91f76` 2026-11-27 19:36 [CONSOLIDATION] qual-consolidation: fold pkg-cas into mstg, ppc64-ncg/s390x-ncg into codegen
- `176a814a5` 2026-11-27 19:36 [GEN] docs(ops): add reusable Project Progress Cockpit & Estimation Dashboard template
- `f652672bf` 2026-11-27 19:34 [GEN] docs(ops): hardcode single-runner dispatch in AGENTS.md and add reusable Three-Tier Playbook
- `4f2cfe2da` 2026-11-27 19:30 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after 6 harvested commits
- `ef894f096` 2026-11-27 19:21 [PIXEL] testsuite(prof): name the regression counterpart in the stock-oracle legs
- `3389938d0` 2026-11-27 19:20 [PIXEL] testsuite(prof): add stock-oracle live .prof/-xc/-hc legs to prof ways triad
- `ec82290c5` 2026-11-27 19:21 [GEN] Batch 29 Slot 6A (Class L/M): release-distribution end-to-end pipeline verifier
- `b119ec200` 2026-11-27 19:23 [MULTIBACKEND] wasmgc: canonical rec type-group closure layout slice (Batch 29 Slot 5A)
- `1ec04a3b7` 2026-11-27 19:28 [MULTIBACKEND] feat(multibackend): canonical live-exec slice 3, LLVM bignum and expected-type apply
- `29eb1a10b` 2026-11-27 19:28 [CAS/IR] feat(pkg-cas): Slice 8 cross-package GC, writer contention and schema gate
- `94f572cc6` 2026-11-27 19:25 [GEN] dashboard: promote PureTH to 100/100 DONE after pureth-default-on landing
- `d81cf0218` 2026-11-27 19:19 [GEN] feat(driver): PureTH splicing default-on with -fno-pureth/GHC_JVM_PURETH=0 opt-out
- `f89be3179` 2026-11-27 19:16 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after 31f017713 and 32ac4d49c
- `977226783` 2026-11-27 19:11 [GEN] flagship(cardano): deterministic block/UTxO/CBOR kernel parity slice
- `8a6ff0972` 2026-11-27 19:14 [GEN] feat(dist,28-6B): reproducible deb/rpm repos for jvm-ghc and ghcd
- `62f43741e` 2026-11-27 19:05 [GEN] feat(flagship,simplex,28-6A): simplex-chat kernel parity slice
- `fccfdeaec` 2026-11-27 19:03 [PERF] perf(rts,w43): outline ByteArray elemIndex epoch+locked tail under FreqInlineSize
- `0bac0caf0` 2026-11-27 19:04 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after Batch 28 Slot 5/8A
- `8469b8343` 2026-11-27 19:01 [PIXEL] testsuite(prof): unblock prof/profasm/profthreaded ways via CCS probe
- `669c4eeb7` 2026-11-27 19:01 [STACKAGE] dist(ghcup): deterministic GHCup channel fragment with strict verifier

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100 · P0)"]
    ccs-profiling["CCS & -prof Ways (90/75 · P2)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (95/92 · P0)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100 · P0)"]
    qual-consolidation["Island + Flag Consolidation (99/99 · P2)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (94/80 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (98/88 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (95/70 · P1)"]
    stackage-conformance["Stackage 9.14 Campaign (55/35 · P2)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (75/60 · P2)"]
    release-distribution["Release & Distribution (0/0 · P2)"]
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
    testsuite-pixel --> flagship-apps
    mstg-multibackend --> flagship-apps
    stackage-conformance --> release-distribution
    flagship-apps --> release-distribution
    qual-consolidation --> release-distribution
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class pure-th done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class cas-declscc ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 19.8h (done ~2026-11-28 07:01 UTC); total work: 47.6h; effective parallelism: 2.4x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.73x median actual/est over 45 samples (MAE 20.2m); calibrated ETA ~14.5h.

- mstg-multibackend/mb-canon-exec: +0h00m -> +3h00m on BuildLock-1 [P1 H 180m]
- zero-io-pkg-cas/pkgcas-p1-default: +0h00m -> +0h19m on Local-1 [P0 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h19m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- qual-consolidation/qual-folds: +0h00m -> +0h16m on Local-3 [P2 L 16m (raw 20m · L 0.80x)]
- qual-consolidation/qual-flags: +0h00m -> +0h12m on Local-4 [P2 L 12m (raw 15m · L 0.80x)]
- stackage-conformance/stackage-wave5: +0h00m -> +10h23m on Remote-1 [P2 X 623m (raw 300m · X 2.08x)] [critical]
- testsuite-pixel/pixel-graal-o2: +0h00m -> +8h19m on Remote-2 [P1 X 499m (raw 240m · X 2.08x)]
- jvm-performance/perf-w41-promo: +3h00m -> +4h30m on BuildLock-1 [P2 H 90m]
- mstg-multibackend/mb-dotnet: +3h00m -> +3h19m on Local-1 [P1 M 19m (raw 30m · M 0.64x)]
- jvm-performance/perf-tier5: +4h30m -> +6h30m on BuildLock-1 [P2 H 120m]
- flagship-apps/flag-cardano: +8h19m -> +9h36m on Local-1 [P2 M 77m (raw 120m · M 0.64x)]
- flagship-apps/flag-simplex: +8h19m -> +9h17m on Local-2 [P2 M 58m (raw 90m · M 0.64x)]
- ccs-profiling/ccs-prof-ways: +8h19m -> +16h38m on Remote-2 [P2 X 499m (raw 240m · X 2.08x)]
- stackage-conformance/stackage-pixel: +10h23m -> +18h42m on Remote-1 [P2 X 499m (raw 240m · X 2.08x)] [critical]
- release-distribution/dist-relocatable-archives: +18h42m -> +19h11m on Local-1 [P2 M 29m (raw 45m · M 0.64x)] [critical]
- release-distribution/dist-deb-rpm-repos: +19h11m -> +19h49m on Local-1 [P2 M 38m (raw 60m · M 0.64x)] [critical]
- release-distribution/dist-windows-macos-installers: +19h11m -> +19h49m on Local-2 [P2 M 38m (raw 60m · M 0.64x)] [critical]
- release-distribution/dist-ghcup-channel: +19h11m -> +19h31m on Local-3 [P2 L 20m (raw 25m · L 0.80x)]

## Recent master Landings

- `8149bea23` 2026-11-27 20:12 [GEN] dashboard: full-history Gantt (all past + L4) and Estimation Model Loss-Over-Time dashboard
- `48b86255e` 2026-11-27 20:01 [GEN] Batch 30 Slot 10B (Class L/M): zero-Python installed toolchain shim verification triad
- `5d733c2d3` 2026-11-27 19:55 [GEN] Slot 10A (Class M): metamorphic MstgOpt fuzzing and -dmstg-lint verifier
- `67361ef51` 2026-11-27 19:59 [PIXEL] Batch 30 Slot 7B: standalone runtests.py multi-way JUnit contract triad
- `67707875e` 2026-11-27 19:49 [PIXEL] Batch 30 Slot 7A: pixel matrix regression and cluster root-cause analyzer
- `af874b126` 2026-11-27 19:44 [PERF] perf(compiler,w43): canonicalize comparison-branch tails to lconst_0/lconst_1
- `4a42cc3fc` 2026-11-27 20:03 [GEN] build: fix check-ppc64-ncg source directory in Makefile
- `6fe85d662` 2026-11-27 19:53 [GEN] Lane 34: PowerPC64 NCG Slice 3 (TOC/PLT relocations, ELF64 .eh_frame/CFI)
- `cc22e2d68` 2026-11-27 19:54 [GEN] docs(todo): add post-alpha.1 Redeye audit and stratified defect hunting item
- `1cfe21ce8` 2026-11-27 19:45 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after Batch 28/29 4 commits
- `69de88181` 2026-11-27 19:41 [GEN] Implement ARM32 ELF32 relocation encoding, unwind tables and standalone verifier
- `0901b1a12` 2026-11-27 19:35 [GEN] feat(dist): windows/macos installers + SLSA/SBOM provenance slice
- `b754f69d7` 2026-11-27 19:36 [GEN] Batch 29 Slot 6B (Class M): JDK 25 FFM native-boundary verification slice
- `57927a8be` 2026-11-27 19:36 [MULTIBACKEND] feat(multibackend): canonical CLR slice 4, runnable entry and handles/text-IO lowering
- `acf196699` 2026-11-27 19:43 [GEN] docs(upstream): track fannkuch-redux OOB read in upstream/issues/1.md and TODO queue
- `9b3018bb8` 2026-11-27 19:38 [CONSOLIDATION] dashboard: harvest qual-consolidation fold batch (pkg-cas/ppc64/s390x) + calibration
- `9dcd91f76` 2026-11-27 19:36 [CONSOLIDATION] qual-consolidation: fold pkg-cas into mstg, ppc64-ncg/s390x-ncg into codegen
- `176a814a5` 2026-11-27 19:36 [GEN] docs(ops): add reusable Project Progress Cockpit & Estimation Dashboard template
- `f652672bf` 2026-11-27 19:34 [GEN] docs(ops): hardcode single-runner dispatch in AGENTS.md and add reusable Three-Tier Playbook
- `4f2cfe2da` 2026-11-27 19:30 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after 6 harvested commits
- `ef894f096` 2026-11-27 19:21 [PIXEL] testsuite(prof): name the regression counterpart in the stock-oracle legs
- `3389938d0` 2026-11-27 19:20 [PIXEL] testsuite(prof): add stock-oracle live .prof/-xc/-hc legs to prof ways triad
- `ec82290c5` 2026-11-27 19:21 [GEN] Batch 29 Slot 6A (Class L/M): release-distribution end-to-end pipeline verifier
- `b119ec200` 2026-11-27 19:23 [MULTIBACKEND] wasmgc: canonical rec type-group closure layout slice (Batch 29 Slot 5A)
- `1ec04a3b7` 2026-11-27 19:28 [MULTIBACKEND] feat(multibackend): canonical live-exec slice 3, LLVM bignum and expected-type apply
- `29eb1a10b` 2026-11-27 19:28 [CAS/IR] feat(pkg-cas): Slice 8 cross-package GC, writer contention and schema gate
- `94f572cc6` 2026-11-27 19:25 [GEN] dashboard: promote PureTH to 100/100 DONE after pureth-default-on landing
- `d81cf0218` 2026-11-27 19:19 [GEN] feat(driver): PureTH splicing default-on with -fno-pureth/GHC_JVM_PURETH=0 opt-out
- `f89be3179` 2026-11-27 19:16 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after 31f017713 and 32ac4d49c
- `977226783` 2026-11-27 19:11 [GEN] flagship(cardano): deterministic block/UTxO/CBOR kernel parity slice
- `8a6ff0972` 2026-11-27 19:14 [GEN] feat(dist,28-6B): reproducible deb/rpm repos for jvm-ghc and ghcd
- `62f43741e` 2026-11-27 19:05 [GEN] feat(flagship,simplex,28-6A): simplex-chat kernel parity slice
- `fccfdeaec` 2026-11-27 19:03 [PERF] perf(rts,w43): outline ByteArray elemIndex epoch+locked tail under FreqInlineSize
- `0bac0caf0` 2026-11-27 19:04 [CONSOLIDATION] chore(audit): refresh flag-sprawl registry after Batch 28 Slot 5/8A
- `8469b8343` 2026-11-27 19:01 [PIXEL] testsuite(prof): unblock prof/profasm/profthreaded ways via CCS probe
- `669c4eeb7` 2026-11-27 19:01 [STACKAGE] dist(ghcup): deterministic GHCup channel fragment with strict verifier

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-graal-normal: 7,641/10,796 (70.8%)
- aarch64-darwin-4.lan: active - angerman         56067   0.0  0.0 435579056   5088   ??  SN   11:54PM   0:33.82 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
