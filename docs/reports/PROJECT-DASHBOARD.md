# GHC-JVM Project Dashboard

HEAD `15926aa54` - master - Generated 2026-11-27 15:09 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 16 dirs (98.1% retired)
- TODO: 144 / 173 (83.2% [x]); flags: 124 permanent, 256 slated for retirement
- Fleet: 298 commits / 24h; 25 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 298 commits; 7d: 758; 14d: 965; 28d: 1639; 56d: 5037; Since 2026-08-20: 7,548 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 90% | 75% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 95% | 92% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 98% | 98% | 228 -> 16 dirs (98.1% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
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

- ccs-profiling: P2 - 1 slices [X 240m]
- zero-io-pkg-cas: P0 - 1 slices [M 30m]
- qual-consolidation: P2 - 2 slices [L 20m, L 15m]
- jvm-performance: P2 - 2 slices [H 90m, H 120m]
- testsuite-pixel: P1 - 2 slices [X 240m, M 30m]
- mstg-multibackend: P1 - 2 slices [H 180m, M 30m]
- stackage-conformance: P2 - 2 slices [X 300m, X 240m]
- flagship-apps: P2 - 2 slices [M 90m, M 120m]
- release-distribution: P2 - 4 slices [M 45m, L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]

## Open & Distant TODOs (UNSTARTED)

24 unchecked items in TODO.md, tracked as UNSTARTED.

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
- Stable-Haskell & Toolchain Ergonomics (`stable-haskell/ghc`):
  - [UNSTARTED] MicroHs-Bootstrappable Stage 1 (Zero `BOOT_GHC`) & Slim Stage 1 (`stable-haskell/ghc#207`, `#205`, `#208`, `#59`)
  - [UNSTARTED] ARMv6 (32-bit ARM) NCG & Cross-Compiler Testsuite Runner (`stable-haskell/ghc#198`, `#53`, `#203`)
  - [UNSTARTED] Relocatable `${dbroot}`, Unit Stores, ABI-Qualified Profiling Target, Reinstallable Boot Libraries & Explicit `base`...
  - [UNSTARTED] Abolish `system-cxx-std-lib` & Replace `ghc-toolchain` / Platform-Toolchain Probing (`stable-haskell/ghc#10`, `#20`, `#18`, `#13`)
  - [UNSTARTED] Standalone `liblink` RTS Linker Extraction & `TimerManager` Strict Queue Fix (`stable-haskell/ghc` `PR #202`, `PR #201`)
  - [UNSTARTED] Compiler `[UX]` & Diagnostics (`stable-haskell/ghc#26`, `#21`, `#19`, `#50`)
  - [UNSTARTED] Platform Abstraction Layer, Clean RTS/Tool Boundaries, End-User OS Matrix CI & Inverse-Fragile Tracking (`stable-haskell/ghc#17`, `#16`...


## Recent master Landings

- `15926aa54` 2026-11-28 00:09 [STACKAGE] dashboard: record/backfill started_at on Gantt (straddling IN_FLIGHT) and wire JS lint into --check
- `628bde8be` 2026-11-27 23:48 [PIXEL] Batch 33 Slot 6A (Class M): RTS async-throwTo mask/uninterruptible/cancel matrix
- `525195dd7` 2026-11-27 23:52 [CONSOLIDATION] Batch 33 Slot 10A (Class M): native-hs/mstg .pkg-cas Slice 11 signed bundle transport & delta negotiation
- `d81d3fa7e` 2026-11-27 23:59 [GEN] Batch 33 Slot 8A (Class M): Direct image-writer ad-hoc code-sign SHA-256 page-directory + chained-fixup / ELF64 W^X audit
- `438a48530` 2026-11-27 23:47 [GEN] Batch 33 Slot 5B (Class L/M): Core-syntax compat shim consolidation for GHC 9.16 adapter
- `fdae55f54` 2026-11-27 23:32 [CONSOLIDATION] Batch 33 Slot 5A (Class M): native-hs/wasmgc WASI Preview 2 canonical ABI component bridge & hostcaps
- `3dba9e5c5` 2026-11-27 23:42 [GEN] Batch 32 Slot 3B (Class M): ghcd Slice 16 — MCP shadow-eval traces, DAP stack variables & hot-reload bridge
- `5a695b98b` 2026-11-27 23:25 [GEN] Batch 32 Slot 8B (Class M): PowerPC64 NCG Slice 6 — VSX quadword SIMD, dynamic shared-object PLT stubs & link-time relaxation
- `bceb25623` 2026-11-27 23:43 [GEN] build: raise check-ppc64-ncg and check-s390x-ncg compile timeout to 240s
- `25ce53df3` 2026-11-27 23:25 [GEN] Lane 46: unified cockpit chrome and cross-linked navigation across all 4 dashboards
- `b329b250a` 2026-11-27 23:25 [CONSOLIDATION] chore(audit): refresh flag-sprawl after Slots 1 and 9 Batch 32 commits
- `dfdbc0bdd` 2026-11-27 23:14 [PERF] Batch 32 Slot 9B (Class M): native-hs/declscc Boot-207 wave planner & parallel compilation cut-over check
- `f6eab2191` 2026-11-27 22:55 [GEN] Batch 32 Slot 9A (Class M): s390x NCG Slice 4 — IEEE-754 BFP register ops, frame unwind & dynamic GOT/PLT
- `6f178d024` 2026-11-27 23:18 [PERF] perf(rts,w43): outline Scheduler.runOne cold finish+fault arms under FreqInlineSize (slice 27)
- `e15253582` 2026-11-27 22:47 [PERF] perf(compiler,w43): scalar-identity peephole in pure/jvmDirect lowering (slice 26)
- `5733d1ba5` 2026-11-27 23:25 [CONSOLIDATION] chore(audit): sync flag-sprawl and upstream-rebase reports + Tier 1 pin after Batch 32 harvest
- `92aecb9d8` 2026-11-27 22:57 [MULTIBACKEND] Batch 31 Slot 10D (Class M): AArch64 direct-NCG Mach-O/ELF64 codegen & reloc parity audit
- `7e3442ca7` 2026-11-27 22:45 [CAS/IR] Batch 32 Slot 10A (Class M): .pkg-cas Slice 10 multi-target isolation, compaction & bit-flip fuzzing
- `a77b9d038` 2026-11-27 22:56 [PIXEL] Batch 32 Slot 7B (Class M): pixel matrix cross-facet comparison (normal/opt/O2/graal) CLI & viewer drilldown
- `823158863` 2026-11-27 22:43 [PIXEL] Batch 32 Slot 7A (Class M): profile pixel COMPILE_TIMEOUT clusters by compile stage
- `88157f8ad` 2026-11-27 22:44 [GEN] Batch 32 Slot 6B (Class M): JDK 25 FFM pinned-ByteArray / CString overlap-safe copy & zero-leak marshal check
- `948443c6a` 2026-11-27 22:34 [RTS] Batch 32 Slot 6A (Class M): RTS STM retry / orElse / catchSTM contention & TSO wakeup litmus
- `49fe829c8` 2026-11-27 22:54 [GEN] Batch 32 Slot 5B (Class L/M): upstream GHC 9.16 adapter boundary hardening & zero-Tier-3 audit
- `a3cc862c1` 2026-11-27 22:33 [CONSOLIDATION] Batch 32 Slot 5A (Class M): native-hs/wasmgc custom name section, static reloc linking & module deduplication
- `e25773800` 2026-11-27 23:16 [GEN] docs(todo): note checking gitlab.haskell.org upstream TimerManager patch
- `711dab83b` 2026-11-27 23:14 [GEN] docs(todo): add MicroHs Stage 1 bootstrap and cross-link stable-haskell/ghc PRs
- `bb2ac2d4d` 2026-11-27 22:59 [GEN] Lane 47: closed-loop remediation backlog feeder (P3 idle-slot queue)
- `15c7fe219` 2026-11-27 23:12 [GEN] docs(todo): track stable-haskell/ghc issues, abolish system-cxx-std-lib and replace ghc-toolchain
- `d4b9d310f` 2026-11-27 23:01 [GEN] ci(dashboard): add node --check JS syntax linter + INV-QUAL-007 triad for all 4 dashboards
- `4fb43879c` 2026-11-27 23:00 [GEN] fix(dashboard): remove stray JS brace restoring hover/toggles and center Now line at 50%
- `2f8a28b94` 2026-11-27 22:46 [CAS/IR] dashboard: promote 100/100 cas-declscc and ghcd-daemon tracks to DONE
- `829fbc0e3` 2026-11-27 21:32 [PERF] perf(rts,w43): outline ByteArray tryCompareFast enrolled lane under FreqInlineSize
- `8596710a0` 2026-11-27 21:44 [MULTIBACKEND] feat(multibackend): canonical llvm-pb read/lookup lowering slice 6, primes live parity
- `93da66d47` 2026-11-27 21:39 [GEN] Batch 31 Slot 8C (Class M): PowerPC64 NCG Slice 5 — TLS, local entry, CFI programs
- `4927af980` 2026-11-27 22:20 [GEN] feat(ghcd): Slice 14 DAP breakpoint/pause plus inlay hints and signature actions
- `6bc24f490` 2026-11-27 21:57 [GEN] feat(ghcd): Slice 13 quick-fix code actions and watched delta reload

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (90/75 · P2)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (95/92 · P0)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100)"]
    qual-consolidation["Island + Flag Consolidation (98/98 · P2)"]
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
    class cas-declscc pure-th ghcd-daemon done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class cas-declscc ccs-profiling ghcd-daemon jvm-performance mstg-multibackend qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 19.8h (done ~2026-11-28 10:58 UTC); total work: 47.6h; effective parallelism: 2.4x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.73x median actual/est over 45 samples (MAE 20.2m); calibrated ETA ~14.5h.

- mstg-multibackend/mb-canon-exec: -0h06m -> +2h54m on BuildLock-1 [P1 H 180m]
- zero-io-pkg-cas/pkgcas-p1-default: +0h00m -> +0h19m on Local-1 [P0 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h19m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- qual-consolidation/qual-folds: +0h00m -> +0h16m on Local-3 [P2 L 16m (raw 20m · L 0.80x)]
- qual-consolidation/qual-flags: +0h00m -> +0h12m on Local-4 [P2 L 12m (raw 15m · L 0.80x)]
- stackage-conformance/stackage-wave5: +0h00m -> +10h23m on Remote-1 [P2 X 623m (raw 300m · X 2.08x)] [critical]
- testsuite-pixel/pixel-graal-o2: +0h00m -> +8h19m on Remote-2 [P1 X 499m (raw 240m · X 2.08x)]
- jvm-performance/perf-w41-promo: -9h07m -> +0h05m on BuildLock-1 [P2 H 90m]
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

- `15926aa54` 2026-11-28 00:09 [STACKAGE] dashboard: record/backfill started_at on Gantt (straddling IN_FLIGHT) and wire JS lint into --check
- `628bde8be` 2026-11-27 23:48 [PIXEL] Batch 33 Slot 6A (Class M): RTS async-throwTo mask/uninterruptible/cancel matrix
- `525195dd7` 2026-11-27 23:52 [CONSOLIDATION] Batch 33 Slot 10A (Class M): native-hs/mstg .pkg-cas Slice 11 signed bundle transport & delta negotiation
- `d81d3fa7e` 2026-11-27 23:59 [GEN] Batch 33 Slot 8A (Class M): Direct image-writer ad-hoc code-sign SHA-256 page-directory + chained-fixup / ELF64 W^X audit
- `438a48530` 2026-11-27 23:47 [GEN] Batch 33 Slot 5B (Class L/M): Core-syntax compat shim consolidation for GHC 9.16 adapter
- `fdae55f54` 2026-11-27 23:32 [CONSOLIDATION] Batch 33 Slot 5A (Class M): native-hs/wasmgc WASI Preview 2 canonical ABI component bridge & hostcaps
- `3dba9e5c5` 2026-11-27 23:42 [GEN] Batch 32 Slot 3B (Class M): ghcd Slice 16 — MCP shadow-eval traces, DAP stack variables & hot-reload bridge
- `5a695b98b` 2026-11-27 23:25 [GEN] Batch 32 Slot 8B (Class M): PowerPC64 NCG Slice 6 — VSX quadword SIMD, dynamic shared-object PLT stubs & link-time relaxation
- `bceb25623` 2026-11-27 23:43 [GEN] build: raise check-ppc64-ncg and check-s390x-ncg compile timeout to 240s
- `25ce53df3` 2026-11-27 23:25 [GEN] Lane 46: unified cockpit chrome and cross-linked navigation across all 4 dashboards
- `b329b250a` 2026-11-27 23:25 [CONSOLIDATION] chore(audit): refresh flag-sprawl after Slots 1 and 9 Batch 32 commits
- `dfdbc0bdd` 2026-11-27 23:14 [PERF] Batch 32 Slot 9B (Class M): native-hs/declscc Boot-207 wave planner & parallel compilation cut-over check
- `f6eab2191` 2026-11-27 22:55 [GEN] Batch 32 Slot 9A (Class M): s390x NCG Slice 4 — IEEE-754 BFP register ops, frame unwind & dynamic GOT/PLT
- `6f178d024` 2026-11-27 23:18 [PERF] perf(rts,w43): outline Scheduler.runOne cold finish+fault arms under FreqInlineSize (slice 27)
- `e15253582` 2026-11-27 22:47 [PERF] perf(compiler,w43): scalar-identity peephole in pure/jvmDirect lowering (slice 26)
- `5733d1ba5` 2026-11-27 23:25 [CONSOLIDATION] chore(audit): sync flag-sprawl and upstream-rebase reports + Tier 1 pin after Batch 32 harvest
- `92aecb9d8` 2026-11-27 22:57 [MULTIBACKEND] Batch 31 Slot 10D (Class M): AArch64 direct-NCG Mach-O/ELF64 codegen & reloc parity audit
- `7e3442ca7` 2026-11-27 22:45 [CAS/IR] Batch 32 Slot 10A (Class M): .pkg-cas Slice 10 multi-target isolation, compaction & bit-flip fuzzing
- `a77b9d038` 2026-11-27 22:56 [PIXEL] Batch 32 Slot 7B (Class M): pixel matrix cross-facet comparison (normal/opt/O2/graal) CLI & viewer drilldown
- `823158863` 2026-11-27 22:43 [PIXEL] Batch 32 Slot 7A (Class M): profile pixel COMPILE_TIMEOUT clusters by compile stage
- `88157f8ad` 2026-11-27 22:44 [GEN] Batch 32 Slot 6B (Class M): JDK 25 FFM pinned-ByteArray / CString overlap-safe copy & zero-leak marshal check
- `948443c6a` 2026-11-27 22:34 [RTS] Batch 32 Slot 6A (Class M): RTS STM retry / orElse / catchSTM contention & TSO wakeup litmus
- `49fe829c8` 2026-11-27 22:54 [GEN] Batch 32 Slot 5B (Class L/M): upstream GHC 9.16 adapter boundary hardening & zero-Tier-3 audit
- `a3cc862c1` 2026-11-27 22:33 [CONSOLIDATION] Batch 32 Slot 5A (Class M): native-hs/wasmgc custom name section, static reloc linking & module deduplication
- `e25773800` 2026-11-27 23:16 [GEN] docs(todo): note checking gitlab.haskell.org upstream TimerManager patch
- `711dab83b` 2026-11-27 23:14 [GEN] docs(todo): add MicroHs Stage 1 bootstrap and cross-link stable-haskell/ghc PRs
- `bb2ac2d4d` 2026-11-27 22:59 [GEN] Lane 47: closed-loop remediation backlog feeder (P3 idle-slot queue)
- `15c7fe219` 2026-11-27 23:12 [GEN] docs(todo): track stable-haskell/ghc issues, abolish system-cxx-std-lib and replace ghc-toolchain
- `d4b9d310f` 2026-11-27 23:01 [GEN] ci(dashboard): add node --check JS syntax linter + INV-QUAL-007 triad for all 4 dashboards
- `4fb43879c` 2026-11-27 23:00 [GEN] fix(dashboard): remove stray JS brace restoring hover/toggles and center Now line at 50%
- `2f8a28b94` 2026-11-27 22:46 [CAS/IR] dashboard: promote 100/100 cas-declscc and ghcd-daemon tracks to DONE
- `829fbc0e3` 2026-11-27 21:32 [PERF] perf(rts,w43): outline ByteArray tryCompareFast enrolled lane under FreqInlineSize
- `8596710a0` 2026-11-27 21:44 [MULTIBACKEND] feat(multibackend): canonical llvm-pb read/lookup lowering slice 6, primes live parity
- `93da66d47` 2026-11-27 21:39 [GEN] Batch 31 Slot 8C (Class M): PowerPC64 NCG Slice 5 — TLS, local entry, CFI programs
- `4927af980` 2026-11-27 22:20 [GEN] feat(ghcd): Slice 14 DAP breakpoint/pause plus inlay hints and signature actions
- `6bc24f490` 2026-11-27 21:57 [GEN] feat(ghcd): Slice 13 quick-fix code actions and watched delta reload

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - jvm-graal-normal: 7,641/10,796 (70.8%)
- aarch64-darwin-4.lan: active - angerman         56067   0.0  0.0 435579056   5088   ??  SN   11:54PM   0:33.82 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
