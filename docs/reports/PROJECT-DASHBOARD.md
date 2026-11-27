# GHC-JVM Project Dashboard

HEAD `761aff7ed` - master - Generated 2026-11-27 22:09 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 16 dirs (98.1% retired)
- TODO: 144 / 177 (81.4% [x]); flags: 124 permanent, 257 slated for retirement
- Fleet: 364 commits / 24h; 25 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 364 commits; 7d: 882; 14d: 1089; 28d: 1763; 56d: 5161; Since 2026-08-20: 7,672 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | QUALIFYING | 98% | 98% | 228 -> 16 dirs (98.1% retired toward GHC.* hierarchy) | Finish remaining native-hs/* folds and retire the 279 commit-default/dead flags without breaking the build. |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | ACTIVE | 95% | 92% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Land the WO-P1 zero-/tmp PATH="" unified driver cutover, then delete -dynamic-too. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 98% | 88% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | QUALIFYING | 94% | 80% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Promote iso-w41-01/05 Round-2 winners, then drag exception-catch-unwind, bignum, mvar/stm and unsafe-downcall under 2.0x. |
| .pkg-cas v2 — Distributed CAS, Merkle Sync, SLSA Provenance & Trained Compression | ACTIVE | 90% | 80% | .pkg-cas Slices 14-17 (Merkle proofs, signed tombstone GC, self-healing mirror, SLSA/in-toto provenance, trained-dict compression) + DeclSCC 1,000-module .hie cache | Wire end-to-end signed replica pull + SLSA attestation verification in default driver/ghcd path. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | ACTIVE | 90% | 75% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Push CostCentreStack through the IR/RTS frame path and restore ThunkUpdate so -xc traces and .prof reports are real. |
| Native Codegen & Image Writer Hardening (AArch64 PAC/BTI, s390x VX/TLS, PowerPC64 ELFv2, DWARFv5) | ACTIVE | 85% | 75% | AArch64 S6-8 (PAC/BTI, SVE, chained-fixup GOT) + s390x S8-10 (VX SIMD, FMA, stack-clash, dynamic CFA) + PowerPC64 S11 (ELFv2 PLT/IFUNC/TLS) + image-writer DWARFv5/Universal Mach-O | Complete cross-arch DWARFv5 live-link qualification and add 32-bit ARMv6 NCG (stable-haskell/ghc#198). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 95% | 70% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | ACTIVE | 75% | 60% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc | Bring cabal-install, ghcup and pandoc to green first; simplex-chat and cardano-node need the FFM crypto + networking shims. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 55% | 35% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | UNSTARTED | 0% | 0% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Unstarted: gated on Stackage 9.14, Flagship Apps, and Consolidation stabilization before cutting public distribution channels. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |

Work-breakdown audit: 11 IN_FLIGHT, 4 READY_PARALLEL, 13 DEP_GATED across 12 incomplete tracks.

Capacity and priority: P0 unblockers: 1 slices (1 IN_FLIGHT, 0 READY_PARALLEL); class L 3, M 16, H 4, X 5; ~1670 min total (H/X serialized on build lock).

- ccs-profiling: P2 - 2 slices [M 45m, X 90m]
- zero-io-pkg-cas: P0 - 1 slices [M 30m]
- qual-consolidation: P2 - 2 slices [L 20m, L 15m]
- jvm-performance: P2 - 2 slices [H 90m, H 120m]
- testsuite-pixel: P1 - 3 slices [M 30m, X 120m, M 30m]
- mstg-multibackend: P1 - 3 slices [H 60m, H 90m, M 30m]
- stackage-conformance: P2 - 4 slices [X 90m, X 90m, X 90m, M 45m]
- flagship-apps: P2 - 2 slices [M 90m, M 120m]
- release-distribution: P2 - 4 slices [M 45m, L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- ncg-image-writer-depth: P2 - 2 slices [M 35m, M 45m]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- pkgcas-v2-distributed: P2 - 1 slices [M 30m]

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
- Wave 2 Extensions & Follow-On Features (Idle-Slot Filler — After Wave 1):
  - [UNSTARTED] `.pkg-cas` v2 — Distributed CAS, Merkle Sync, SLSA/in-toto Provenance & Trained-Dict Compression
  - [UNSTARTED] Native Codegen & Binary Image Writer Hardening (`AArch64` PAC/BTI, `s390x` VX/TLS, `PowerPC64` ELFv2 IFUNC, `DWARFv5`)
  - [UNSTARTED] `ghcd` v2 IDE/Debugger & `PureTH + NativeHsCpp` v2 Follow-On Polish
  - [UNSTARTED] Closed-Loop `P2`/`P3` Perf & Testsuite Remediation Queue (`remediation-backlog.json`)


## Recent master Landings

- `761aff7ed` 2026-11-28 07:03 [CAS/IR] dashboard: add 3 new track cards (NCG/ImageWriter Depth, Closed-Loop Remediations, .pkg-cas v2)
- `31eac24f1` 2026-11-28 06:54 [GEN] dashboard: move DONE tracks to bottom and classify unstarted TODOs truthfully
- `93fa7be10` 2026-11-28 06:25 [CAS/IR] Batch 43 Slot 10B (Class M): .pkg-cas Slice 17 - canonical trained-dictionary compression, bomb ceiling, corrupt-stream fuzz
- `51384b393` 2026-11-28 06:24 [PERF] Implement Batch 43 Slot 9B (Class M): native-hs/declscc/ Slice 13 - 1,000-module synthetic Stackage-scale SCC/backpack replay benchmark, .hie type-indexed AST symbol cache + CAS soundness verifier
- `e57503079` 2026-11-28 06:36 [RTS] Implement Batch 44 Slot 6B (Class M): RtsConcTimerFairnessCheck
- `15a986efc` 2026-11-28 06:22 [RTS] Implement Batch 44 Slot 6A (Class M): RtsFfiFunPtrCallbackCheck
- `9b7f5dce6` 2026-11-28 06:22 [GEN] Batch 42 Slot 5A (Class M, P2 Opt): staged-PAP HOF-arg specialization (higher-order-pap S2 remediation)
- `a3480f1f7` 2026-11-28 06:42 [GEN] Batch 43 Slot 3B (Class M): PureTH + CPP Slice 14 - # stringification, blue-paint, pattern splices, Lift dicts (regression+positive+negative triad complete)
- `ef35340fa` 2026-11-28 06:19 [GEN] chore(audit): sync fastRuntime ref counts after WeakChain stress check harvest
- `dfdb1c324` 2026-11-28 06:14 [GEN] Batch 43 Slot 9A (Class M): s390x NCG Slice 10 - stack-clash probes, dynamic CFA expressions, TLS GD/LD relaxation
- `783699c98` 2026-11-28 06:15 [RTS] Implement Batch 43 Slot 6B (Class M): RtsStableNameWeakChainStressCheck
- `2821bf16b` 2026-11-28 06:09 [GEN] Batch 43 Slot 3A (Class M): ghcd Slice 21 - pull diagnostics, range inlay, edit actions, watchpoints, hole candidates (regression+positive+negative triad complete)
- `aa03e8ad4` 2026-11-28 06:09 [CAS/IR] Batch 41 Slot 8B (Class M): image-writer DWARFv5 debug tables — .debug_line/.debug_aranges, Mach-O LC_SYMTAB, ELF .gnu.hash, PE CODEVIEW/.idata
- `d01cf3ee7` 2026-11-28 06:06 [GEN] Batch 43 Slot 10A (Class M): AArch64 NCG Slice 8 - PAC/BTI signing, GNU property notes, chained-fixup GOT stubs
- `b7a1edea4` 2026-11-28 06:08 [CONSOLIDATION] chore(audit): sync flag-sprawl registry after licm-prim-guard and MVar handoff P2 harvest
- `e52b89272` 2026-11-28 06:03 [PERF] Wave 43 (Class M, P2 Remediation): MVar/Fiber handoff fast paths for mvar-pingpong & thread-ring
- `18e64a431` 2026-11-28 06:03 [GEN] Batch 41 Slot 1A (Class M): licm-prim-guard unswitching + outline-join refusal telemetry + P2 wheel-sieve2/bernoulli triad
- `5d6748ed7` 2026-11-28 06:05 [RTS] chore(audit): sync GHC_PINNED_SRC ref count after concurrent/rts P3 triage harvest
- `9fe16f865` 2026-11-28 05:56 [RTS] Batch 41 Slot 4A (Class M, P3 Cluster Remediation): fast-fail JVM-lane C-input links in concurrent/rts triage
- `0806ededa` 2026-11-28 05:53 [CAS/IR] Batch 42 Slot 10B (Class M): .pkg-cas Slice 16 - self-healing mirror fallback, streaming object repair, canonical SLSA/in-toto provenance attestations
- `9e22263ec` 2026-11-28 05:53 [CONSOLIDATION] Batch 42 Slot 9B (Class M): native-hs/declscc Slice 12 - package export/re-export closure fingerprinting + Backpack instantiation hash + parallel SCC schedule determinism
- `bb8a87647` 2026-11-28 05:53 [GEN] Batch 41 Slot 8A (Class M): PowerPC64 NCG Slice 11 — ELFv2 dynamic PLT calls, GD/IE TLS, GNU IFUNC resolvers
- `66a1788a2` 2026-11-28 05:55 [GEN] Batch 41 Slot 5B (Class M, P2 Opt): single-level run dispatch to 24 shards (rb-tree-map remediation)
- `4d52b675f` 2026-11-28 05:50 [GEN] Batch 41 Slot 2B (Class M, P3 Numeric Remediation): reuse bound boot archive on the link lane to drain numeric COMPILE_TIMEOUTs
- `8d533302d` 2026-11-28 05:52 [PERF] perf(rts): bignum-arith-show FreqInlineSize inline-budget splits (P2 remediation)
- `f57b3c8f3` 2026-11-28 05:46 [CONSOLIDATION] Batch 42 Slot 3B (Class M): ghcd Slice 20 - workspace folders, watched invalidation, restartFrame/hover, scc impact
- `e0cd9d6b9` 2026-11-28 05:41 [GEN] Batch 42 Slot 9A (Class M): s390x NCG Slice 9 - vector packed/SIMD, scalar FMA, shared-CIE linking
- `795c3de0b` 2026-11-28 05:42 [PERF] Remediate P2 dmdanal/base/perf compile-timeout regressions (normal/O2/optasm)
- `c7df462ed` 2026-11-28 05:41 [CONSOLIDATION] Batch 42 Slot 10A (Class M): AArch64 NCG Slice 7 - Darwin/ELF TLS, veneer islands, LC_FUNCTION_STARTS
- `ded680d14` 2026-11-28 05:39 [RTS] Implement Batch 42 Slot 6B (Class M): RTS spark/par GC stress check
- `41640071b` 2026-11-28 05:38 [STACKAGE] test(pureth): reconcile seam isolation check with Slot 2B DriverPipeline wiring
- `be547b38f` 2026-11-28 05:29 [PERF] perf(rts): outline STM wake-claim/park-register cold arms under C2 budget
- `926d2d595` 2026-11-28 05:21 [CAS/IR] Batch 41 Slot 10B (Class M): .pkg-cas Slice 15 - remote batch index, signed tombstone GC, invariant audit
- `80fbf8ef8` 2026-11-28 05:16 [GEN] Batch 40 Slot 3B (Class M): PureTH + CPP Slice 13 - radix literals, short-circuit, decl splices
- `97810786f` 2026-11-28 05:13 [CONSOLIDATION] Batch 41 Slot 9B (Class M): native-hs/declscc Slice 11 - incremental .hi interface delta-hash cutoff + .dyn_hi/worker-wrapper stability oracle across Boot-207
- `fad7e46b9` 2026-11-28 05:00 [GEN] Batch 41 Slot 10A (Class M): AArch64 NCG Slice 6 - eh_frame CFA, crypto/SVE, compact-unwind cross-check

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
    ncg-image-writer-depth["NCG & Image Writer Depth (85/75 · P2)"]
    closed-loop-remediation["Closed-Loop Remediations (70/60 · P2)"]
    pkgcas-v2-distributed[".pkg-cas v2 (SLSA/Merkle) (90/80 · P2)"]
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
    done-direct-native-images --> ncg-image-writer-depth
    cas-declscc --> ncg-image-writer-depth
    done-core-jvm-rts --> closed-loop-remediation
    done-perf-provenance-auditor --> closed-loop-remediation
    zero-io-pkg-cas --> pkgcas-v2-distributed
    cas-declscc --> pkgcas-v2-distributed
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class cas-declscc pure-th ghcd-daemon done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class ccs-profiling closed-loop-remediation ghcd-daemon jvm-performance mstg-multibackend ncg-image-writer-depth qual-consolidation stackage-conformance testsuite-pixel zero-io-pkg-cas workC
```


## Estimated Timeline (Gantt)

Est. makespan: 10.9h (done ~2026-11-28 09:06 UTC); total work: 31.6h; effective parallelism: 2.9x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.73x median actual/est over 45 samples (MAE 20.2m); calibrated ETA ~8.0h.

- mstg-multibackend/mb-canon-suite35: -0h25m -> +0h35m on BuildLock-1 [P1 H 60m]
- zero-io-pkg-cas/pkgcas-p1-default: -0h02m -> +0h17m on Local-1 [P0 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-o2-ingest: +0h00m -> +0h19m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: +0h00m -> +0h19m on Local-3 [P1 M 19m (raw 30m · M 0.64x)]
- qual-consolidation/qual-folds: +0h00m -> +0h16m on Local-4 [P2 L 16m (raw 20m · L 0.80x)]
- qual-consolidation/qual-flags: +0h00m -> +0h12m on Local-5 [P2 L 12m (raw 15m · L 0.80x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h26m on Local-6 [P2 M 26m (raw 40m · M 0.64x)]
- stackage-conformance/stackage-w5a-core-text: +0h00m -> +3h07m on Remote-1 [P2 X 187m (raw 90m · X 2.08x)] [critical]
- testsuite-pixel/pixel-graal-opt-o2: +0h00m -> +4h09m on Remote-2 [P1 X 249m (raw 120m · X 2.08x)]
- ncg-image-writer-depth/ncg-cross-e2e-link: +0h12m -> +0h34m on Local-5 [P2 M 22m (raw 35m · M 0.64x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h16m -> +0h38m on Local-4 [P2 M 22m (raw 35m · M 0.64x)]
- ccs-profiling/ccs-prof-frame-wire: +0h19m -> +0h48m on Local-1 [P2 M 29m (raw 45m · M 0.64x)]
- ncg-image-writer-depth/ncg-armv6-32bit: +0h19m -> +0h48m on Local-2 [P2 M 29m (raw 45m · M 0.64x)]
- pkgcas-v2-distributed/pkgcas-v2-remote-e2e: +0h19m -> +0h38m on Local-3 [P2 M 19m (raw 30m · M 0.64x)]
- jvm-performance/perf-w41-promo: -1h26m -> +0h05m on BuildLock-1 [P2 H 90m]
- mstg-multibackend/mb-canon-nofib114: +2h30m -> +4h00m on BuildLock-1 [P1 H 90m]
- stackage-conformance/stackage-w5b-aeson-net: +3h07m -> +6h14m on Remote-1 [P2 X 187m (raw 90m · X 2.08x)] [critical]
- jvm-performance/perf-tier5: +4h00m -> +6h00m on BuildLock-1 [P2 H 120m]
- mstg-multibackend/mb-dotnet: +4h00m -> +4h19m on Local-1 [P1 M 19m (raw 30m · M 0.64x)]
- ccs-profiling/ccs-prof-ways-matrix: +4h09m -> +7h16m on Remote-2 [P2 X 187m (raw 90m · X 2.08x)]
- flagship-apps/flag-cardano: +4h19m -> +5h36m on Local-1 [P2 M 77m (raw 120m · M 0.64x)]
- flagship-apps/flag-simplex: +4h19m -> +5h17m on Local-2 [P2 M 58m (raw 90m · M 0.64x)]
- stackage-conformance/stackage-w6-full-diff: +6h14m -> +9h21m on Remote-1 [P2 X 187m (raw 90m · X 2.08x)] [critical]
- stackage-conformance/stackage-pixel-report: +9h21m -> +9h50m on Local-1 [P2 M 29m (raw 45m · M 0.64x)] [critical]
- release-distribution/dist-relocatable-archives: +9h50m -> +10h19m on Local-1 [P2 M 29m (raw 45m · M 0.64x)] [critical]
- release-distribution/dist-deb-rpm-repos: +10h19m -> +10h57m on Local-1 [P2 M 38m (raw 60m · M 0.64x)] [critical]
- release-distribution/dist-windows-macos-installers: +10h19m -> +10h57m on Local-2 [P2 M 38m (raw 60m · M 0.64x)] [critical]
- release-distribution/dist-ghcup-channel: +10h19m -> +10h39m on Local-3 [P2 L 20m (raw 25m · L 0.80x)]

## Recent master Landings

- `761aff7ed` 2026-11-28 07:03 [CAS/IR] dashboard: add 3 new track cards (NCG/ImageWriter Depth, Closed-Loop Remediations, .pkg-cas v2)
- `31eac24f1` 2026-11-28 06:54 [GEN] dashboard: move DONE tracks to bottom and classify unstarted TODOs truthfully
- `93fa7be10` 2026-11-28 06:25 [CAS/IR] Batch 43 Slot 10B (Class M): .pkg-cas Slice 17 - canonical trained-dictionary compression, bomb ceiling, corrupt-stream fuzz
- `51384b393` 2026-11-28 06:24 [PERF] Implement Batch 43 Slot 9B (Class M): native-hs/declscc/ Slice 13 - 1,000-module synthetic Stackage-scale SCC/backpack replay benchmark, .hie type-indexed AST symbol cache + CAS soundness verifier
- `e57503079` 2026-11-28 06:36 [RTS] Implement Batch 44 Slot 6B (Class M): RtsConcTimerFairnessCheck
- `15a986efc` 2026-11-28 06:22 [RTS] Implement Batch 44 Slot 6A (Class M): RtsFfiFunPtrCallbackCheck
- `9b7f5dce6` 2026-11-28 06:22 [GEN] Batch 42 Slot 5A (Class M, P2 Opt): staged-PAP HOF-arg specialization (higher-order-pap S2 remediation)
- `a3480f1f7` 2026-11-28 06:42 [GEN] Batch 43 Slot 3B (Class M): PureTH + CPP Slice 14 - # stringification, blue-paint, pattern splices, Lift dicts (regression+positive+negative triad complete)
- `ef35340fa` 2026-11-28 06:19 [GEN] chore(audit): sync fastRuntime ref counts after WeakChain stress check harvest
- `dfdb1c324` 2026-11-28 06:14 [GEN] Batch 43 Slot 9A (Class M): s390x NCG Slice 10 - stack-clash probes, dynamic CFA expressions, TLS GD/LD relaxation
- `783699c98` 2026-11-28 06:15 [RTS] Implement Batch 43 Slot 6B (Class M): RtsStableNameWeakChainStressCheck
- `2821bf16b` 2026-11-28 06:09 [GEN] Batch 43 Slot 3A (Class M): ghcd Slice 21 - pull diagnostics, range inlay, edit actions, watchpoints, hole candidates (regression+positive+negative triad complete)
- `aa03e8ad4` 2026-11-28 06:09 [CAS/IR] Batch 41 Slot 8B (Class M): image-writer DWARFv5 debug tables — .debug_line/.debug_aranges, Mach-O LC_SYMTAB, ELF .gnu.hash, PE CODEVIEW/.idata
- `d01cf3ee7` 2026-11-28 06:06 [GEN] Batch 43 Slot 10A (Class M): AArch64 NCG Slice 8 - PAC/BTI signing, GNU property notes, chained-fixup GOT stubs
- `b7a1edea4` 2026-11-28 06:08 [CONSOLIDATION] chore(audit): sync flag-sprawl registry after licm-prim-guard and MVar handoff P2 harvest
- `e52b89272` 2026-11-28 06:03 [PERF] Wave 43 (Class M, P2 Remediation): MVar/Fiber handoff fast paths for mvar-pingpong & thread-ring
- `18e64a431` 2026-11-28 06:03 [GEN] Batch 41 Slot 1A (Class M): licm-prim-guard unswitching + outline-join refusal telemetry + P2 wheel-sieve2/bernoulli triad
- `5d6748ed7` 2026-11-28 06:05 [RTS] chore(audit): sync GHC_PINNED_SRC ref count after concurrent/rts P3 triage harvest
- `9fe16f865` 2026-11-28 05:56 [RTS] Batch 41 Slot 4A (Class M, P3 Cluster Remediation): fast-fail JVM-lane C-input links in concurrent/rts triage
- `0806ededa` 2026-11-28 05:53 [CAS/IR] Batch 42 Slot 10B (Class M): .pkg-cas Slice 16 - self-healing mirror fallback, streaming object repair, canonical SLSA/in-toto provenance attestations
- `9e22263ec` 2026-11-28 05:53 [CONSOLIDATION] Batch 42 Slot 9B (Class M): native-hs/declscc Slice 12 - package export/re-export closure fingerprinting + Backpack instantiation hash + parallel SCC schedule determinism
- `bb8a87647` 2026-11-28 05:53 [GEN] Batch 41 Slot 8A (Class M): PowerPC64 NCG Slice 11 — ELFv2 dynamic PLT calls, GD/IE TLS, GNU IFUNC resolvers
- `66a1788a2` 2026-11-28 05:55 [GEN] Batch 41 Slot 5B (Class M, P2 Opt): single-level run dispatch to 24 shards (rb-tree-map remediation)
- `4d52b675f` 2026-11-28 05:50 [GEN] Batch 41 Slot 2B (Class M, P3 Numeric Remediation): reuse bound boot archive on the link lane to drain numeric COMPILE_TIMEOUTs
- `8d533302d` 2026-11-28 05:52 [PERF] perf(rts): bignum-arith-show FreqInlineSize inline-budget splits (P2 remediation)
- `f57b3c8f3` 2026-11-28 05:46 [CONSOLIDATION] Batch 42 Slot 3B (Class M): ghcd Slice 20 - workspace folders, watched invalidation, restartFrame/hover, scc impact
- `e0cd9d6b9` 2026-11-28 05:41 [GEN] Batch 42 Slot 9A (Class M): s390x NCG Slice 9 - vector packed/SIMD, scalar FMA, shared-CIE linking
- `795c3de0b` 2026-11-28 05:42 [PERF] Remediate P2 dmdanal/base/perf compile-timeout regressions (normal/O2/optasm)
- `c7df462ed` 2026-11-28 05:41 [CONSOLIDATION] Batch 42 Slot 10A (Class M): AArch64 NCG Slice 7 - Darwin/ELF TLS, veneer islands, LC_FUNCTION_STARTS
- `ded680d14` 2026-11-28 05:39 [RTS] Implement Batch 42 Slot 6B (Class M): RTS spark/par GC stress check
- `41640071b` 2026-11-28 05:38 [STACKAGE] test(pureth): reconcile seam isolation check with Slot 2B DriverPipeline wiring
- `be547b38f` 2026-11-28 05:29 [PERF] perf(rts): outline STM wake-claim/park-register cold arms under C2 budget
- `926d2d595` 2026-11-28 05:21 [CAS/IR] Batch 41 Slot 10B (Class M): .pkg-cas Slice 15 - remote batch index, signed tombstone GC, invariant audit
- `80fbf8ef8` 2026-11-28 05:16 [GEN] Batch 40 Slot 3B (Class M): PureTH + CPP Slice 13 - radix literals, short-circuit, decl splices
- `97810786f` 2026-11-28 05:13 [CONSOLIDATION] Batch 41 Slot 9B (Class M): native-hs/declscc Slice 11 - incremental .hi interface delta-hash cutoff + .dyn_hi/worker-wrapper stability oracle across Boot-207
- `fad7e46b9` 2026-11-28 05:00 [GEN] Batch 41 Slot 10A (Class M): AArch64 NCG Slice 6 - eh_frame CFA, crypto/SVE, compact-unwind cross-check

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - angerman         63100   0.0  0.0 435450032   2912   ??  SN    6:44AM   0:47.73 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-4.lan: active - angerman         18214   0.0  0.7 435300608 125728   ??  SN   11:17AM   2:36.29 /Library/Developer/CommandLineTools/Libr
- aarch64-darwin-5.lan: idle - reachable, queue idle
