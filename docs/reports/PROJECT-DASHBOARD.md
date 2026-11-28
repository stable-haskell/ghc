# GHC-JVM Project Dashboard

HEAD `268114566` - master - Generated 2026-11-28 11:05 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 12 dirs (100.0% retired)
- TODO: 144 / 178 (80.9% [x]); flags: 124 permanent, 257 slated for retirement
- Fleet: 318 commits / 24h; 25 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 318 commits; 7d: 1001; 14d: 1208; 28d: 1882; 56d: 5280; Since 2026-08-20: 7,791 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 97% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 92% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Execute the exact same canonical .hs sources across all 35 suite + NoFib cells per INV-TEST-004 to un-quarantine PERF-DASHBOARD columns. |
| .pkg-cas v2 — Distributed CAS, Merkle Sync, SLSA Provenance & Trained Compression | ACTIVE | 90% | 80% | .pkg-cas Slices 14-17 (Merkle proofs, signed tombstone GC, self-healing mirror, SLSA/in-toto provenance, trained-dict compression) + DeclSCC 1,000-module .hie cache | Wire end-to-end signed replica pull + SLSA attestation verification in default driver/ghcd path. |
| Native Codegen & Image Writer Hardening (AArch64 PAC/BTI, s390x VX/TLS, PowerPC64 ELFv2, DWARFv5) | ACTIVE | 85% | 75% | AArch64 S6-8 (PAC/BTI, SVE, chained-fixup GOT) + s390x S8-10 (VX SIMD, FMA, stack-clash, dynamic CFA) + PowerPC64 S11 (ELFv2 PLT/IFUNC/TLS) + image-writer DWARFv5/Universal Mach-O | Complete cross-arch DWARFv5 live-link qualification and add 32-bit ARMv6 NCG (stable-haskell/ghc#198). |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | UNSTARTED | 0% | 0% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Unstarted: gated on Stackage 9.14, Flagship Apps, and Consolidation stabilization before cutting public distribution channels. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes + 381 flag-sprawl registry verified across 51 tests + audit --check. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | DONE | 100% | 100% | 1.18x warm 35/35 Temurin (14/35 <1.0x, 25/35 <2.0x) - NoFib 5.91x | Complete: perf-tier5 and perf-w41-promo landed and verified (18300eef6, 3c62da1cf). |
| End-to-End Flagship Applications (cabal-install, ghcup, pandoc, simplex-chat, cardano-node, alex, happy, hscolour, ShellCheck) | DONE | 100% | 100% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | None -- flag-final-signoff complete: both --check modes green (5/5 + 4/4 MATCH), final-signoff + simplex-live + cardano-live triads green. |
| Core JVM Compiler, RTS, Explicit Stack, STM/Async, Weak/Ephemerons, and FFM (Goals 0000-0035) | DONE | 100% | 100% | Zero-Python jvm-unknown-java25-ghc + 207/207 boot-archive + full RTS/FFM stack | Complete. |
| Resumable, Losslessly Round-Trippable Compiler IRs (Core | STG | USTG | MSTG | Cmm | Bitcode) | DONE | 100% | 100% | 362/362 checks green (5089a57de), dual binary/S-expr codecs, <2ms pass bisector | Complete. |
| Pure-Haskell LLVM Binary Bitcode (.bc, Zero .ll) + Zero-Cast Prototypes and Post-TNTC GOT | DONE | 100% | 100% | 6.06x smaller .bc vs .ll, 0 ptrtoint/inttoptr casts, LLVM 21 verified, <0.5ms GOT hot-swap | Complete. |
| Direct Native Binary and Image Emission (Mach-O / ELF64 / PE32+ / ELF32 — Zero .S/.o/as/ld) | DONE | 100% | 100% | 120 verified binaries across 6 OS/ISA targets (arm64/x86_64/rv64/armv7a) + CAS CodeAtoms | Complete. |
| Self-Describing ArtifactABI Stamps and Cross-Rebuild Product Reuse (--reuse-abi / --regen-codegen) | DONE | 100% | 100% | 2,368/2,368 assertions green across Abi.java + 262 boot modules (0/207 boot recompile) | Complete. |
| Zero-Table WasmGC JavaScriptFFI (externref) and Unified Managed Host-VM FFI (ADR 0032) | DONE | 100% | 100% | JSFFI 623/623 + 749/749 (Node 24 V8/Wasmtime 47) + HostVmFfi 518/518 (JVM/.NET/JS) | Complete. |
| Perf Dashboard Anomaly Auditor (A1-A7), CompilerEpoch Re-Eval, and INV-TEST-004 Provenance Gate | DONE | 100% | 100% | Cryptographic .hs SHA-256 + 2-seed execution canary + 0 stale CompilerEpoch entries | Complete. |
| Sanitized Multi-Agent Transcript Archiver (Google Drive My Drive/jvm-ghc-agent-logs/, Zero Git Blobs) | DONE | 100% | 100% | 6,217+ jvm-ghc sessions (15.5 GB -> 2.4 GB .zst), secret-scrubbed, automated 2h sync | Complete. |

Work-breakdown audit: 8 IN_FLIGHT, 2 READY_PARALLEL, 4 DEP_GATED across 7 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 1, M 10, H 1, X 2; ~705 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 2 slices [H 90m, M 30m]
- stackage-conformance: P2 - 2 slices [X 90m, X 90m]
- release-distribution: P2 - 4 slices [M 45m, L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- ncg-image-writer-depth: P2 - 2 slices [M 35m, M 45m]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- pkgcas-v2-distributed: P2 - 1 slices [M 30m]

## Open & Distant TODOs (UNSTARTED)

29 unchecked items in TODO.md, tracked as UNSTARTED.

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
  - [UNSTARTED] 100% Bit-for-Bit Reproducible Builds Across `-jN` Threads (Eliminate `UniqSupply`-Split Non-Determinism)
- Wave 2 Extensions & Follow-On Features (Idle-Slot Filler — After Wave 1):
  - [UNSTARTED] `.pkg-cas` v2 — Distributed CAS, Merkle Sync, SLSA/in-toto Provenance & Trained-Dict Compression
  - [UNSTARTED] Native Codegen & Binary Image Writer Hardening (`AArch64` PAC/BTI, `s390x` VX/TLS, `PowerPC64` ELFv2 IFUNC, `DWARFv5`)
  - [UNSTARTED] `ghcd` v2 IDE/Debugger & `PureTH + NativeHsCpp` v2 Follow-On Polish
  - [UNSTARTED] Closed-Loop `P2`/`P3` Perf & Testsuite Remediation Queue (`remediation-backlog.json`)


## Recent master Landings

- `268114566` 2026-11-28 19:55 [PIXEL] Slot 9 (testsuite-pixel): finish BootArchive/DriverPipeline link-lane validation speedup + manifest canonicalization + typecheck timeout triad
- `bca5e004b` 2026-11-28 19:49 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): expose hidden boot deps, implicit libraries, total resume glob + triad
- `2c4c8df64` 2026-11-28 20:01 [GEN] dashboard: harvest slot2 th/ pruning-collapse fix (9bad2af8e) + fix native-dir/sprawl pins
- `9bad2af8e` 2026-11-28 19:44 [PIXEL] Slot 2 (testsuite-pixel, P1/P3): remediate th/ link-lane pruning collapse + triad
- `4fc72835d` 2026-11-28 19:49 [PERF] dashboard: harvest Batch 58 (validator/compiler perf + Stackage CBOR + bitops + shlex)
- `34fd95615` 2026-11-28 19:19 [PERF] Slot 10 (testsuite-pixel, P3/Wave-1): shell-aware hc tokenization fixes rename O2 FAIL:COMPILE + triad
- `80106a0da` 2026-11-28 19:28 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native Word bit-count/byteswap parity + triad
- `02fb6c195` 2026-11-28 19:19 [PIXEL] Slot 5 (testsuite-pixel, P1/P3): cut cold compiler latency via parallel module pipeline + triad
- `b0dc217e2` 2026-11-28 19:01 [PIXEL] Slot 3 (testsuite-pixel, P1/P3): eliminate validator[full] 122s structural cold-link bottleneck
- `42520b872` 2026-11-28 19:02 [PERF] Slot 1 (stackage-conformance, P1/Wave-1): fix CBOR 8-byte high-bit-set uint64 + triad
- `264cd5889` 2026-11-28 18:56 [GEN] dashboard: harvest slot7 Direct Native Word/Int64 parity (6f9f3cb48)
- `78f473602` 2026-11-28 18:47 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native Word-lane arithmetic + conversions parity + triad
- `d05a06d3d` 2026-11-28 18:51 [PIXEL] dashboard: harvest Batch 57 (qual-consolidation 100/100 DONE + Stackage W5A/W6 + 3 pixel clusters)
- `1e8089928` 2026-11-28 18:44 [PERF] Slot 10 (testsuite-pixel, P3/Wave-1): keep frontend rebuild on the -rtsopts linkage + triad
- `393466e8e` 2026-11-28 18:34 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): fix suite TH link flags + literate unlit pin + triad
- `9a7cf5723` 2026-11-28 18:29 [PIXEL] Slot 5 (testsuite-pixel, P1): remediate driver/ & module/ -O2 failures in wrapper/exec route + triad
- `f55777f83` 2026-11-28 18:07 [PERF] Slot 3 (qual-consolidation, P2/Wave-1): close qual-consolidation (qual-folds + qual-flags sign-off)
- `9952e2cc0` 2026-11-28 18:31 [PIXEL] Slot 2 (testsuite-pixel, P3): finish codeGen/should_run -O2 Devirt/Specialize remediation + triad
- `6beccb9eb` 2026-11-28 18:13 [PERF] Slot 1 (stackage-conformance, P1/Wave-1): live Wave-6 differential fixes + triad
- `4ba301a86` 2026-11-28 18:36 [GEN] chore(dashboard): set flagship-apps priority=DONE and refresh dashboards (102 samples)
- `d285a55b5` 2026-11-28 17:59 [PERF] dashboard: harvest Batch 56 (flagship-apps 100/100 DONE + Graal optasm + 5 Wave-1 slices)
- `bea4e04e1` 2026-11-28 17:14 [PIXEL] Slot 10 (testsuite-pixel, P1): remediate parser/rename -O2 literate failures + triad
- `60b2201a6` 2026-11-28 17:24 [PIXEL] Slot 9 (testsuite-pixel, P1): honor upstream req_profiling in matrix + triad
- `9ddbf0c20` 2026-11-28 17:22 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native + WasmGC variable-shift parity + triad
- `82bd19d0e` 2026-11-28 17:14 [STACKAGE] fix(stackage): stop enabling other-extensions as global -X flags
- `6f4c553c7` 2026-11-28 17:05 [PIXEL] testsuite-pixel: ingest Graal optasm (-O1) run into normal matrix and remediation backlog
- `771a89612` 2026-11-28 17:02 [PERF] Slot 3 (qual-consolidation, P2/Wave-1): final push — frontend-tools stays, zero safe retirements + triad
- `a1403a53c` 2026-11-28 17:03 [STACKAGE] flag-final-signoff: --check verification for eco_cabal_install + eco_pandoc
- `a285ee726` 2026-11-28 16:55 [PIXEL] dashboard: record slot9 pixel indexed-types -O2 remediation (379dd2972)
- `379dd2972` 2026-11-28 16:46 [PIXEL] Finish indexed-types/typecheck -O2 verbosity-default remediation + triad (testsuite-pixel Slot 9)
- `ebfa7fbb6` 2026-11-28 16:49 [PIXEL] dashboard: record Batch 54/55 pixel, graal-o2, qual-folds-s7, stackage-w5a, wasmgc
- `31c634463` 2026-11-28 16:25 [PIXEL] testsuite-pixel: ingest Graal -O2 run into normal matrix and remediation backlog
- `4b86aaba1` 2026-11-28 16:48 [STACKAGE] fix(stackage): wire --target-ghc none TargetProbe into suite runners + triad
- `6c03fd700` 2026-11-28 15:43 [PIXEL] Slot 10 (testsuite-pixel, P1): lift pkg-cas document JSON depth cap past real JSTG + triad
- `71e572155` 2026-11-28 14:11 [PIXEL] Slot 10 (testsuite-pixel, P1): classify JVM-lane Backpack refusals as BLOCKED:UNSUPPORTED_BACKPACK + triad
- `064505ed9` 2026-11-28 15:59 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): qualify & harden check-wasmgc-writer end-to-end with Tier-3/4 primops

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (100/100)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (100/100)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (100/100)"]
    qual-consolidation["Island + Flag Consolidation (100/100 · P2)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (100/100)"]
    testsuite-pixel["Pixel Matrix (10,796) (99/99 · P1)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (99/92 · P1)"]
    stackage-conformance["Stackage 9.14 Campaign (99/97 · P2)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (100/100)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-apps done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver doneC
    class ccs-profiling closed-loop-remediation jvm-performance mstg-multibackend ncg-image-writer-depth stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 2.6h (done ~2026-11-28 13:44 UTC); total work: 9.6h; effective parallelism: 3.6x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.75x median actual/est over 117 samples (MAE 20.8m); calibrated ETA ~2.0h.

- mstg-multibackend/mb-canon-nofib114: -0h16m -> +1h14m on BuildLock-1 [P1 H 90m]
- testsuite-pixel/pixel-triage: -0h16m -> +0h06m on Local-1 [P1 M 22m (raw 30m · M 0.72x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h29m on Local-2 [P2 M 29m (raw 40m · M 0.72x)]
- ncg-image-writer-depth/ncg-cross-e2e-link: +0h00m -> +0h25m on Local-3 [P2 M 25m (raw 35m · M 0.72x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h25m on Local-4 [P2 M 25m (raw 35m · M 0.72x)]
- ncg-image-writer-depth/ncg-armv6-32bit: +0h00m -> +0h33m on Local-5 [P2 M 33m (raw 45m · M 0.72x)]
- pkgcas-v2-distributed/pkgcas-v2-remote-e2e: +0h00m -> +0h22m on Local-6 [P2 M 22m (raw 30m · M 0.72x)]
- stackage-conformance/stackage-w5a-core-text: -0h16m -> +1h06m on Remote-1 [P2 X 82m (raw 90m · X 0.91x)] [critical]
- stackage-conformance/stackage-w6-full-diff: -0h16m -> +1h06m on Remote-2 [P2 X 82m (raw 90m · X 0.91x)] [critical]
- release-distribution/dist-relocatable-archives: +1h22m -> +1h55m on Local-1 [P2 M 33m (raw 45m · M 0.72x)] [critical]
- mstg-multibackend/mb-dotnet: -0h16m -> +0h06m on Local-2 [P1 M 22m (raw 30m · M 0.72x)]
- release-distribution/dist-deb-rpm-repos: +1h55m -> +2h39m on Local-1 [P2 M 44m (raw 60m · M 0.72x)] [critical]
- release-distribution/dist-windows-macos-installers: +1h55m -> +2h39m on Local-2 [P2 M 44m (raw 60m · M 0.72x)] [critical]
- release-distribution/dist-ghcup-channel: +1h55m -> +2h16m on Local-3 [P2 L 21m (raw 25m · L 0.85x)]

## Recent master Landings

- `268114566` 2026-11-28 19:55 [PIXEL] Slot 9 (testsuite-pixel): finish BootArchive/DriverPipeline link-lane validation speedup + manifest canonicalization + typecheck timeout triad
- `bca5e004b` 2026-11-28 19:49 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): expose hidden boot deps, implicit libraries, total resume glob + triad
- `2c4c8df64` 2026-11-28 20:01 [GEN] dashboard: harvest slot2 th/ pruning-collapse fix (9bad2af8e) + fix native-dir/sprawl pins
- `9bad2af8e` 2026-11-28 19:44 [PIXEL] Slot 2 (testsuite-pixel, P1/P3): remediate th/ link-lane pruning collapse + triad
- `4fc72835d` 2026-11-28 19:49 [PERF] dashboard: harvest Batch 58 (validator/compiler perf + Stackage CBOR + bitops + shlex)
- `34fd95615` 2026-11-28 19:19 [PERF] Slot 10 (testsuite-pixel, P3/Wave-1): shell-aware hc tokenization fixes rename O2 FAIL:COMPILE + triad
- `80106a0da` 2026-11-28 19:28 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native Word bit-count/byteswap parity + triad
- `02fb6c195` 2026-11-28 19:19 [PIXEL] Slot 5 (testsuite-pixel, P1/P3): cut cold compiler latency via parallel module pipeline + triad
- `b0dc217e2` 2026-11-28 19:01 [PIXEL] Slot 3 (testsuite-pixel, P1/P3): eliminate validator[full] 122s structural cold-link bottleneck
- `42520b872` 2026-11-28 19:02 [PERF] Slot 1 (stackage-conformance, P1/Wave-1): fix CBOR 8-byte high-bit-set uint64 + triad
- `264cd5889` 2026-11-28 18:56 [GEN] dashboard: harvest slot7 Direct Native Word/Int64 parity (6f9f3cb48)
- `78f473602` 2026-11-28 18:47 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native Word-lane arithmetic + conversions parity + triad
- `d05a06d3d` 2026-11-28 18:51 [PIXEL] dashboard: harvest Batch 57 (qual-consolidation 100/100 DONE + Stackage W5A/W6 + 3 pixel clusters)
- `1e8089928` 2026-11-28 18:44 [PERF] Slot 10 (testsuite-pixel, P3/Wave-1): keep frontend rebuild on the -rtsopts linkage + triad
- `393466e8e` 2026-11-28 18:34 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): fix suite TH link flags + literate unlit pin + triad
- `9a7cf5723` 2026-11-28 18:29 [PIXEL] Slot 5 (testsuite-pixel, P1): remediate driver/ & module/ -O2 failures in wrapper/exec route + triad
- `f55777f83` 2026-11-28 18:07 [PERF] Slot 3 (qual-consolidation, P2/Wave-1): close qual-consolidation (qual-folds + qual-flags sign-off)
- `9952e2cc0` 2026-11-28 18:31 [PIXEL] Slot 2 (testsuite-pixel, P3): finish codeGen/should_run -O2 Devirt/Specialize remediation + triad
- `6beccb9eb` 2026-11-28 18:13 [PERF] Slot 1 (stackage-conformance, P1/Wave-1): live Wave-6 differential fixes + triad
- `4ba301a86` 2026-11-28 18:36 [GEN] chore(dashboard): set flagship-apps priority=DONE and refresh dashboards (102 samples)
- `d285a55b5` 2026-11-28 17:59 [PERF] dashboard: harvest Batch 56 (flagship-apps 100/100 DONE + Graal optasm + 5 Wave-1 slices)
- `bea4e04e1` 2026-11-28 17:14 [PIXEL] Slot 10 (testsuite-pixel, P1): remediate parser/rename -O2 literate failures + triad
- `60b2201a6` 2026-11-28 17:24 [PIXEL] Slot 9 (testsuite-pixel, P1): honor upstream req_profiling in matrix + triad
- `9ddbf0c20` 2026-11-28 17:22 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): Direct Native + WasmGC variable-shift parity + triad
- `82bd19d0e` 2026-11-28 17:14 [STACKAGE] fix(stackage): stop enabling other-extensions as global -X flags
- `6f4c553c7` 2026-11-28 17:05 [PIXEL] testsuite-pixel: ingest Graal optasm (-O1) run into normal matrix and remediation backlog
- `771a89612` 2026-11-28 17:02 [PERF] Slot 3 (qual-consolidation, P2/Wave-1): final push — frontend-tools stays, zero safe retirements + triad
- `a1403a53c` 2026-11-28 17:03 [STACKAGE] flag-final-signoff: --check verification for eco_cabal_install + eco_pandoc
- `a285ee726` 2026-11-28 16:55 [PIXEL] dashboard: record slot9 pixel indexed-types -O2 remediation (379dd2972)
- `379dd2972` 2026-11-28 16:46 [PIXEL] Finish indexed-types/typecheck -O2 verbosity-default remediation + triad (testsuite-pixel Slot 9)
- `ebfa7fbb6` 2026-11-28 16:49 [PIXEL] dashboard: record Batch 54/55 pixel, graal-o2, qual-folds-s7, stackage-w5a, wasmgc
- `31c634463` 2026-11-28 16:25 [PIXEL] testsuite-pixel: ingest Graal -O2 run into normal matrix and remediation backlog
- `4b86aaba1` 2026-11-28 16:48 [STACKAGE] fix(stackage): wire --target-ghc none TargetProbe into suite runners + triad
- `6c03fd700` 2026-11-28 15:43 [PIXEL] Slot 10 (testsuite-pixel, P1): lift pkg-cas document JSON depth cap past real JSTG + triad
- `71e572155` 2026-11-28 14:11 [PIXEL] Slot 10 (testsuite-pixel, P1): classify JVM-lane Backpack refusals as BLOCKED:UNSUPPORTED_BACKPACK + triad
- `064505ed9` 2026-11-28 15:59 [PERF] Slot 7 (mstg-multibackend, P1/Wave-1): qualify & harden check-wasmgc-writer end-to-end with Tier-3/4 primops

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - -B scripts/run_nofib.py --speed slow --jvm temurin --forks 2 --warmup-forks 1 --out /private/tmp/pixel-runs/nofib-slow-t
- aarch64-darwin-4.lan: active - jvm-temurin-normal-b56-j8: 7,159/10,796 (66.3%)
- aarch64-darwin-5.lan: idle - reachable, queue idle
