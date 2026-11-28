# GHC-JVM Project Dashboard

HEAD `fe56251eb` - master - Generated 2026-11-28 17:36 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.18x vs ghc -O2 (14/35 < 1.0x, 25/35 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Island consolidation: 228 -> 12 dirs (100.0% retired)
- TODO: 148 / 180 (82.2% [x]); flags: 126 permanent, 257 slated for retirement
- Fleet: 287 commits / 24h; 26 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 287 commits; 7d: 1002; 14d: 1258; 28d: 1845; 56d: 5344; Since 2026-08-20: 7,877 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 97% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 96% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Close remaining mb-dotnet (.NET 10 full 35/35 + NoFib-114 live parity; collatz $wgo$fiber CLR StackOverflow next) |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | ACTIVE | 25% | 25% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Unstarted: gated on Stackage 9.14, Flagship Apps, and Consolidation stabilization before cutting public distribution channels. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes + 381 flag-sprawl registry verified across 51 tests + audit --check. |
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
| Native Codegen & Image Writer Hardening (AArch64 PAC/BTI, s390x VX/TLS, PowerPC64 ELFv2, DWARFv5) | DONE | 100% | 100% | AArch64 S6-8 (PAC/BTI, SVE, chained-fixup GOT) + s390x S8-10 (VX SIMD, FMA, stack-clash, dynamic CFA) + PowerPC64 S11 (ELFv2 PLT/IFUNC/TLS) + image-writer DWARFv5/Universal Mach-O |  |
| .pkg-cas v2 — Distributed CAS, Merkle Sync, SLSA Provenance & Trained Compression | DONE | 100% | 100% | .pkg-cas Slices 14-17 (Merkle proofs, signed tombstone GC, self-healing mirror, SLSA/in-toto provenance, trained-dict compression) + DeclSCC 1,000-module .hie cache |  |

Work-breakdown audit: 6 IN_FLIGHT, 3 READY_PARALLEL, 0 DEP_GATED across 5 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 1, M 6, H 0, X 2; ~460 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 1 slices [M 30m]
- stackage-conformance: P2 - 2 slices [X 90m, X 90m]
- release-distribution: P2 - 3 slices [L 25m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]

## Open & Distant TODOs (UNSTARTED)

27 unchecked items in TODO.md, tracked as UNSTARTED.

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

- `fe56251eb` 2026-11-29 02:21 [PERF] Batch 68 Slot 12 (stackage-conformance): Wave-6 differential package test-suite execution
- `b27c71f06` 2026-11-29 02:07 [MULTIBACKEND] Batch 67 Slot 10 (User-Promoted #1 + NCG/LLVM): bit-for-bit reproducible -jN objects, archives and native/LLVM links
- `82c60ade3` 2026-11-29 02:14 [GEN] Batch 68 Slot 9: extend tier5 with lsm-sorted-run-merge + huffman-codec-roundtrip
- `6d08558ea` 2026-11-29 02:16 [STACKAGE] dist(ghcup-channel): verified ghcup YAML metadata channel for relocatable archives
- `3344562e1` 2026-11-29 02:07 [GEN] dashboard: calibrate 5 Batch 67 slices & promote ncg-image-writer-depth to DONE
- `889cfd3b1` 2026-11-29 01:53 [GEN] Slot 7 (ncg-cross-e2e-link): cross-arch DWARFv5/ELF live link and unwind verification
- `3dca184a2` 2026-11-29 01:38 [PIXEL] Batch 67 Slot 12 (User-Promoted #3): cross-compiler runtests.py target wrapper for QEMU/cross-arch and variant matrix
- `7007ea076` 2026-11-29 01:45 [STACKAGE] Batch 67 Slot 9 (User-Promoted #1 + Stackage): deterministic -jN multi-module/boot/package builds
- `75b8f2c15` 2026-11-29 01:38 [PIXEL] testsuite-pixel: align Backpack lane refusal signal across drivers
- `1735100bb` 2026-11-29 01:48 [PERF] Slot 1 (stackage-conformance, W6 Wave-5): CBOR float bridge + live corpus + triad
- `d9a01ffdd` 2026-11-29 01:27 [PERF] dashboard: calibrate Batch 66 slices & close mb-canon-nofib114 / dist-relocatable-archives
- `3aa7c3868` 2026-11-29 01:26 [PERF] mb-canon-nofib114: port ToolchainReportTests both-worlds dotnet contract
- `313c69786` 2026-11-29 01:09 [PERF] mb-canon-nofib114: fix addIntC#/subIntC# pair order, promote thunk-sieve to live parity
- `fe651a3ea` 2026-11-28 23:47 [PERF] mb-canon-nofib114: representative NoFib-114 live parity on llvm-pb + campaign filter
- `9837d4177` 2026-11-29 00:56 [GEN] Batch 66 Slot 12 (User-Promoted #2): unzip-and-run relocatable archives
- `e0ac6fcfd` 2026-11-29 01:14 [GEN] Slot 10 (reproducible -jN driver): single-emission target finalization + driver triad
- `9e83ac75a` 2026-11-29 00:25 [GEN] Fix ghc_jvm installed-prefix crash outside git checkouts
- `44a69ab68` 2026-11-29 00:40 [MULTIBACKEND] Slot 4 (mstg-multibackend): unblock and land .NET 10 CLR handle slice
- `b517ddc52` 2026-11-29 00:38 [PERF] Slot 3 (testsuite-pixel, P1/Wave-1): hoist ResultWrappedTmcPass setup + typecheck/codeGen -O2 triad
- `452887681` 2026-11-29 00:47 [CAS/IR] dashboard: calibrate Batch 65 & promote pkgcas-v2-distributed to DONE
- `13beb3eec` 2026-11-29 00:24 [CAS/IR] Slot 10 (pkgcas-v2-distributed): end-to-end signed replica pull & SLSA attestation check + triad
- `26bcf99d0` 2026-11-29 00:24 [PIXEL] Slot 5 (testsuite-pixel): delegate jar-prefix runtests probing and TEST_HC through the compiler adapter
- `835be0a3a` 2026-11-29 00:27 [GEN] tier5: flavor-aware JVM argv fixes native-cli unknown-flag failure + triad
- `6785ebb01` 2026-11-28 23:58 [STACKAGE] Lane 59: unified cross-dashboard gate, single refresh driver & ground-truth reconciliation
- `3bf020f61` 2026-11-29 00:14 [STACKAGE] dashboard: calibrate Batch 64 slot 6 (stackage-w5b-configure-scripts)
- `da688904e` 2026-11-29 00:11 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): run Configure scripts before compiling + triad
- `1523f309f` 2026-11-29 00:12 [GEN] dashboard: calibrate Batch 64 (6 verified slices incl ncg-armv6-32bit + retire custom runner)
- `c31086938` 2026-11-28 23:59 [PIXEL] testsuite-pixel: retire legacy custom run_full_testsuite_matrix CLI runner
- `02ac1bce3` 2026-11-28 23:59 [GEN] Slot 7 (ncg-armv6-32bit): ARMv6 legality guard, VFPv2 lowering, ELF32, triad
- `2c2c03c24` 2026-11-28 23:52 [PIXEL] Slot 3 (testsuite-pixel, P3): hoist StreamFoldFusionPass setup + deSugar/codeGen -O2 triad
- `b0b6e498c` 2026-11-28 23:59 [PERF] Slot 1 (stackage-conformance, Wave-4): Wave-4 normalization + triad
- `c6d2ea162` 2026-11-29 00:01 [PIXEL] Slot 9 (testsuite-pixel): wire run ways and target wrapper end-to-end
- `5eeec87f6` 2026-11-28 23:52 [GEN] Slot 2: extend Tier 5 with graph-shortest-path + incremental-ast-transform
- `71c251705` 2026-11-28 23:55 [CAS/IR] Slot 10 (reproducible -jN): wire -jN deterministic emission into .pkg-cas & DeclSccCache
- `c2980d6c3` 2026-11-28 23:28 [GEN] Lane 58: dashboard status hygiene (PENDING for missing toolchains, TODO sync)
- `be6c8c760` 2026-11-28 23:34 [PIXEL] dashboard: calibrate Batch 62/63 (5 slices across pixel, multibackend, dbroot, -jN)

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
    stackage-conformance["Stackage 9.14 Campaign (99/97 · P2)"]
    flagship-apps["Flagship Apps (Cabal/Pandoc) (100/100)"]
    release-distribution["Release & Distribution (25/25 · P2)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-apps done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class closed-loop-remediation mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 1.4h (done ~2026-11-28 18:58 UTC); total work: 5.8h; effective parallelism: 4.3x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.71x median actual/est over 161 samples (MAE 20.4m); calibrated ETA ~1.0h.

- mstg-multibackend/mb-dotnet: +0h00m -> +0h19m on Local-1 [P1 M 19m (raw 30m · M 0.64x)]
- testsuite-pixel/pixel-triage: -0h29m -> +0h05m on Local-2 [P1 M 19m (raw 30m · M 0.64x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h26m on Local-3 [P2 M 26m (raw 40m · M 0.64x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h23m on Local-4 [P2 M 23m (raw 35m · M 0.64x)]
- release-distribution/dist-deb-rpm-repos: +0h00m -> +0h39m on Local-5 [P2 M 39m (raw 60m · M 0.64x)]
- release-distribution/dist-windows-macos-installers: +0h00m -> +0h39m on Local-6 [P2 M 39m (raw 60m · M 0.64x)]
- stackage-conformance/stackage-w5a-core-text: +0h00m -> +1h22m on Remote-1 [P2 X 82m (raw 90m · X 0.91x)] [critical]
- stackage-conformance/stackage-w6-full-diff: +0h00m -> +1h22m on Remote-2 [P2 X 82m (raw 90m · X 0.91x)] [critical]
- release-distribution/dist-ghcup-channel: +0h19m -> +0h40m on Local-1 [P2 L 21m (raw 25m · L 0.83x)]

## Recent master Landings

- `fe56251eb` 2026-11-29 02:21 [PERF] Batch 68 Slot 12 (stackage-conformance): Wave-6 differential package test-suite execution
- `b27c71f06` 2026-11-29 02:07 [MULTIBACKEND] Batch 67 Slot 10 (User-Promoted #1 + NCG/LLVM): bit-for-bit reproducible -jN objects, archives and native/LLVM links
- `82c60ade3` 2026-11-29 02:14 [GEN] Batch 68 Slot 9: extend tier5 with lsm-sorted-run-merge + huffman-codec-roundtrip
- `6d08558ea` 2026-11-29 02:16 [STACKAGE] dist(ghcup-channel): verified ghcup YAML metadata channel for relocatable archives
- `3344562e1` 2026-11-29 02:07 [GEN] dashboard: calibrate 5 Batch 67 slices & promote ncg-image-writer-depth to DONE
- `889cfd3b1` 2026-11-29 01:53 [GEN] Slot 7 (ncg-cross-e2e-link): cross-arch DWARFv5/ELF live link and unwind verification
- `3dca184a2` 2026-11-29 01:38 [PIXEL] Batch 67 Slot 12 (User-Promoted #3): cross-compiler runtests.py target wrapper for QEMU/cross-arch and variant matrix
- `7007ea076` 2026-11-29 01:45 [STACKAGE] Batch 67 Slot 9 (User-Promoted #1 + Stackage): deterministic -jN multi-module/boot/package builds
- `75b8f2c15` 2026-11-29 01:38 [PIXEL] testsuite-pixel: align Backpack lane refusal signal across drivers
- `1735100bb` 2026-11-29 01:48 [PERF] Slot 1 (stackage-conformance, W6 Wave-5): CBOR float bridge + live corpus + triad
- `d9a01ffdd` 2026-11-29 01:27 [PERF] dashboard: calibrate Batch 66 slices & close mb-canon-nofib114 / dist-relocatable-archives
- `3aa7c3868` 2026-11-29 01:26 [PERF] mb-canon-nofib114: port ToolchainReportTests both-worlds dotnet contract
- `313c69786` 2026-11-29 01:09 [PERF] mb-canon-nofib114: fix addIntC#/subIntC# pair order, promote thunk-sieve to live parity
- `fe651a3ea` 2026-11-28 23:47 [PERF] mb-canon-nofib114: representative NoFib-114 live parity on llvm-pb + campaign filter
- `9837d4177` 2026-11-29 00:56 [GEN] Batch 66 Slot 12 (User-Promoted #2): unzip-and-run relocatable archives
- `e0ac6fcfd` 2026-11-29 01:14 [GEN] Slot 10 (reproducible -jN driver): single-emission target finalization + driver triad
- `9e83ac75a` 2026-11-29 00:25 [GEN] Fix ghc_jvm installed-prefix crash outside git checkouts
- `44a69ab68` 2026-11-29 00:40 [MULTIBACKEND] Slot 4 (mstg-multibackend): unblock and land .NET 10 CLR handle slice
- `b517ddc52` 2026-11-29 00:38 [PERF] Slot 3 (testsuite-pixel, P1/Wave-1): hoist ResultWrappedTmcPass setup + typecheck/codeGen -O2 triad
- `452887681` 2026-11-29 00:47 [CAS/IR] dashboard: calibrate Batch 65 & promote pkgcas-v2-distributed to DONE
- `13beb3eec` 2026-11-29 00:24 [CAS/IR] Slot 10 (pkgcas-v2-distributed): end-to-end signed replica pull & SLSA attestation check + triad
- `26bcf99d0` 2026-11-29 00:24 [PIXEL] Slot 5 (testsuite-pixel): delegate jar-prefix runtests probing and TEST_HC through the compiler adapter
- `835be0a3a` 2026-11-29 00:27 [GEN] tier5: flavor-aware JVM argv fixes native-cli unknown-flag failure + triad
- `6785ebb01` 2026-11-28 23:58 [STACKAGE] Lane 59: unified cross-dashboard gate, single refresh driver & ground-truth reconciliation
- `3bf020f61` 2026-11-29 00:14 [STACKAGE] dashboard: calibrate Batch 64 slot 6 (stackage-w5b-configure-scripts)
- `da688904e` 2026-11-29 00:11 [PERF] Slot 6 (stackage-conformance, P1/Wave-1): run Configure scripts before compiling + triad
- `1523f309f` 2026-11-29 00:12 [GEN] dashboard: calibrate Batch 64 (6 verified slices incl ncg-armv6-32bit + retire custom runner)
- `c31086938` 2026-11-28 23:59 [PIXEL] testsuite-pixel: retire legacy custom run_full_testsuite_matrix CLI runner
- `02ac1bce3` 2026-11-28 23:59 [GEN] Slot 7 (ncg-armv6-32bit): ARMv6 legality guard, VFPv2 lowering, ELF32, triad
- `2c2c03c24` 2026-11-28 23:52 [PIXEL] Slot 3 (testsuite-pixel, P3): hoist StreamFoldFusionPass setup + deSugar/codeGen -O2 triad
- `b0b6e498c` 2026-11-28 23:59 [PERF] Slot 1 (stackage-conformance, Wave-4): Wave-4 normalization + triad
- `c6d2ea162` 2026-11-29 00:01 [PIXEL] Slot 9 (testsuite-pixel): wire run ways and target wrapper end-to-end
- `5eeec87f6` 2026-11-28 23:52 [GEN] Slot 2: extend Tier 5 with graph-shortest-path + incremental-ast-transform
- `71c251705` 2026-11-28 23:55 [CAS/IR] Slot 10 (reproducible -jN): wire -jN deterministic emission into .pkg-cas & DeclSccCache
- `c2980d6c3` 2026-11-28 23:28 [GEN] Lane 58: dashboard status hygiene (PENDING for missing toolchains, TODO sync)
- `be6c8c760` 2026-11-28 23:34 [PIXEL] dashboard: calibrate Batch 62/63 (5 slices across pixel, multibackend, dbroot, -jN)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - -B scripts/run_nofib.py --speed norm --jvm graal --out /private/tmp/perf-w43/nofib-graal-norm.json --report /private/tmp
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: idle - reachable, queue idle
