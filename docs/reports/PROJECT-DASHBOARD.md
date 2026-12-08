# GHC-JVM Project Dashboard

HEAD `2158ac959` - master - Generated 2026-12-08 16:27 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.42x vs ghc -O2 (13/36 < 1.0x, 23/36 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 196 (75.0% [x]); flags: 131 permanent, 268 slated for retirement
- Fleet: 293 commits / 24h; 77 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 293 commits; 7d: 1329; 14d: 2577; 28d: 3430; 56d: 6880; Since 2026-08-20: 9,721 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 82% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | INV-TEST-004/005 real .hs -> MSTG -> Target qualification across CoreCLR .NET 10 (P0 slot8), LLVM Phase B (slot6), and WasmGC (slot10) |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 60% | 5,729/7,776 stock (73.7%) | Per-variant 100% all-ways pixel closure across stock, stock-stable-ghc, ghc-ng-ncg/llvm, temurin/graal-jar, temurin-ncg/llvm, clr, and wasmgc (INV-TEST-005) |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, flake.nix static+source, curl|sh, Windows/macOS, OCI) | ACTIVE | 85% | 55% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built; high-fidelity flake.nix (static prebuilds + hermetic source builds), POSIX curl|sh installer, and live signed/notarized multi-OS publication remain open. |
| Full-Coverage Performance Parity (<2.0x / ~1.0x across Suite-37, NoFib-118, Cold/AOT & Multi-Backend) | ACTIVE | 80% | 52% | Warm geomean 1.48x (24/37 <2.0x, 13/37 <1.0x); NoFib slow Temurin 6.825x (-20.3% vs wave40); Lane 105 AOT/compute separation (ac35838d7); 39 real INV-TEST-004 multibackend cells (9197985e9) | 13/37 warm cells >=2.0x (top: exception-catch-unwind:async 9.56x, stm-contended-bank 7.90x), 5-10 missing NoFib cells, NoFib slow 6.83x -> <2.0x, and full multi-backend/cold-AOT coverage |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 25% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | ACTIVE | 85% | 10% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | Kernel probes are complete (flagship-probes); full upstream executable builds + upstream test-suites across canonical variants remain open per app. |
| Upstream-GHC-Identical Single-Binary Build (Goal 0037: Fold ghcd + Eliminate Frontend/Backend Split) | ACTIVE | 35% | 0% | Goal 0037 + INV-COMP-007 established; ghcd unified (--lsp/--dap/--mcp) and native-hs/* consolidated to 12 homes; CLR/WasmGC/LLVM/NCG writers already in Haskell | alpha.2 target (post-alpha.1): fold ghcd into ghc, port JVM .class/.jar emitter & MstgOpt into in-process Haskell GHC.Driver.Backend.JVM, and build identically via ./boot && ./configure && hadrian/build |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | DONE | 100% | 100% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Complete: GreenCst commutation proven over 207 boot modules; single ghcd binary is the default install. |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | None -- qual-consolidation closed: 12 unified homes restored (d13b6a56c) + 384 flag-sprawl registry verified via audit --check. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | DONE | 100% | 100% | 1.42x warm 36/36 Temurin (13/36 <1.0x, 23/36 <2.0x) | Complete: perf-tier5 and perf-w41-promo landed and verified (18300eef6, 3c62da1cf). |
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
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | DONE | 100% | 100% | Both patches git apply --check clean with zero offset against live stable-ghc-9.14@7eb9fecf6; patched tree shows no system-cxx-std-lib/try_libs/INVOKE_GHC_TOOLCHAIN probing; standalone TU compiles -Werror with libc-only undefs and 3-symbol ABI; dlopen smoke + refusal legs green; 32/32 triad tests OK (2 honest ghc-absent skips). | Complete: cutover verified inside live stable-ghc-9.14 tree; full Hadrian/Cabal build remains future remote-builder work, not a cutover gate. |

Work-breakdown audit: 15 IN_FLIGHT, 15 READY_PARALLEL, 12 DEP_GATED across 8 incomplete tracks.

Capacity and priority: P0 unblockers: 9 slices (8 IN_FLIGHT, 1 READY_PARALLEL); class L 1, M 17, H 0, X 24; ~7035 min total (H/X serialized on build lock).

- perf-parity-100pct: P2 - 7 slices [M 240m, X 120m, X 120m, M 150m, M 300m, X 240m, M 90m]
- testsuite-pixel: P0 - 10 slices [X 60m, X 60m, X 120m, X 150m, M 240m, X 180m, X 180m, X 180m, X 240m, X 240m]
- mstg-multibackend: P0 - 3 slices [M 120m, M 120m, M 120m]
- stackage-conformance: P2 - 4 slices [X 90m, X 180m, X 240m, X 360m]
- flagship-apps: P1 - 9 slices [M 90m, M 90m, M 90m, X 120m, X 240m, X 240m, X 180m, X 300m, X 480m]
- release-distribution: P2 - 4 slices [M 60m, L 90m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- unified-ghc-single-binary: P0 - 3 slices [M 120m, X 360m, X 240m]

## Open & Distant TODOs (UNSTARTED)

44 unchecked items in TODO.md, tracked as UNSTARTED.

- JVM backend performance experiments & ADR amendments:
  - [UNSTARTED] Wave 32 (Fault-Reverting `OptimisticEval` — Runtime Force-Rate Speculative Thunk Elision) (`OptimisticEval.java`, `Thunk.java`...
  - [UNSTARTED] Wave 33 (Graal Partial Escape Analysis, Project Valhalla `value class` Flattened `Con`/`Pap` `ValhallaValueCarriers.java`, & Leyden Tier-4...
  - [UNSTARTED] Wave 41 (Creative General Lazy-Haskell Breakthroughs — Breaking the Thunk, `Fiber`-Escape, & Megamorphic `eval` Walls Without Overfitting —...
  - [UNSTARTED] Extended Real-World Haskell Benchmark Suite (`benchmarks/suite/tier5/` — Layers 1 & 2, measurement gated strictly until `< 2.0×` across the...
- Performance & Benchmarking:
  - [UNSTARTED] Eager Reference-Slot Nulling from STG/MSTG Liveness (GC Space-Leak Elimination)
  - [UNSTARTED] Systematic HotSpot C2 Bytecode-Shape Audit (`-XX:+PrintInlining` & `325`-Byte `FreqInlineSize` Cold-Path Splitting)
  - [UNSTARTED] CoreCLR (`mb-dotnet`) First-Class `struct` Value-Type Lowering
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
  - [UNSTARTED] Native In-Process Haskell `StackMapTable` Emission in `GHC.Driver.Backend.JVM` (Goal 0037 / `INV-COMP-007`)
  - [UNSTARTED] Scoped Virtual `Addr#` Table for the Pure-JVM Profile (Zero-FFM/Zero-JNI `Storable`/`Ptr`/`alloca`)
  - [UNSTARTED] Zero-Native-Dependency Pure-JVM `.jar` Distribution Profile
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

- `2158ac959` 2026-12-09 01:12 [GEN] w248: strict totality for prune drivers and stage2 shims plus triad
- `424500ddf` 2026-12-09 00:44 [GEN] w247: X86_64/S390x/Rv64/Jar/MachO/GotInfo strict totality (Goal 0005 / INV-QUAL-004)
- `d7524dedd` 2026-12-09 00:30 [STACKAGE] w247: Driver StagePolicy/Stackage tail & MstgJsFfiSites strict totality (Goal 0005 / INV-QUAL-004)
- `bbf4fc82f` 2026-12-09 00:35 [GEN] w245: dual-GHC portability triad; 9.8.4 baseline required across owned triads
- `8ad505a53` 2026-12-09 00:22 [CONSOLIDATION] W238 CLR live-corpus totality: replace qualified foldl' with total strict recursion
- `9d073245b` 2026-12-09 00:01 [GEN] w246: Frontend tools + MSTG/JVM lowering strict totality (Goal 0005 / INV-QUAL-004)
- `020ddfc1e` 2026-12-08 23:54 [GEN] w246: Driver Boot validation/census/native-mint/sandbox strict totality (Goal 0005 / INV-QUAL-004)
- `77c89158e` 2026-12-08 23:09 [CONSOLIDATION] w245: total strict recursion replaces foldl prime; LLVM pin probe skips cleanly on linux-9
- `8761a1f8e` 2026-12-08 23:14 [CAS/IR] w244: LLVM Ast/Linter and DeclScc oracle/bundle tail strict totality (Goal 0005 / INV-QUAL-004)
- `65adf9462` 2026-12-08 23:07 [GEN] w244: Arm32 AST/Elf/Dwarf/Peephole/Unwind tail strict totality (Goal 0005 / INV-QUAL-004)
- `41607ba60` 2026-12-08 23:06 [GEN] w244: ByteArray, Char, Equal & Int16/32/64 family strict totality (Goal 0005 / INV-QUAL-004)
- `3a250b207` 2026-12-08 22:43 [GEN] w244: Driver Bundle/Capture/Incremental strict totality (Goal 0005 / INV-QUAL-004)
- `8400358cd` 2026-12-08 23:01 [GEN] w242: strict totality + GHC 9.8.4/9.14.1 omni/ABI/phase/bisector audit triad
- `a6fd91087` 2026-12-08 22:35 [CAS/IR] w244: GHC.Driver.Backend.* + Core/CAS SemHash + JvmRtsAbi strict totality (Goal 0005 / INV-QUAL-004)
- `250395714` 2026-12-08 22:29 [MULTIBACKEND] w244: OS-gate MstgLlvmDriver dead-strip linker flags (w242-04 follow-up)
- `1873cb2ac` 2026-12-08 21:51 [MULTIBACKEND] w239 follow-up: OS-gated LLVM dead-strip linker flags (job-1677)
- `73ccf7aef` 2026-12-08 22:12 [GEN] w242: Codegen S390x/Rv64/AArch64-JIT/Arm32 strict totality (Goal 0005 / INV-QUAL-004)
- `fdda52ab7` 2026-12-08 21:44 [GEN] w242: Double/Float/FP plan strict totality (Goal 0005 / INV-QUAL-004)
- `40ab7339b` 2026-12-08 22:06 [CONSOLIDATION] w241: port WasmGC bridge/WIT fold survivors to strict tail recursion plus totality triad
- `3dbe053e8` 2026-12-08 21:52 [CAS/IR] w241: PkgCasWriter module-range totality via minMaxRec + triad gate (Goal 0005)
- `add303d4d` 2026-12-08 22:15 [PERF] Wave 239: Linux-9 RCA fixes across Arm32 strict helpers and triad guards (Goal 0005 / INV-QUAL-007) + triad
- `c31e5000c` 2026-12-08 22:13 [PERF] Wave 237: driver boot-policy strict-totality port with shared-outputdir triad
- `ad1f52e1c` 2026-12-08 21:34 [PERF] Wave 239: explicit strict tail recursion across driver tail slice (Goal 0005 / INV-QUAL-004) + triad
- `0b032d521` 2026-12-08 21:09 [GEN] w241: AArch64 NCG module suite strict totality triad (Goal 0005)
- `998ebcb58` 2026-12-08 20:58 [MULTIBACKEND] llvm-bitcode: propagate dead-strip SKIP on absent clang (w239)
- `2553c4303` 2026-12-08 20:38 [PERF] Wave 238: totalize WasmGC core folds and signature min/max (Goal 0005 / INV-QUAL-004) + triad
- `82e9fba30` 2026-12-08 20:52 [CONSOLIDATION] fix(clr-cil): total strict recursion replacing foldl' across 4 CLR modules (INV-QUAL-004) + triad
- `602014ea7` 2026-12-08 20:20 [CAS/IR] w239: DeclScc/native-cli tail totality triad (Goal 0005)
- `4e2354b24` 2026-12-08 20:32 [GEN] fix(w238): MSTG JVM probes totality triad — name all sum arms, total topSlotOf
- `700ce8e0d` 2026-12-08 20:00 [PERF] Wave 237: strict totality audit across AArch64/ARMv6 codegen (Goal 0005 / INV-QUAL-004) + triad
- `bdfac8f26` 2026-12-08 19:57 [GEN] fix(adapter): quiet resident-daemon cold fallback off compiler stderr + w239 triad
- `1eab5bec5` 2026-12-08 19:56 [PERF] Wave 237: CLR telemetry/CIL strict totality audit (Goal 0005 / INV-QUAL-004) + triad
- `a35d13b04` 2026-12-08 19:42 [PERF] Wave 238: strict totality audit across w238 codegen arch tail (Goal 0005 / INV-QUAL-004) + triad
- `b266a02c5` 2026-12-08 19:38 [MULTIBACKEND] fix(mb-clr): totalize isWindowsRid/isClockDowncall wildcards + live-tier triad
- `dac28315a` 2026-12-08 19:07 [MULTIBACKEND] fix(mb-llvm): total strict maxArityOf replaces partial maximum in allocTagCon + w238 totality triad
- `a6d452fb0` 2026-12-08 19:25 [PERF] Wave 238: strict totality audit across w238 live WASI/bench/sim corpus (Goal 0005 / INV-QUAL-004) + triad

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
    perf-parity-100pct["Perf Parity (Suite/NoFib) (80/52 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (99/60 · P0)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (99/82 · P0)"]
    stackage-conformance["Stackage 9.14 Campaign (99/25 · P2)"]
    flagship-probes["Flagship Probes (10/10) (100/100)"]
    flagship-apps["Flagship Apps (Upstream) (85/10 · P1)"]
    release-distribution["Release & Distribution (85/55 · P2)"]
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
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (100/100)"]
    unified-ghc-single-binary["Unified GHC (alpha.2) (35/0 · P0)"]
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
    jvm-performance --> perf-parity-100pct
    done-perf-provenance-auditor --> perf-parity-100pct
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
    ghcd-daemon --> unified-ghc-single-binary
    qual-consolidation --> unified-ghc-single-binary
    mstg-multibackend --> unified-ghc-single-binary
    release-distribution --> unified-ghc-single-binary
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed toolchain-liblink-alpha1 doneC
    class closed-loop-remediation mstg-multibackend perf-parity-100pct stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 42.7h (done ~2026-12-10 11:11 UTC); total work: 102.6h; effective parallelism: 2.4x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.62x median actual/est over 275 samples (MAE 25.6m); calibrated ETA ~26.6h; P50 (nominal) ETA ~42.7h / P80 (conservative) ETA ~73.7h (80th-pct ratio 1.07x).

- testsuite-pixel/pixel:temurin-jar: -163h27m -> +0h05m on Local-1 [P0 M 139m (raw 240m · M 0.58x)]
- mstg-multibackend/mb-dotnet: -162h57m -> +0h05m on Local-10 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-llvm: -162h57m -> +0h05m on Local-11 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-wasmgc: -162h57m -> +0h05m on Local-12 [P0 M 69m (raw 120m · M 0.58x)]
- perf-parity-100pct/perf:nofib-118-coverage: -152h57m -> +0h05m on Local-2 [P2 M 87m (raw 150m · M 0.58x)]
- perf-parity-100pct/perf:suite37-warm-temurin: -153h27m -> +0h05m on Local-3 [P2 M 139m (raw 240m · M 0.58x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -162h57m -> +0h05m on Local-4 [P2 M 23m (raw 40m · M 0.58x)]
- closed-loop-remediation/rem-p3-pixel-clusters: -162h57m -> +0h05m on Local-5 [P2 M 20m (raw 35m · M 0.58x)]
- flagship-apps/flagship:alex: +0h00m -> +0h52m on Local-6 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:happy: +0h00m -> +0h52m on Local-7 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:hscolour: +0h00m -> +0h52m on Local-8 [P1 M 52m (raw 90m · M 0.58x)]
- release-distribution/dist-flake-nix-source-builds: +0h00m -> +1h07m on Local-9 [P2 L 67m (raw 90m · L 0.74x)]
- testsuite-pixel/pixel:ghc-ng-llvm: -157h27m -> +0h05m on Remote-1 [P0 X 150m]
- testsuite-pixel/pixel:ghc-ng-ncg: -157h27m -> +0h05m on Remote-2 [P0 X 120m]
- testsuite-pixel/pixel:stock: -170h27m -> +0h05m on Remote-3 [P0 X 60m]
- perf-parity-100pct/perf:compiler-self-perf: +0h20m -> +1h12m on Local-5 [P2 M 52m (raw 90m · M 0.58x)]
- release-distribution/dist-curl-sh-installer: +0h23m -> +0h58m on Local-4 [P2 M 35m (raw 60m · M 0.58x)]
- release-distribution/dist-flake-nix-static-prebuilds: +0h52m -> +1h27m on Local-6 [P2 M 35m (raw 60m · M 0.58x)]
- testsuite-pixel/pixel:stock-stable-ghc: -170h27m -> +0h05m on Remote-3 [P0 X 60m]
- perf-parity-100pct/perf:nofib-118-sub2x: +1h27m -> +4h20m on Local-10 [P2 M 173m (raw 300m · M 0.58x)]
- stackage-conformance/stackage-l0-core-71: -162h57m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- perf-parity-100pct/perf:cold-startup-aot: -152h57m -> +0h05m on Remote-3 [P2 X 120m]
- perf-parity-100pct/perf:suite37-warm-graal: -152h57m -> +0h05m on Remote-1 [P2 X 120m]
- testsuite-pixel/pixel:clr: +3h30m -> +7h30m on Remote-2 [P0 X 240m]
- testsuite-pixel/pixel:wasmgc: +4h00m -> +8h00m on Remote-3 [P0 X 240m]
- testsuite-pixel/pixel:graal-jar: +4h30m -> +7h30m on Remote-1 [P0 X 180m]
- testsuite-pixel/pixel:temurin-llvm: +7h30m -> +10h30m on Remote-1 [P0 X 180m]
- testsuite-pixel/pixel:temurin-ncg: +7h30m -> +10h30m on Remote-2 [P0 X 180m]
- flagship-apps/flagship:cardano-node: +8h00m -> +16h00m on Remote-3 [P1 X 480m]
- flagship-apps/flagship:simplex-chat: +10h30m -> +15h30m on Remote-1 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +10h30m -> +14h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:pandoc: +14h30m -> +18h30m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:ghcup: +15h30m -> +18h30m on Remote-1 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +16h00m -> +18h00m on Remote-3 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +18h00m -> +21h00m on Remote-3 [P2 X 180m] [critical]
- perf-parity-100pct/perf:multibackend-radar: +18h30m -> +22h30m on Remote-1 [P2 X 240m]
- stackage-conformance/stackage-l2-midtier-1000: +21h00m -> +25h00m on Remote-2 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +25h00m -> +31h00m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +31h00m -> +31h35m on Local-1 [P2 M 35m (raw 60m · M 0.58x)] [critical]
- unified-ghc-single-binary/unified:fold-ghcd-into-ghc: +31h35m -> +32h44m on Local-1 [P0 M 69m (raw 120m · M 0.58x)] [critical]
- unified-ghc-single-binary/unified:haskell-jvm-backend: +32h44m -> +38h44m on Remote-1 [P0 X 360m] [critical]
- unified-ghc-single-binary/unified:hadrian-upstream-build: +38h44m -> +42h44m on Remote-1 [P0 X 240m] [critical]

## Recent master Landings

- `2158ac959` 2026-12-09 01:12 [GEN] w248: strict totality for prune drivers and stage2 shims plus triad
- `424500ddf` 2026-12-09 00:44 [GEN] w247: X86_64/S390x/Rv64/Jar/MachO/GotInfo strict totality (Goal 0005 / INV-QUAL-004)
- `d7524dedd` 2026-12-09 00:30 [STACKAGE] w247: Driver StagePolicy/Stackage tail & MstgJsFfiSites strict totality (Goal 0005 / INV-QUAL-004)
- `bbf4fc82f` 2026-12-09 00:35 [GEN] w245: dual-GHC portability triad; 9.8.4 baseline required across owned triads
- `8ad505a53` 2026-12-09 00:22 [CONSOLIDATION] W238 CLR live-corpus totality: replace qualified foldl' with total strict recursion
- `9d073245b` 2026-12-09 00:01 [GEN] w246: Frontend tools + MSTG/JVM lowering strict totality (Goal 0005 / INV-QUAL-004)
- `020ddfc1e` 2026-12-08 23:54 [GEN] w246: Driver Boot validation/census/native-mint/sandbox strict totality (Goal 0005 / INV-QUAL-004)
- `77c89158e` 2026-12-08 23:09 [CONSOLIDATION] w245: total strict recursion replaces foldl prime; LLVM pin probe skips cleanly on linux-9
- `8761a1f8e` 2026-12-08 23:14 [CAS/IR] w244: LLVM Ast/Linter and DeclScc oracle/bundle tail strict totality (Goal 0005 / INV-QUAL-004)
- `65adf9462` 2026-12-08 23:07 [GEN] w244: Arm32 AST/Elf/Dwarf/Peephole/Unwind tail strict totality (Goal 0005 / INV-QUAL-004)
- `41607ba60` 2026-12-08 23:06 [GEN] w244: ByteArray, Char, Equal & Int16/32/64 family strict totality (Goal 0005 / INV-QUAL-004)
- `3a250b207` 2026-12-08 22:43 [GEN] w244: Driver Bundle/Capture/Incremental strict totality (Goal 0005 / INV-QUAL-004)
- `8400358cd` 2026-12-08 23:01 [GEN] w242: strict totality + GHC 9.8.4/9.14.1 omni/ABI/phase/bisector audit triad
- `a6fd91087` 2026-12-08 22:35 [CAS/IR] w244: GHC.Driver.Backend.* + Core/CAS SemHash + JvmRtsAbi strict totality (Goal 0005 / INV-QUAL-004)
- `250395714` 2026-12-08 22:29 [MULTIBACKEND] w244: OS-gate MstgLlvmDriver dead-strip linker flags (w242-04 follow-up)
- `1873cb2ac` 2026-12-08 21:51 [MULTIBACKEND] w239 follow-up: OS-gated LLVM dead-strip linker flags (job-1677)
- `73ccf7aef` 2026-12-08 22:12 [GEN] w242: Codegen S390x/Rv64/AArch64-JIT/Arm32 strict totality (Goal 0005 / INV-QUAL-004)
- `fdda52ab7` 2026-12-08 21:44 [GEN] w242: Double/Float/FP plan strict totality (Goal 0005 / INV-QUAL-004)
- `40ab7339b` 2026-12-08 22:06 [CONSOLIDATION] w241: port WasmGC bridge/WIT fold survivors to strict tail recursion plus totality triad
- `3dbe053e8` 2026-12-08 21:52 [CAS/IR] w241: PkgCasWriter module-range totality via minMaxRec + triad gate (Goal 0005)
- `add303d4d` 2026-12-08 22:15 [PERF] Wave 239: Linux-9 RCA fixes across Arm32 strict helpers and triad guards (Goal 0005 / INV-QUAL-007) + triad
- `c31e5000c` 2026-12-08 22:13 [PERF] Wave 237: driver boot-policy strict-totality port with shared-outputdir triad
- `ad1f52e1c` 2026-12-08 21:34 [PERF] Wave 239: explicit strict tail recursion across driver tail slice (Goal 0005 / INV-QUAL-004) + triad
- `0b032d521` 2026-12-08 21:09 [GEN] w241: AArch64 NCG module suite strict totality triad (Goal 0005)
- `998ebcb58` 2026-12-08 20:58 [MULTIBACKEND] llvm-bitcode: propagate dead-strip SKIP on absent clang (w239)
- `2553c4303` 2026-12-08 20:38 [PERF] Wave 238: totalize WasmGC core folds and signature min/max (Goal 0005 / INV-QUAL-004) + triad
- `82e9fba30` 2026-12-08 20:52 [CONSOLIDATION] fix(clr-cil): total strict recursion replacing foldl' across 4 CLR modules (INV-QUAL-004) + triad
- `602014ea7` 2026-12-08 20:20 [CAS/IR] w239: DeclScc/native-cli tail totality triad (Goal 0005)
- `4e2354b24` 2026-12-08 20:32 [GEN] fix(w238): MSTG JVM probes totality triad — name all sum arms, total topSlotOf
- `700ce8e0d` 2026-12-08 20:00 [PERF] Wave 237: strict totality audit across AArch64/ARMv6 codegen (Goal 0005 / INV-QUAL-004) + triad
- `bdfac8f26` 2026-12-08 19:57 [GEN] fix(adapter): quiet resident-daemon cold fallback off compiler stderr + w239 triad
- `1eab5bec5` 2026-12-08 19:56 [PERF] Wave 237: CLR telemetry/CIL strict totality audit (Goal 0005 / INV-QUAL-004) + triad
- `a35d13b04` 2026-12-08 19:42 [PERF] Wave 238: strict totality audit across w238 codegen arch tail (Goal 0005 / INV-QUAL-004) + triad
- `b266a02c5` 2026-12-08 19:38 [MULTIBACKEND] fix(mb-clr): totalize isWindowsRid/isClockDowncall wildcards + live-tier triad
- `dac28315a` 2026-12-08 19:07 [MULTIBACKEND] fix(mb-llvm): total strict maxArityOf replaces partial maximum in allocTagCon + w238 totality triad
- `a6d452fb0` 2026-12-08 19:25 [PERF] Wave 238: strict totality audit across w238 live WASI/bench/sim corpus (Goal 0005 / INV-QUAL-004) + triad

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: active - -B /private/tmp/jvm-ghc-d5-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys

## Remote Build Queue

Running 2, queued 0, done 1, failed 17, cancelled 2.
- job-1670: [P0] pixel-graal-normal-6a30cb2fc on aarch64-darwin-4.lan: running
- job-1678: [P0] pixel-temurin-opt-0b032d521 on aarch64-darwin-5.lan: running

