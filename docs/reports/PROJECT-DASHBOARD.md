# GHC-JVM Project Dashboard

HEAD `3970e6678` - master - Generated 2026-12-06 14:56 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.42x vs ghc -O2 (13/36 < 1.0x, 23/36 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 196 (75.0% [x]); flags: 125 permanent, 268 slated for retirement
- Fleet: 183 commits / 24h; 35 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 183 commits; 7d: 1123; 14d: 2264; 28d: 3038; 56d: 6592; Since 2026-08-20: 9,139 commits; peak 203/hr at 2026-09-21T20.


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

- `3970e6678` 2026-12-06 23:52 [PIXEL] fix(pixel-w149-simplcore): withhold frontend cotune for pragma-leveled modules
- `45dbf69ff` 2026-12-06 23:50 [PIXEL] fix(pixel-w156-canon): raise canonical container-width bound 2048 -> 32768
- `2ba4dbe37` 2026-12-06 23:16 [STACKAGE] fix(ghcd): reconcile w148 roundtrip with w147 daemon refusal contract
- `3095ccb2e` 2026-12-06 21:02 [CONSOLIDATION] fix(ghcd): rebase MCP roundtrip hardening onto master over unified daemon fold
- `ad3552b66` 2026-12-06 23:18 [GEN] feat(unified-w147-phase-a2-cli): land driver multi-mode dispatch with backend stubs
- `f50d3407a` 2026-12-06 23:06 [PERF] chore(reports): refresh project and estimation dashboards after Wave 147-154 harvests
- `3e59f7ad0` 2026-12-06 22:46 [PIXEL] fix(pixel-w154-exit3): mirror STM lowering arms into entry route; decline unknown shapes
- `1dff698a7` 2026-12-06 22:17 [GEN] feat(unified-w149): gate JVM jar assembly on per-class emission verify
- `0c05d4fd8` 2026-12-06 22:30 [PIXEL] fix(pixel-w154-frontend-rename): accept -unit home units and export per-unit JSTG
- `ee41a5402` 2026-12-06 22:23 [MULTIBACKEND] fix(mb-w149): float recursive capturing groups in WasmGC lowering
- `d1b1f6a77` 2026-12-06 22:13 [PIXEL] fix(pixel-w148-dump-stderr): forward captured frontend stdout on ProcOk
- `df51062e3` 2026-12-06 21:48 [PIXEL] fix(pixel-w150-precmd): shim multi-token TEST_HC for make recipes
- `66ed2b23a` 2026-12-06 21:23 [RTS] fix(rts-catch-delivery): resolve RTS exception placeholders independently of the FFI gate
- `e5fd08197` 2026-12-06 21:21 [PIXEL] fix(pixel-w150-adapter-werror): forward pinned -Wno-error=compat-unqualified-imports payload
- `afac8b5be` 2026-12-06 20:58 [RTS] fix(rts-arr-alloclimit): close empty-copy bounds hole and fail-closed limit arming
- `dab79e054` 2026-12-06 20:14 [PIXEL] fix(pixel-w147-frontend): accept -c/--make modes and strip them before target guessing
- `d275ebd75` 2026-12-06 20:00 [PIXEL] fix(pixel-w147-adapter-sandbox): resolve make-mode sandbox and stage path failures
- `2ea555816` 2026-12-06 20:15 [PIXEL] fix(pixel-w148-stale-flags): reconcile 4 stale Pixel triads with verified adapter and runner contracts
- `02df33e77` 2026-12-06 20:07 [PIXEL] fix(pixel-cluster-matrix): reconcile deferred triad updates and facet-loop fixes onto gated base
- `ab916d39b` 2026-12-06 19:38 [GEN] fix(suite35): mirror Slot 8 variant and companions contract in tier5 loader
- `2753a7cf4` 2026-12-06 19:03 [GEN] feat(unified-w148): wire backend registry to in-tree targets and strict boot-verify
- `b605b1eb6` 2026-12-06 19:06 [PIXEL] fix(pixel-pins): reconcile ghc_testsuite_run adapter pin and batch2 package test
- `73d5084fb` 2026-12-06 17:12 [CONSOLIDATION] feat(unified-ghcd): fold daemon dispatch into shared in-process contract
- `3e2a6a3c6` 2026-12-06 18:34 [PIXEL] fix(pixel-w147-pkgflags): forward ghc units, hide-all-packages, x-custom warnings, fhpc - adapter: bless ghc and ghc-bignum in _BLESSED_PACKAGES for both -package spellings - adapter: forward -hide-all-packages and -fhpc as exact single-spelling lanes - adapter: accept valid x- custom warning categories in -W and -Wno- forms - driver: pin -fhpc in _FRONTEND_BOOL_FLAGS with backend-transparent HPC note - add tests/foundation/test_pixel_w147_pkgflags_triad.py with plus minus regression coverage - checks: new triad 19 pass with genuine GHC 9.14 oracle legs; cluster suites run with only task-authorized supersessions red
- `b55040afe` 2026-12-06 18:07 [PIXEL] fix(pixel-matrix): separate UNEXPECTED_PASS from failures and track gated clusters
- `556a0ab22` 2026-12-06 17:31 [PIXEL] fix(pixel-w147-prevm-haddock): reconcile thin-entry helper pins and pin owned-seam cluster shapes
- `df0eaf3e8` 2026-12-06 18:34 [RTS] fix(native-plan): resolve ModuleLexicalThunkPlan import collisions for native-module-envelope-build
- `abfd21b11` 2026-12-06 17:32 [GEN] feat(unified-hadrian-b2): wire in-process GHC.Driver.Backend graph with five legs
- `727e41269` 2026-12-06 17:31 [PERF] perf(native-plan-int64-b3): fuse repeated plan-validator scans into single strict passes
- `2fe872fe9` 2026-12-06 17:20 [PIXEL] fix(pixel-runner-libs): stage read-only library suites beside any writable top
- `8a0946db1` 2026-12-06 17:19 [GEN] fix(unified-w147-phase-b1-jvm): pin -Xverify:all and strict boot-verify counters
- `a56e5df8b` 2026-12-06 17:09 [PERF] test(bench): reconcile IO signal signature and Thunk/CAF PrintInlining determinism
- `1449f896a` 2026-12-06 16:45 [RTS] chore(reports): ingest Snapshot #66 (8468f4175, Temurin d3 + Graal d4)
- `826fa2f1d` 2026-12-06 15:54 [PERF] chore(roadmap): promote unified-ghc-single-binary to P0 and defer perf-parity-100pct to P2 post-merge
- `9a8a2794c` 2026-12-06 15:48 [PERF] chore(reports): refresh flag-sprawl-registry after wave harvest
- `5bbf4b187` 2026-12-06 15:46 [PERF] docs(buildqueue): pivot fleet to Correctness-First (testsuite-pixel to 100% green before further perf micro-opt waves)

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
    class closed-loop-remediation jvm-performance mstg-multibackend perf-parity-100pct stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 42.8h (done ~2026-12-08 09:44 UTC); total work: 103.4h; effective parallelism: 2.4x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.63x median actual/est over 265 samples (MAE 24.0m); calibrated ETA ~27.1h; P50 (nominal) ETA ~42.8h / P80 (conservative) ETA ~74.5h (80th-pct ratio 1.10x).

- testsuite-pixel/pixel:temurin-jar: -113h56m -> +0h05m on Local-1 [P0 M 144m (raw 240m · M 0.60x)]
- mstg-multibackend/mb-dotnet: -113h26m -> +0h05m on Local-10 [P0 M 72m (raw 120m · M 0.60x)]
- mstg-multibackend/mb-llvm: -113h26m -> +0h05m on Local-11 [P0 M 72m (raw 120m · M 0.60x)]
- mstg-multibackend/mb-wasmgc: -113h26m -> +0h05m on Local-12 [P0 M 72m (raw 120m · M 0.60x)]
- perf-parity-100pct/perf:nofib-118-coverage: -103h26m -> +0h05m on Local-2 [P2 M 90m (raw 150m · M 0.60x)]
- perf-parity-100pct/perf:suite37-warm-temurin: -103h56m -> +0h05m on Local-3 [P2 M 144m (raw 240m · M 0.60x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -113h26m -> +0h05m on Local-4 [P2 M 24m (raw 40m · M 0.60x)]
- closed-loop-remediation/rem-p3-pixel-clusters: -113h26m -> +0h05m on Local-5 [P2 M 21m (raw 35m · M 0.60x)]
- flagship-apps/flagship:alex: +0h00m -> +0h54m on Local-6 [P1 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:happy: +0h00m -> +0h54m on Local-7 [P1 M 54m (raw 90m · M 0.60x)]
- flagship-apps/flagship:hscolour: +0h00m -> +0h54m on Local-8 [P1 M 54m (raw 90m · M 0.60x)]
- release-distribution/dist-flake-nix-source-builds: +0h00m -> +1h07m on Local-9 [P2 L 67m (raw 90m · L 0.74x)]
- testsuite-pixel/pixel:ghc-ng-llvm: -107h56m -> +0h05m on Remote-1 [P0 X 150m]
- testsuite-pixel/pixel:ghc-ng-ncg: -107h56m -> +0h05m on Remote-2 [P0 X 120m]
- testsuite-pixel/pixel:stock: -120h56m -> +0h05m on Remote-3 [P0 X 60m]
- perf-parity-100pct/perf:compiler-self-perf: +0h21m -> +1h15m on Local-5 [P2 M 54m (raw 90m · M 0.60x)]
- release-distribution/dist-curl-sh-installer: +0h24m -> +1h00m on Local-4 [P2 M 36m (raw 60m · M 0.60x)]
- release-distribution/dist-flake-nix-static-prebuilds: +0h54m -> +1h30m on Local-6 [P2 M 36m (raw 60m · M 0.60x)]
- testsuite-pixel/pixel:stock-stable-ghc: -120h56m -> +0h05m on Remote-3 [P0 X 60m]
- perf-parity-100pct/perf:nofib-118-sub2x: +1h30m -> +4h30m on Local-10 [P2 M 180m (raw 300m · M 0.60x)]
- stackage-conformance/stackage-l0-core-71: -113h26m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- perf-parity-100pct/perf:cold-startup-aot: -103h26m -> +0h05m on Remote-3 [P2 X 120m]
- perf-parity-100pct/perf:suite37-warm-graal: -103h26m -> +0h05m on Remote-1 [P2 X 120m]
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
- release-distribution/dist-live-signed-release-cut: +31h00m -> +31h36m on Local-1 [P2 M 36m (raw 60m · M 0.60x)] [critical]
- unified-ghc-single-binary/unified:fold-ghcd-into-ghc: +31h36m -> +32h48m on Local-1 [P0 M 72m (raw 120m · M 0.60x)] [critical]
- unified-ghc-single-binary/unified:haskell-jvm-backend: +32h48m -> +38h48m on Remote-1 [P0 X 360m] [critical]
- unified-ghc-single-binary/unified:hadrian-upstream-build: +38h48m -> +42h48m on Remote-1 [P0 X 240m] [critical]

## Recent master Landings

- `3970e6678` 2026-12-06 23:52 [PIXEL] fix(pixel-w149-simplcore): withhold frontend cotune for pragma-leveled modules
- `45dbf69ff` 2026-12-06 23:50 [PIXEL] fix(pixel-w156-canon): raise canonical container-width bound 2048 -> 32768
- `2ba4dbe37` 2026-12-06 23:16 [STACKAGE] fix(ghcd): reconcile w148 roundtrip with w147 daemon refusal contract
- `3095ccb2e` 2026-12-06 21:02 [CONSOLIDATION] fix(ghcd): rebase MCP roundtrip hardening onto master over unified daemon fold
- `ad3552b66` 2026-12-06 23:18 [GEN] feat(unified-w147-phase-a2-cli): land driver multi-mode dispatch with backend stubs
- `f50d3407a` 2026-12-06 23:06 [PERF] chore(reports): refresh project and estimation dashboards after Wave 147-154 harvests
- `3e59f7ad0` 2026-12-06 22:46 [PIXEL] fix(pixel-w154-exit3): mirror STM lowering arms into entry route; decline unknown shapes
- `1dff698a7` 2026-12-06 22:17 [GEN] feat(unified-w149): gate JVM jar assembly on per-class emission verify
- `0c05d4fd8` 2026-12-06 22:30 [PIXEL] fix(pixel-w154-frontend-rename): accept -unit home units and export per-unit JSTG
- `ee41a5402` 2026-12-06 22:23 [MULTIBACKEND] fix(mb-w149): float recursive capturing groups in WasmGC lowering
- `d1b1f6a77` 2026-12-06 22:13 [PIXEL] fix(pixel-w148-dump-stderr): forward captured frontend stdout on ProcOk
- `df51062e3` 2026-12-06 21:48 [PIXEL] fix(pixel-w150-precmd): shim multi-token TEST_HC for make recipes
- `66ed2b23a` 2026-12-06 21:23 [RTS] fix(rts-catch-delivery): resolve RTS exception placeholders independently of the FFI gate
- `e5fd08197` 2026-12-06 21:21 [PIXEL] fix(pixel-w150-adapter-werror): forward pinned -Wno-error=compat-unqualified-imports payload
- `afac8b5be` 2026-12-06 20:58 [RTS] fix(rts-arr-alloclimit): close empty-copy bounds hole and fail-closed limit arming
- `dab79e054` 2026-12-06 20:14 [PIXEL] fix(pixel-w147-frontend): accept -c/--make modes and strip them before target guessing
- `d275ebd75` 2026-12-06 20:00 [PIXEL] fix(pixel-w147-adapter-sandbox): resolve make-mode sandbox and stage path failures
- `2ea555816` 2026-12-06 20:15 [PIXEL] fix(pixel-w148-stale-flags): reconcile 4 stale Pixel triads with verified adapter and runner contracts
- `02df33e77` 2026-12-06 20:07 [PIXEL] fix(pixel-cluster-matrix): reconcile deferred triad updates and facet-loop fixes onto gated base
- `ab916d39b` 2026-12-06 19:38 [GEN] fix(suite35): mirror Slot 8 variant and companions contract in tier5 loader
- `2753a7cf4` 2026-12-06 19:03 [GEN] feat(unified-w148): wire backend registry to in-tree targets and strict boot-verify
- `b605b1eb6` 2026-12-06 19:06 [PIXEL] fix(pixel-pins): reconcile ghc_testsuite_run adapter pin and batch2 package test
- `73d5084fb` 2026-12-06 17:12 [CONSOLIDATION] feat(unified-ghcd): fold daemon dispatch into shared in-process contract
- `3e2a6a3c6` 2026-12-06 18:34 [PIXEL] fix(pixel-w147-pkgflags): forward ghc units, hide-all-packages, x-custom warnings, fhpc - adapter: bless ghc and ghc-bignum in _BLESSED_PACKAGES for both -package spellings - adapter: forward -hide-all-packages and -fhpc as exact single-spelling lanes - adapter: accept valid x- custom warning categories in -W and -Wno- forms - driver: pin -fhpc in _FRONTEND_BOOL_FLAGS with backend-transparent HPC note - add tests/foundation/test_pixel_w147_pkgflags_triad.py with plus minus regression coverage - checks: new triad 19 pass with genuine GHC 9.14 oracle legs; cluster suites run with only task-authorized supersessions red
- `b55040afe` 2026-12-06 18:07 [PIXEL] fix(pixel-matrix): separate UNEXPECTED_PASS from failures and track gated clusters
- `556a0ab22` 2026-12-06 17:31 [PIXEL] fix(pixel-w147-prevm-haddock): reconcile thin-entry helper pins and pin owned-seam cluster shapes
- `df0eaf3e8` 2026-12-06 18:34 [RTS] fix(native-plan): resolve ModuleLexicalThunkPlan import collisions for native-module-envelope-build
- `abfd21b11` 2026-12-06 17:32 [GEN] feat(unified-hadrian-b2): wire in-process GHC.Driver.Backend graph with five legs
- `727e41269` 2026-12-06 17:31 [PERF] perf(native-plan-int64-b3): fuse repeated plan-validator scans into single strict passes
- `2fe872fe9` 2026-12-06 17:20 [PIXEL] fix(pixel-runner-libs): stage read-only library suites beside any writable top
- `8a0946db1` 2026-12-06 17:19 [GEN] fix(unified-w147-phase-b1-jvm): pin -Xverify:all and strict boot-verify counters
- `a56e5df8b` 2026-12-06 17:09 [PERF] test(bench): reconcile IO signal signature and Thunk/CAF PrintInlining determinism
- `1449f896a` 2026-12-06 16:45 [RTS] chore(reports): ingest Snapshot #66 (8468f4175, Temurin d3 + Graal d4)
- `826fa2f1d` 2026-12-06 15:54 [PERF] chore(roadmap): promote unified-ghc-single-binary to P0 and defer perf-parity-100pct to P2 post-merge
- `9a8a2794c` 2026-12-06 15:48 [PERF] chore(reports): refresh flag-sprawl-registry after wave harvest
- `5bbf4b187` 2026-12-06 15:46 [PERF] docs(buildqueue): pivot fleet to Correctness-First (testsuite-pixel to 100% green before further perf micro-opt waves)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - -B /private/tmp/jvm-ghc-d3-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys
- aarch64-darwin-4.lan: active - -B /private/tmp/jvm-ghc-d4-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys
- aarch64-darwin-5.lan: idle - reachable, queue idle

## Remote Build Queue

Running 2, queued 2, done 4, failed 16, cancelled 0.
- job-1454: [P1] d4-p0-pixel-graal-normal on aarch64-darwin-4.lan: running
- job-1460: [P1] d3-p0-pixel-temurin-opt-v2 on aarch64-darwin-3.lan: running
- job-1461: [P1] d4-p0-pixel-temurin-normal-v2 on aarch64-darwin-4.lan: queued
- job-1462: [P1] d4-p0-pixel-graal-normal-v2 on aarch64-darwin-4.lan: queued

