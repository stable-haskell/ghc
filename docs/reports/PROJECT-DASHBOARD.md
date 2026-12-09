# GHC-JVM Project Dashboard

HEAD `cc58c5242` - master - Generated 2026-12-09 13:06 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.42x vs ghc -O2 (13/36 < 1.0x, 23/36 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 196 (75.0% [x]); flags: 147 permanent, 280 slated for retirement
- Fleet: 239 commits / 24h; 11 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 239 commits; 7d: 1546; 14d: 2794; 28d: 3647; 56d: 7097; Since 2026-08-20: 9,938 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | ACTIVE | 96% | 96% | 228 -> 21 dirs (95.8% retired toward GHC.* hierarchy) | INV-TEST-005 reset: 9 frozen toy native-hs/unified-ghc* dirs + 280 unretired flags (427 total; target <200). |
| Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | ACTIVE | 85% | 60% | GreenCst + SidecarShard + zero-deopt DapRuntimeGate/stepBack + single binary (0be295bd9) + jcstress (c73ae13) + hls wrapper (b4395f1f4) + fuzz207 + install cutover | Reopened 2026-12-09 (INV-TEST-005): live Pixel job-1706/1707 logged 'daemon did not answer within 120s on ghcd.sock; continuing with cold compile'. |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 75% | 60% | 5,729/7,776 stock (73.7%) | INV-TEST-005 reset: temurin-jar/normal 6,421 PASS / 1,020 FAIL / 473 XPASS; 368 opaque rc=3; 4.5h cold unsharded until warm ghcd + 3-Mac sharded. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, flake.nix static+source, curl|sh, Windows/macOS, OCI) | ACTIVE | 85% | 55% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built; high-fidelity flake.nix (static prebuilds + hermetic source builds), POSIX curl|sh installer, and live signed/notarized multi-OS publication remain open. |
| Full-Coverage Performance Parity (<2.0x / ~1.0x across Suite-37, NoFib-118, Cold/AOT & Multi-Backend) | ACTIVE | 80% | 52% | Warm geomean 1.48x (24/37 <2.0x, 13/37 <1.0x); NoFib slow Temurin 6.825x (-20.3% vs wave40); Lane 105 AOT/compute separation (ac35838d7); 39 real INV-TEST-004 multibackend cells (9197985e9) | 13/37 warm cells >=2.0x (top: exception-catch-unwind:async 9.56x, stm-contended-bank 7.90x), 5-10 missing NoFib cells, NoFib slow 6.83x -> <2.0x, and full multi-backend/cold-AOT coverage |
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | ACTIVE | 80% | 50% | Both patches git apply --check clean with zero offset against live stable-ghc-9.14@7eb9fecf6; patched tree shows no system-cxx-std-lib/try_libs/INVOKE_GHC_TOOLCHAIN probing; standalone TU compiles -Werror with libc-only undefs and 3-symbol ABI; dlopen smoke + refusal legs green; 32/32 triad tests OK (2 honest ghc-absent skips). | Reopened 2026-12-09 (INV-TEST-005): verified via git apply --check only; full Hadrian-free Cabal/Makefile build against stable-ghc-ng-9.14 remains. |
| JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | ACTIVE | 60% | 40% | 1.42x warm 36/36 Temurin (13/36 <1.0x, 23/36 <2.0x) | Reopened 2026-12-09 (INV-TEST-005): GraalVM warm regressed 1.23x -> 2.19x, Temurin 1.42x (13/37 >=2.0x), NoFib slow 6.83x, 3.5d stale. |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | ACTIVE | 60% | 25% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | INV-TEST-005 reset: CLR=5/39, WasmGC=5/39, LLVM=28/39 (73.3x outlier); 0 cold/Stackage/Flagships/Pixel on non-JVM targets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 45% | 5% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | INV-TEST-005 reset: stock & stock-stable-ghc L0=71/71 PASS; 0/71 L0 built on temurin-jar, graal-jar, ghc-ng-*, CLR, or WasmGC; L1-L3=0. |
| Full Upstream Flagship Applications (alex, happy, hscolour, pandoc, postgrest, xmonad, aura, agda, cardano-node) | ACTIVE | 30% | 5% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green; per-app end-to-end state in sub_tracks (9 cards); parent pct tracks harness + landed slices, not the card mean | INV-TEST-005 reset: 0/9 built on JVM/ghc-ng; only alex/happy/hscolour built on stock/stock-stable-ghc; ShellCheck missing offline source; 4/9 UNSTARTED. |
| Upstream-GHC-Identical Single-Binary Build (Goal 0037: Fold ghcd + Eliminate Frontend/Backend Split) | ACTIVE | 10% | 0% | Goal 0037 + INV-COMP-007 established; ghcd unified (--lsp/--dap/--mcp) and native-hs/* consolidated to 12 homes; CLR/WasmGC/LLVM/NCG writers already in Haskell | INV-TEST-005 reset: native-hs/unified-ghc* frozen (base-only toy AST + rawSystem wrapper); Goal 0037 pivoted onto real GHC StgTopBinding -> InTreeMstgPipeline -> MstgToJvmClass/JstgToCil/MstgToLlvm/wasmgc. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
| Content-Addressed Core/MSTG (H_sem + H_mstg) and .hs-Boot-Free DeclSCC Frontend | DONE | 100% | 100% | Slices 1-4 (1857+41+199+8) + DeclSCC 998/998 6-target green + driver wire (69b9c3ee7) + boot207 qual (f0a32e8eb) + cas-ghc-lib + cas-default-on | Complete: wired CAS driver on by default with 207 boot-archive modules on DeclSCC. |
| Cost-Centre Stacks (CCS), -prof Ways, and Causal Laziness JFR Telemetry | DONE | 100% | 100% | Zero-byte CID + JFR 199/199 + CostCentreStack/-xc/.prof (8a00c36a7) + frontend wire (dd41d2429) + ccs-qual-corpus | Complete: CCS frame wiring and prof/profasm/profthreaded ways landed (eae522e6c, 222c25065). |
| PureTH Hermetic IO-Free Template Haskell (Zero iserv) | DONE | 100% | 100% | PureThBcoV2Eval 1047/1047 + DriverPhaseHooks/fphSplicePureTh wired + S6 burndown (5b1846c43) + S7 corpus (2270097e4) + pureth-pixel-unblock | None — PureTH 100/100 complete (default-on in driver with opt-out). |
| Zero-Temp-File Pipeline, -dynamic-too Abolition, and Zero-Copy mmap .pkg-cas | DONE | 100% | 100% | 128B-stride .pkg-cas v1 + NativeHsCpp/NativeUnlit + legacy .hi projector + P1 S6 (ed890ea26) + cpp oracle (c3c94d951) + pkgcas-dynamic-too | Complete: WO-P1 zero-/tmp default-on cutover landed (16f0697ee). |
| Flagship Kernel Probes & FFM Boundary Admission Harness (10/10 Probes) | DONE | 100% | 100% | PROBE-SCOPED DONE: 10/10 kernel probes byte-identical + FFM boundary contract pins + flagship-dashboard telemetry matrix (54/72 probed, 18/18 triad green). End-to-end shipped state lives in flagship-apps (ACTIVE/P1), not here. | Complete as probes (kernel probes & harness done; full upstream app builds + test-suites tracked per app under flagship-apps sub_tracks). |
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

### flagship-apps Per-App Sub-Cards (visibility only; parent 30% / 5% is not their mean)

- `flagship:alex` (ACTIVE, Engine 30% / Prod 0%): library-driver in docs/reports/flagship-dashboard.json (codegen still needs a staged binary for its own test suite); no full upstream executable ships (target_pass 0) Blocker: Staged binary plus full upstream alex build + test-suite across canonical variants remain open.
- `flagship:happy` (ACTIVE, Engine 30% / Prod 0%): library-driver in docs/reports/flagship-dashboard.json (grammar staging needs CPP plus MagicHash handling); no full upstream executable ships (target_pass 0) Blocker: CPP/MagicHash staging plus full upstream happy build + test-suite across canonical variants remain open.
- `flagship:hscolour` (ACTIVE, Engine 30% / Prod 0%): library-driver in docs/reports/flagship-dashboard.json (top-level dispatcher pulls backends the loader refuses); no full upstream executable ships (target_pass 0) Blocker: Dispatcher/loader refusal plus full upstream hscolour build + test-suite across canonical variants remain open.
- `flagship:pandoc` (ACTIVE, Engine 15% / Prod 0%): renderer kernel probe passes per docs/reports/flagship-dashboard.json (citeproc/skylighting fringe stays a static audit until linked); no full upstream executable ships (target_pass 0) Blocker: citeproc/skylighting fringe link plus full upstream pandoc build + test-suite across canonical variants remain open.
- `flagship:postgrest` (UNSTARTED, Engine 0% / Prod 0%): no live receipt; not in the docs/reports/flagship-dashboard.json 9-app matrix Blocker: Full upstream postgrest build + test-suite not yet attempted; no probe receipt.
- `flagship:xmonad` (UNSTARTED, Engine 0% / Prod 0%): no live receipt; not in the docs/reports/flagship-dashboard.json 9-app matrix Blocker: Full upstream xmonad build + test-suite not yet attempted; no probe receipt.
- `flagship:aura` (UNSTARTED, Engine 0% / Prod 0%): no live receipt; not in the docs/reports/flagship-dashboard.json 9-app matrix Blocker: Full upstream aura build + test-suite not yet attempted; no probe receipt.
- `flagship:agda` (UNSTARTED, Engine 0% / Prod 0%): no live receipt; not in the docs/reports/flagship-dashboard.json 9-app matrix Blocker: Full upstream agda build + test-suite not yet attempted; no probe receipt.
- `flagship:cardano-node` (ACTIVE, Engine 15% / Prod 0%): frame/WHNF loopback probe passes per docs/reports/flagship-dashboard.json (CEK machine, weak references, and compact regions stay blocked under the pure profile); no full upstream executable ships (target_pass 0) Blocker: CEK/weak-ref/compact-region FFM boundary plus full upstream cardano-node build + test-suite (iohk-nix blst/secp256k1/libsodium-vrf) remain open.

Work-breakdown audit: 20 IN_FLIGHT, 16 READY_PARALLEL, 12 DEP_GATED across 12 incomplete tracks.

Capacity and priority: P0 unblockers: 12 slices (11 IN_FLIGHT, 1 READY_PARALLEL); class L 2, M 22, H 0, X 24; ~7515 min total (H/X serialized on build lock).

- ghcd-daemon: P0 - 1 slices [M 60m]
- qual-consolidation: P1 - 3 slices [M 120m, M 60m, L 30m]
- jvm-performance: P0 - 1 slices [M 120m]
- perf-parity-100pct: P2 - 7 slices [M 240m, X 120m, X 120m, M 150m, M 300m, X 240m, M 90m]
- testsuite-pixel: P0 - 10 slices [X 60m, X 60m, X 120m, X 150m, M 240m, X 180m, X 180m, X 180m, X 240m, X 240m]
- mstg-multibackend: P0 - 3 slices [M 120m, M 120m, M 120m]
- stackage-conformance: P2 - 4 slices [X 90m, X 180m, X 240m, X 360m]
- flagship-apps: P1 - 9 slices [M 90m, M 90m, M 90m, X 120m, X 240m, X 240m, X 180m, X 300m, X 480m]
- release-distribution: P2 - 4 slices [M 60m, L 90m, M 60m, M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- toolchain-liblink-alpha1: P1 - 1 slices [M 90m]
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

- `cc58c5242` 2026-12-09 21:45 [RTS] w262+reports: fix w262-03 parent lookup, ingest temurin+graal normal (6421 PASS) + Stackage L0 (71/71 PASS)
- `a4695c7bf` 2026-12-09 21:22 [GEN] goal0037 w262-07: real boot pkgdb parsing, unit closure, C FFI link plan, worker epoch gate
- `66bcdaacc` 2026-12-09 21:22 [GEN] w262-03: honour in-JAR prim-bounds marker on direct java -jar lane
- `214269e40` 2026-12-09 20:52 [STACKAGE] w262-10: Stackage L1/L2 audit & Linux-9 shard planner
- `a0603b2ae` 2026-12-09 20:51 [PERF] Add Wave 2 flagship offline Nix preflight probe (w262-09)
- `d8fdb02db` 2026-12-09 21:19 [PERF] w262-06: Linux-9 stratified perf — stop feeding --target jvm to canonical-multibackend-compile, install llvm-targets in native-ghc oracle
- `883746e9e` 2026-12-09 21:19 [MULTIBACKEND] llvm: complete Tier-3 FFI parity in MstgToLlvm (w262-05)
- `d8dd6390d` 2026-12-09 21:19 [PIXEL] w262-04: pixel top-cluster triage with XPASS buckets and triad
- `661326948` 2026-12-09 21:19 [PIXEL] w262 Pixel P0: catch PackageRefusal cleanly in adapter main, evidence-gate exceptions/directory/parsec boot units
- `5afd16cbd` 2026-12-09 21:19 [GEN] w262-01: admit and lower pinned getpid foreign op end-to-end
- `950e9a4fe` 2026-12-09 20:36 [PERF] w261+reports: ingest Linux9 Wave1 flagships + stratified perf (195 cells, 78 paired) & sync 427 flags
- `d7009e089` 2026-12-09 20:08 [GEN] Admit and lower pinned createAdjustor foreign op (w261)
- `a1e9a9657` 2026-12-09 20:23 [GEN] Goal 0037 w261: harden in-process LSP diagnostics and DAP/MCP RPC
- `dcd9b8dc6` 2026-12-09 20:23 [STACKAGE] w261: flagship/stackage dashboards consume live Linux-9 receipts fail-closed
- `c600d9369` 2026-12-09 20:23 [GEN] release: bundle and verify Goal 0037 unified-ghc single binary
- `b20c3ef6d` 2026-12-09 20:23 [PIXEL] w261: pixel ingest same-file skip, source-way auto-map, --shard-xml merge
- `d24cdf413` 2026-12-09 20:23 [GEN] w261: extend NCG emitter with bitwise/shift/compare, switch dispatch, 16-byte frame and call alignment
- `f417a266c` 2026-12-09 20:23 [MULTIBACKEND] clr: ADT switch dispatch, tail. parity gate, try/catch IL regions
- `d220125db` 2026-12-09 20:23 [GEN] goal0037 phase H: wire --backend=<leg> -c end-to-end in unified-ghc
- `de2c65e13` 2026-12-09 20:23 [GEN] w261: resolve genuine boot packages from package-db/bootlib evidence
- `c149ee6cb` 2026-12-09 20:23 [GEN] w261: strict $pure/$jvmDirect parity for setenv/unsetenv/io-control/createAdjustor
- `1efe9459c` 2026-12-09 19:40 [RTS] w260+reports: reset recycled pool slots onto master, fix w260-04 parent lookup, sync 426 flags
- `6ba6e9db4` 2026-12-09 18:57 [PERF] w260: hscolour attached -html -o<path> + case-insensitive version; ShellCheck store discovery with Wave 1 MISSING_OFFLINE_SOURCE gating
- `cf95887d5` 2026-12-09 18:48 [GEN] w260: single-node dashboard gate + partial-transcript burn audit safety
- `c0d0ccfd4` 2026-12-09 18:55 [PERF] perf(w260): ingest Linux-9 canonical pairs with SHA-256 provenance
- `8ce9cb4c8` 2026-12-09 18:56 [STACKAGE] w260: wire live Stackage receipt ingest (--ingest-into) with exact INV-COMP-008 epoch + Linux-9 native GHC
- `00f5b92f6` 2026-12-09 18:56 [GEN] w260: fix linux9 stratified paired=0 (harness compile/argv, compiler resolution, --variant) + triad
- `608328c68` 2026-12-09 18:59 [CAS/IR] w260-03 G2: multi-module topo resolution, -unit graph, CAS unit-closure linking + triad
- `d802b34ad` 2026-12-09 19:03 [GEN] Goal 0037 Phase G: upstream driver help/version probe parity (INV-COMP-007)
- `5ad099e8e` 2026-12-09 18:51 [GEN] w260: should_fail banner parity (-Wfoobar/trust/package-parse, frontend usage chrome) + alias bindings triad
- `393bc5d84` 2026-12-09 19:01 [GEN] w260: admit setenv/__hsbase_unsetenv + setIOManagerControlFd foreign rows
- `29f0465b6` 2026-12-09 18:56 [GEN] INV-COMP-008 boot epoch + stale-daemon sweep and darwin-3/4/5 allowlist
- `484cf48db` 2026-12-09 18:53 [PIXEL] Wire Unix-socket ResidentSourceWorker + daemon env strip into Pixel runtests (w260)
- `93a16304c` 2026-12-09 19:02 [GEN] w260(3a): persistent Unix-socket ResidentSourceWorker + SocketWarmClient
- `e2f0e1748` 2026-12-09 18:44 [PERF] fleet+reports: Speedup(2) fleet_wave_runner bottlenecks, ingest temurin-jar/O2 @ 9c4f5ddfd (6462 PASS), sync flag-sprawl/dashboards
- `da8b0d21c` 2026-12-09 18:39 [GEN] w259-11: product-scan vocab fix, stanza flags, note wording + triad

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (100/100)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (100/100)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (85/60 · P0)"]
    qual-consolidation["Island + Flag Consolidation (96/96 · P1)"]
    jvm-performance["JVM Perf (Waves <2x/<1x) (60/40 · P0)"]
    perf-parity-100pct["Perf Parity (Suite/NoFib) (80/52 · P2)"]
    testsuite-pixel["Pixel Matrix (10,796) (75/60 · P0)"]
    mstg-multibackend["Multibackend (CLR/Wasm/LLVM) (60/25 · P0)"]
    stackage-conformance["Stackage 9.14 Campaign (45/5 · P2)"]
    flagship-probes["Flagship Probes (10/10) (100/100)"]
    flagship-apps["Flagship Apps (Upstream) (30/5 · P1)"]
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
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (80/50 · P1)"]
    unified-ghc-single-binary["Unified GHC (alpha.2) (10/0 · P0)"]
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
    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534
    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class closed-loop-remediation ghcd-daemon jvm-performance mstg-multibackend perf-parity-100pct qual-consolidation stackage-conformance testsuite-pixel toolchain-liblink-alpha1 unified-ghc-single-binary workC
```


## Estimated Timeline (Gantt)

Est. makespan: 35.1h (done ~2026-12-11 00:11 UTC); total work: 107.3h; effective parallelism: 3.1x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.61x median actual/est over 278 samples (MAE 25.7m); calibrated ETA ~21.3h; P50 (nominal) ETA ~35.1h / P80 (conservative) ETA ~61.3h (80th-pct ratio 1.06x).

- testsuite-pixel/pixel:temurin-jar: -184h06m -> +0h05m on Local-1 [P0 M 139m (raw 240m · M 0.58x)]
- unified-ghc-single-binary/unified:fold-ghcd-into-ghc: +0h00m -> +1h09m on Local-10 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-dotnet: -183h36m -> +0h05m on Local-11 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-llvm: -183h36m -> +0h05m on Local-12 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-wasmgc: -183h36m -> +0h05m on Local-2 [P0 M 69m (raw 120m · M 0.58x)]
- jvm-performance/perf-bisect-graal-2x: +0h00m -> +1h09m on Local-3 [P0 M 69m (raw 120m · M 0.58x)]
- ghcd-daemon/ghcd-live-pixel-warm: +0h00m -> +0h35m on Local-4 [P0 M 35m (raw 60m · M 0.58x)]
- qual-consolidation/qual:unified-phaseAB-refold: -13h06m -> +0h05m on Local-5 [P1 M 69m (raw 120m · M 0.58x)]
- toolchain-liblink-alpha1/alpha1-full-build: +0h00m -> +0h52m on Local-6 [P1 M 52m (raw 90m · M 0.58x)]
- perf-parity-100pct/perf:nofib-118-coverage: -173h36m -> +0h05m on Local-7 [P2 M 87m (raw 150m · M 0.58x)]
- perf-parity-100pct/perf:suite37-warm-temurin: -174h06m -> +0h05m on Local-8 [P2 M 139m (raw 240m · M 0.58x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -183h36m -> +0h05m on Local-9 [P2 M 23m (raw 40m · M 0.58x)]
- testsuite-pixel/pixel:ghc-ng-llvm: -178h06m -> +0h05m on Remote-1 [P0 X 150m]
- testsuite-pixel/pixel:ghc-ng-ncg: -178h06m -> +0h05m on Remote-2 [P0 X 120m]
- testsuite-pixel/pixel:stock: -191h06m -> +0h05m on Remote-3 [P0 X 60m]
- closed-loop-remediation/rem-p3-pixel-clusters: -183h36m -> +0h05m on Local-9 [P2 M 20m (raw 35m · M 0.58x)]
- flagship-apps/flagship:alex: +0h35m -> +1h27m on Local-4 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:happy: +0h43m -> +1h35m on Local-9 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:hscolour: +0h52m -> +1h44m on Local-6 [P1 M 52m (raw 90m · M 0.58x)]
- testsuite-pixel/pixel:stock-stable-ghc: -191h06m -> +0h05m on Remote-3 [P0 X 60m]
- qual-consolidation/qual:layout-repin-resync: +1h09m -> +1h44m on Local-10 [P1 M 35m (raw 60m · M 0.58x)]
- qual-consolidation/qual:consolidation-guardrails: +1h09m -> +1h31m on Local-11 [P1 L 22m (raw 30m · L 0.74x)]
- release-distribution/dist-flake-nix-source-builds: +1h09m -> +2h16m on Local-12 [P2 L 67m (raw 90m · L 0.74x)]
- perf-parity-100pct/perf:compiler-self-perf: +1h09m -> +2h01m on Local-2 [P2 M 52m (raw 90m · M 0.58x)]
- release-distribution/dist-curl-sh-installer: +1h09m -> +1h44m on Local-3 [P2 M 35m (raw 60m · M 0.58x)]
- release-distribution/dist-flake-nix-static-prebuilds: +1h09m -> +1h44m on Local-5 [P2 M 35m (raw 60m · M 0.58x)]
- perf-parity-100pct/perf:nofib-118-sub2x: +1h27m -> +4h20m on Local-4 [P2 M 173m (raw 300m · M 0.58x)]
- stackage-conformance/stackage-l0-core-71: -183h36m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- perf-parity-100pct/perf:cold-startup-aot: -173h36m -> +0h05m on Remote-3 [P2 X 120m]
- perf-parity-100pct/perf:suite37-warm-graal: -173h36m -> +0h05m on Remote-1 [P2 X 120m]
- unified-ghc-single-binary/unified:haskell-jvm-backend: +3h30m -> +9h30m on Remote-2 [P0 X 360m]
- testsuite-pixel/pixel:clr: +4h00m -> +8h00m on Remote-3 [P0 X 240m]
- testsuite-pixel/pixel:wasmgc: +4h30m -> +8h30m on Remote-1 [P0 X 240m]
- testsuite-pixel/pixel:graal-jar: +8h00m -> +11h00m on Remote-3 [P0 X 180m]
- testsuite-pixel/pixel:temurin-llvm: +8h30m -> +11h30m on Remote-1 [P0 X 180m]
- unified-ghc-single-binary/unified:hadrian-upstream-build: +9h30m -> +13h30m on Remote-2 [P0 X 240m]
- testsuite-pixel/pixel:temurin-ncg: +11h00m -> +14h00m on Remote-3 [P0 X 180m]
- flagship-apps/flagship:cardano-node: +11h30m -> +19h30m on Remote-1 [P1 X 480m]
- flagship-apps/flagship:simplex-chat: +13h30m -> +18h30m on Remote-2 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +14h00m -> +18h00m on Remote-3 [P1 X 240m]
- flagship-apps/flagship:pandoc: +18h00m -> +22h00m on Remote-3 [P1 X 240m]
- flagship-apps/flagship:ghcup: +18h30m -> +21h30m on Remote-2 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +19h30m -> +21h30m on Remote-1 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +21h30m -> +24h30m on Remote-1 [P2 X 180m] [critical]
- perf-parity-100pct/perf:multibackend-radar: +21h30m -> +25h30m on Remote-2 [P2 X 240m]
- stackage-conformance/stackage-l2-midtier-1000: +24h30m -> +28h30m on Remote-1 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +28h30m -> +34h30m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +34h30m -> +35h05m on Local-1 [P2 M 35m (raw 60m · M 0.58x)] [critical]

## Recent master Landings

- `cc58c5242` 2026-12-09 21:45 [RTS] w262+reports: fix w262-03 parent lookup, ingest temurin+graal normal (6421 PASS) + Stackage L0 (71/71 PASS)
- `a4695c7bf` 2026-12-09 21:22 [GEN] goal0037 w262-07: real boot pkgdb parsing, unit closure, C FFI link plan, worker epoch gate
- `66bcdaacc` 2026-12-09 21:22 [GEN] w262-03: honour in-JAR prim-bounds marker on direct java -jar lane
- `214269e40` 2026-12-09 20:52 [STACKAGE] w262-10: Stackage L1/L2 audit & Linux-9 shard planner
- `a0603b2ae` 2026-12-09 20:51 [PERF] Add Wave 2 flagship offline Nix preflight probe (w262-09)
- `d8fdb02db` 2026-12-09 21:19 [PERF] w262-06: Linux-9 stratified perf — stop feeding --target jvm to canonical-multibackend-compile, install llvm-targets in native-ghc oracle
- `883746e9e` 2026-12-09 21:19 [MULTIBACKEND] llvm: complete Tier-3 FFI parity in MstgToLlvm (w262-05)
- `d8dd6390d` 2026-12-09 21:19 [PIXEL] w262-04: pixel top-cluster triage with XPASS buckets and triad
- `661326948` 2026-12-09 21:19 [PIXEL] w262 Pixel P0: catch PackageRefusal cleanly in adapter main, evidence-gate exceptions/directory/parsec boot units
- `5afd16cbd` 2026-12-09 21:19 [GEN] w262-01: admit and lower pinned getpid foreign op end-to-end
- `950e9a4fe` 2026-12-09 20:36 [PERF] w261+reports: ingest Linux9 Wave1 flagships + stratified perf (195 cells, 78 paired) & sync 427 flags
- `d7009e089` 2026-12-09 20:08 [GEN] Admit and lower pinned createAdjustor foreign op (w261)
- `a1e9a9657` 2026-12-09 20:23 [GEN] Goal 0037 w261: harden in-process LSP diagnostics and DAP/MCP RPC
- `dcd9b8dc6` 2026-12-09 20:23 [STACKAGE] w261: flagship/stackage dashboards consume live Linux-9 receipts fail-closed
- `c600d9369` 2026-12-09 20:23 [GEN] release: bundle and verify Goal 0037 unified-ghc single binary
- `b20c3ef6d` 2026-12-09 20:23 [PIXEL] w261: pixel ingest same-file skip, source-way auto-map, --shard-xml merge
- `d24cdf413` 2026-12-09 20:23 [GEN] w261: extend NCG emitter with bitwise/shift/compare, switch dispatch, 16-byte frame and call alignment
- `f417a266c` 2026-12-09 20:23 [MULTIBACKEND] clr: ADT switch dispatch, tail. parity gate, try/catch IL regions
- `d220125db` 2026-12-09 20:23 [GEN] goal0037 phase H: wire --backend=<leg> -c end-to-end in unified-ghc
- `de2c65e13` 2026-12-09 20:23 [GEN] w261: resolve genuine boot packages from package-db/bootlib evidence
- `c149ee6cb` 2026-12-09 20:23 [GEN] w261: strict $pure/$jvmDirect parity for setenv/unsetenv/io-control/createAdjustor
- `1efe9459c` 2026-12-09 19:40 [RTS] w260+reports: reset recycled pool slots onto master, fix w260-04 parent lookup, sync 426 flags
- `6ba6e9db4` 2026-12-09 18:57 [PERF] w260: hscolour attached -html -o<path> + case-insensitive version; ShellCheck store discovery with Wave 1 MISSING_OFFLINE_SOURCE gating
- `cf95887d5` 2026-12-09 18:48 [GEN] w260: single-node dashboard gate + partial-transcript burn audit safety
- `c0d0ccfd4` 2026-12-09 18:55 [PERF] perf(w260): ingest Linux-9 canonical pairs with SHA-256 provenance
- `8ce9cb4c8` 2026-12-09 18:56 [STACKAGE] w260: wire live Stackage receipt ingest (--ingest-into) with exact INV-COMP-008 epoch + Linux-9 native GHC
- `00f5b92f6` 2026-12-09 18:56 [GEN] w260: fix linux9 stratified paired=0 (harness compile/argv, compiler resolution, --variant) + triad
- `608328c68` 2026-12-09 18:59 [CAS/IR] w260-03 G2: multi-module topo resolution, -unit graph, CAS unit-closure linking + triad
- `d802b34ad` 2026-12-09 19:03 [GEN] Goal 0037 Phase G: upstream driver help/version probe parity (INV-COMP-007)
- `5ad099e8e` 2026-12-09 18:51 [GEN] w260: should_fail banner parity (-Wfoobar/trust/package-parse, frontend usage chrome) + alias bindings triad
- `393bc5d84` 2026-12-09 19:01 [GEN] w260: admit setenv/__hsbase_unsetenv + setIOManagerControlFd foreign rows
- `29f0465b6` 2026-12-09 18:56 [GEN] INV-COMP-008 boot epoch + stale-daemon sweep and darwin-3/4/5 allowlist
- `484cf48db` 2026-12-09 18:53 [PIXEL] Wire Unix-socket ResidentSourceWorker + daemon env strip into Pixel runtests (w260)
- `93a16304c` 2026-12-09 19:02 [GEN] w260(3a): persistent Unix-socket ResidentSourceWorker + SocketWarmClient
- `e2f0e1748` 2026-12-09 18:44 [PERF] fleet+reports: Speedup(2) fleet_wave_runner bottlenecks, ingest temurin-jar/O2 @ 9c4f5ddfd (6462 PASS), sync flag-sprawl/dashboards
- `da8b0d21c` 2026-12-09 18:39 [GEN] w259-11: product-scan vocab fix, stanza flags, note wording + triad

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: idle - reachable, queue idle
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: active - -B /private/tmp/jvm-ghc-d5-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys

## Remote Build Queue

Running 2, queued 0, done 2, failed 17, cancelled 1.
- job-1708: [P0] pixel-temurin-O2-e2f0e1748 on aarch64-darwin-5.lan: running
- job-1713: [P0] linux9-p0-native-llvm-perf-stackage-ng-a4695c7bf on x86_64-linux-9: running

