# GHC-JVM Project Dashboard

HEAD `b8265a0fe` - master - Generated 2026-12-11 12:40 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.42x vs ghc -O2 (13/36 < 1.0x, 23/36 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 568 cells PENDING)
- TODO: 147 / 196 (75.0% [x]); flags: 147 permanent, 0 slated for retirement
- Fleet: 437 commits / 24h; 10 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 437 commits; 7d: 1777; 14d: 2999; 28d: 4073; 56d: 7513; Since 2026-08-20: 10,546 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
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
| INV-QUAL-001..007 native-hs/* Island Consolidation and Flag-Sprawl Retirement | DONE | 100% | 100% | 228 -> 12 dirs (100.0% retired toward GHC.* hierarchy) | INV-TEST-005 reset: 9 frozen toy native-hs/unified-ghc* dirs + 280 unretired flags (427 total; target <200). |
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

Work-breakdown audit: 19 IN_FLIGHT, 15 READY_PARALLEL, 11 DEP_GATED across 11 incomplete tracks.

Capacity and priority: P0 unblockers: 12 slices (11 IN_FLIGHT, 1 READY_PARALLEL); class L 1, M 20, H 0, X 24; ~7305 min total (H/X serialized on build lock).

- ghcd-daemon: P0 - 1 slices [M 60m]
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

- `b8265a0fe` 2026-12-11 21:40 [PERF] perf(jvm): worker sibling-arm slot rewind, charged multi-result continuations (w287-e03)
- `69b6f31ee` 2026-12-11 21:39 [GEN] feat(codegen): lower unsigned Word/Word64 comparisons on AArch64+x86_64 NCG (w286-g12)
- `a2b04a615` 2026-12-11 21:36 [PERF] perf(rts): cap-direct inbox leg, guarded nursery re-arm, inline tiny pop clears (w286-e10)
- `c9034512f` 2026-12-11 21:31 [GEN] w287-e02: branchless + fused FP compare lanes in $pure workers
- `24c48e29b` 2026-12-11 21:25 [GEN] w286-g09: lossless .mstg pipe leg, bounded text nesting, lint table integrity
- `c97de625c` 2026-12-11 21:23 [RTS] feat(rts): waitpid WIF* decoding and TTY/termios errno parity (w287-p03)
- `1e39e41ce` 2026-12-11 21:11 [PERF] perf(rts): fold profiling/xc gates into MutableCallSites, pack RtsFlags word (w286-e15)
- `1e5a535d7` 2026-12-11 21:09 [GEN] feat(pureth): epoch-scoped hook cache, blank-target/vtab gates, let-RHS splice expansion (w286-g11)
- `70ab27080` 2026-12-11 21:08 [PERF] perf(rts): bulk catch pops, direct depth reads, zero-mutation underflow declines (w286-e12)
- `346569a1e` 2026-12-11 21:06 [GEN] feat(ghcd): bind --daemon warm loop to live SHA-256 epoch, fail closed (w286-g07)
- `314617ab7` 2026-12-11 21:02 [PERF] perf(compiler): fuse direct strict-enum and mapped-head enum pipelines (w286-e08)
- `7208527e2` 2026-12-11 21:01 [RTS] opt(rts): SWAR head/tail memchr with tzcnt hit decode, zero-alloc indexOfAny2 (w286-e11)
- `7a9802b05` 2026-12-11 20:57 [CAS/IR] feat(pkgcas): strict INV-COMP-008 SHA-256 component keying + bounded fuzz refusals (w286-g10)
- `5d49edc1d` 2026-12-11 20:54 [PERF] perf(compiler): comfortable 260B hot-inline margin + refined  byte estimates (w286-e01)
- `14acd41de` 2026-12-11 20:43 [GEN] opt: collapse nested known-tag switches, chain strict-worker forcing frames (w286-e14)
- `a28a687e8` 2026-12-11 20:42 [CAS/IR] feat(wasmgc): br_on_cast label/fallthrough types, catch subtype delivery, writer tag gates (w286-g06)
- `6ac52756c` 2026-12-11 20:38 [CAS/IR] opt: float case-of-case through tick/let wrappers, hoist prim loop guards (w286-e06)
- `ae5c3c346` 2026-12-11 20:35 [RTS] feat(opt): elide strictly-demanded thunks around arithmetic/array producers (w286-e07)
- `125e0332d` 2026-12-11 20:23 [MULTIBACKEND] llvm: fast-int primop families, unboxed-sum tag gate, musttail lint (w286-g04)
- `5488d23d6` 2026-12-11 20:14 [RTS] feat(rts): unblock stat/lstat/access/umask/pipe/creat/chmod path ops (w286-p01)
- `3db157833` 2026-12-11 20:12 [GEN] fix(opt): exact free-variable closures for KnownHof clones (w286-p03)
- `6b28e3b12` 2026-12-11 20:05 [GEN] fix(compiler): dup2 staging local in mulIntMayOflo# $pure emission (w286-e02)
- `3b2c1ff0e` 2026-12-11 20:01 [PERF] perf(compiler): admit negateInt#/mulIntMayOflo#/FP bit casts/addWordC# in $pure workers (w286-e02)
- `6938dbc1b` 2026-12-11 20:03 [GEN] feat(jvm-emit): exact StackMapTable verification in JvmEmitVerify (w286-g01)
- `251e7b015` 2026-12-11 20:02 [PERF] perf(rts): direct-slot <=4 TVar STM commit/validate lane (w286-e05)
- `13285c965` 2026-12-11 19:57 [RTS] feat(rts): unblock environ/putenv, setProgArgv, sizeof_siginfo_t (w286-p02)
- `b9f6b1af7` 2026-12-11 19:56 [GEN] w286-e04: zero-temp 1-3 limb BigNat mul/quotRem/show kernels
- `45e912761` 2026-12-11 19:51 [PERF] perf(opt): specialize recursive tree/list HOF accumulators under strict FV closedness (w285-s2c)
- `ccebef893` 2026-12-11 19:48 [GEN] fix(ghcd-lsp): operator binder token, signature, hover and rename (w285-s7c)
- `3aeaa4664` 2026-12-11 19:47 [PERF] fix(perf,compiler): restore pureRec in ColdArmOutlining, deopt UTF8 multi scrutinees, -Xmx4g driver
- `748bdec5d` 2026-12-11 19:15 [PERF] perf(w285-s6a): deterministic slot/index guards on atomic array+mutvar lanes
- `f1fdd0812` 2026-12-11 19:10 [GEN] feat(stg-to-mstg): complete unboxed-sum, joinrec, CAF/dynamic lowering (w285-s8a)
- `e6d8bd5c2` 2026-12-11 19:03 [PERF] perf(rts): flatten monomorphic apply and WHNF peek hot paths (w285-s5a)
- `e09157128` 2026-12-11 18:59 [PERF] perf(opt): sink scalar captures in lambda-lift, prune dead scalar rec thunks in closure-env-slim (w285-s3a)
- `eaaa22e85` 2026-12-11 18:56 [GEN] driver: strengthen boot batch, launcher and numeric-FD pipe bounds
- `fd50d1c64` 2026-12-11 18:50 [GEN] feat(cli): GHC 9.14 flag parity — -fbackend=, -fmstg-in stdio, --dump-mstg (w285-s7a)

## Dependency Graph

Track `depends_on` DAG with live WORKING NOW highlighting.

```mermaid
flowchart LR
    cas-declscc["CAS + DeclSCC Frontend (100/100)"]
    ccs-profiling["CCS & -prof Ways (100/100)"]
    pure-th["PureTH (Zero iserv) (100/100)"]
    zero-io-pkg-cas["Zero-IO .pkg-cas Driver (100/100)"]
    ghcd-daemon["ghcd Daemon (LSP/DAP/MCP) (85/60 · P0)"]
    qual-consolidation["Island + Flag Consolidation (100/100)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas qual-consolidation flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class closed-loop-remediation ghcd-daemon jvm-performance mstg-multibackend perf-parity-100pct stackage-conformance testsuite-pixel toolchain-liblink-alpha1 unified-ghc-single-binary workC
```


## Estimated Timeline (Gantt)

Est. makespan: 35.1h (done ~2026-12-12 23:45 UTC); total work: 105.2h; effective parallelism: 3.0x; model: 12 Local L/M, 1 Build Lock, 3 Remote -j8.

Estimate calibration: 0.62x median actual/est over 283 samples (MAE 25.6m); calibrated ETA ~21.6h; P50 (nominal) ETA ~35.1h / P80 (conservative) ETA ~60.4h (80th-pct ratio 1.06x).

- testsuite-pixel/pixel:temurin-jar: -231h40m -> +0h05m on Local-1 [P0 M 139m (raw 240m · M 0.58x)]
- unified-ghc-single-binary/unified:fold-ghcd-into-ghc: +0h00m -> +1h09m on Local-10 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-dotnet: -231h10m -> +0h05m on Local-11 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-llvm: -231h10m -> +0h05m on Local-12 [P0 M 69m (raw 120m · M 0.58x)]
- mstg-multibackend/mb-wasmgc: -231h10m -> +0h05m on Local-2 [P0 M 69m (raw 120m · M 0.58x)]
- jvm-performance/perf-bisect-graal-2x: -0h09m -> +1h00m on Local-3 [P0 M 69m (raw 120m · M 0.58x)]
- ghcd-daemon/ghcd-live-pixel-warm: +0h00m -> +0h35m on Local-4 [P0 M 35m (raw 60m · M 0.58x)]
- toolchain-liblink-alpha1/alpha1-full-build: +0h00m -> +0h52m on Local-5 [P1 M 52m (raw 90m · M 0.58x)]
- perf-parity-100pct/perf:nofib-118-coverage: -221h10m -> +0h05m on Local-6 [P2 M 87m (raw 150m · M 0.58x)]
- perf-parity-100pct/perf:suite37-warm-temurin: -221h40m -> +0h05m on Local-7 [P2 M 139m (raw 240m · M 0.58x)]
- closed-loop-remediation/rem-p2-perf-sub2x: -231h10m -> +0h05m on Local-8 [P2 M 23m (raw 40m · M 0.58x)]
- closed-loop-remediation/rem-p3-pixel-clusters: -231h10m -> +0h05m on Local-9 [P2 M 20m (raw 35m · M 0.58x)]
- testsuite-pixel/pixel:ghc-ng-llvm: -225h40m -> +0h05m on Remote-1 [P0 X 150m]
- testsuite-pixel/pixel:ghc-ng-ncg: -225h40m -> +0h05m on Remote-2 [P0 X 120m]
- testsuite-pixel/pixel:stock: -238h40m -> +0h05m on Remote-3 [P0 X 60m]
- flagship-apps/flagship:alex: +0h20m -> +1h12m on Local-9 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:happy: +0h23m -> +1h15m on Local-8 [P1 M 52m (raw 90m · M 0.58x)]
- flagship-apps/flagship:hscolour: +0h35m -> +1h27m on Local-4 [P1 M 52m (raw 90m · M 0.58x)]
- release-distribution/dist-flake-nix-source-builds: +0h52m -> +1h59m on Local-5 [P2 L 67m (raw 90m · L 0.74x)]
- testsuite-pixel/pixel:stock-stable-ghc: -238h40m -> +0h05m on Remote-3 [P0 X 60m]
- perf-parity-100pct/perf:compiler-self-perf: +1h09m -> +2h01m on Local-10 [P2 M 52m (raw 90m · M 0.58x)]
- release-distribution/dist-curl-sh-installer: +1h09m -> +1h44m on Local-11 [P2 M 35m (raw 60m · M 0.58x)]
- release-distribution/dist-flake-nix-static-prebuilds: +1h09m -> +1h44m on Local-12 [P2 M 35m (raw 60m · M 0.58x)]
- perf-parity-100pct/perf:nofib-118-sub2x: +1h27m -> +4h20m on Local-2 [P2 M 173m (raw 300m · M 0.58x)]
- stackage-conformance/stackage-l0-core-71: -231h10m -> +0h05m on Remote-2 [P2 X 90m] [critical]
- perf-parity-100pct/perf:cold-startup-aot: -221h10m -> +0h05m on Remote-3 [P2 X 120m]
- perf-parity-100pct/perf:suite37-warm-graal: -221h10m -> +0h05m on Remote-1 [P2 X 120m]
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

- `b8265a0fe` 2026-12-11 21:40 [PERF] perf(jvm): worker sibling-arm slot rewind, charged multi-result continuations (w287-e03)
- `69b6f31ee` 2026-12-11 21:39 [GEN] feat(codegen): lower unsigned Word/Word64 comparisons on AArch64+x86_64 NCG (w286-g12)
- `a2b04a615` 2026-12-11 21:36 [PERF] perf(rts): cap-direct inbox leg, guarded nursery re-arm, inline tiny pop clears (w286-e10)
- `c9034512f` 2026-12-11 21:31 [GEN] w287-e02: branchless + fused FP compare lanes in $pure workers
- `24c48e29b` 2026-12-11 21:25 [GEN] w286-g09: lossless .mstg pipe leg, bounded text nesting, lint table integrity
- `c97de625c` 2026-12-11 21:23 [RTS] feat(rts): waitpid WIF* decoding and TTY/termios errno parity (w287-p03)
- `1e39e41ce` 2026-12-11 21:11 [PERF] perf(rts): fold profiling/xc gates into MutableCallSites, pack RtsFlags word (w286-e15)
- `1e5a535d7` 2026-12-11 21:09 [GEN] feat(pureth): epoch-scoped hook cache, blank-target/vtab gates, let-RHS splice expansion (w286-g11)
- `70ab27080` 2026-12-11 21:08 [PERF] perf(rts): bulk catch pops, direct depth reads, zero-mutation underflow declines (w286-e12)
- `346569a1e` 2026-12-11 21:06 [GEN] feat(ghcd): bind --daemon warm loop to live SHA-256 epoch, fail closed (w286-g07)
- `314617ab7` 2026-12-11 21:02 [PERF] perf(compiler): fuse direct strict-enum and mapped-head enum pipelines (w286-e08)
- `7208527e2` 2026-12-11 21:01 [RTS] opt(rts): SWAR head/tail memchr with tzcnt hit decode, zero-alloc indexOfAny2 (w286-e11)
- `7a9802b05` 2026-12-11 20:57 [CAS/IR] feat(pkgcas): strict INV-COMP-008 SHA-256 component keying + bounded fuzz refusals (w286-g10)
- `5d49edc1d` 2026-12-11 20:54 [PERF] perf(compiler): comfortable 260B hot-inline margin + refined  byte estimates (w286-e01)
- `14acd41de` 2026-12-11 20:43 [GEN] opt: collapse nested known-tag switches, chain strict-worker forcing frames (w286-e14)
- `a28a687e8` 2026-12-11 20:42 [CAS/IR] feat(wasmgc): br_on_cast label/fallthrough types, catch subtype delivery, writer tag gates (w286-g06)
- `6ac52756c` 2026-12-11 20:38 [CAS/IR] opt: float case-of-case through tick/let wrappers, hoist prim loop guards (w286-e06)
- `ae5c3c346` 2026-12-11 20:35 [RTS] feat(opt): elide strictly-demanded thunks around arithmetic/array producers (w286-e07)
- `125e0332d` 2026-12-11 20:23 [MULTIBACKEND] llvm: fast-int primop families, unboxed-sum tag gate, musttail lint (w286-g04)
- `5488d23d6` 2026-12-11 20:14 [RTS] feat(rts): unblock stat/lstat/access/umask/pipe/creat/chmod path ops (w286-p01)
- `3db157833` 2026-12-11 20:12 [GEN] fix(opt): exact free-variable closures for KnownHof clones (w286-p03)
- `6b28e3b12` 2026-12-11 20:05 [GEN] fix(compiler): dup2 staging local in mulIntMayOflo# $pure emission (w286-e02)
- `3b2c1ff0e` 2026-12-11 20:01 [PERF] perf(compiler): admit negateInt#/mulIntMayOflo#/FP bit casts/addWordC# in $pure workers (w286-e02)
- `6938dbc1b` 2026-12-11 20:03 [GEN] feat(jvm-emit): exact StackMapTable verification in JvmEmitVerify (w286-g01)
- `251e7b015` 2026-12-11 20:02 [PERF] perf(rts): direct-slot <=4 TVar STM commit/validate lane (w286-e05)
- `13285c965` 2026-12-11 19:57 [RTS] feat(rts): unblock environ/putenv, setProgArgv, sizeof_siginfo_t (w286-p02)
- `b9f6b1af7` 2026-12-11 19:56 [GEN] w286-e04: zero-temp 1-3 limb BigNat mul/quotRem/show kernels
- `45e912761` 2026-12-11 19:51 [PERF] perf(opt): specialize recursive tree/list HOF accumulators under strict FV closedness (w285-s2c)
- `ccebef893` 2026-12-11 19:48 [GEN] fix(ghcd-lsp): operator binder token, signature, hover and rename (w285-s7c)
- `3aeaa4664` 2026-12-11 19:47 [PERF] fix(perf,compiler): restore pureRec in ColdArmOutlining, deopt UTF8 multi scrutinees, -Xmx4g driver
- `748bdec5d` 2026-12-11 19:15 [PERF] perf(w285-s6a): deterministic slot/index guards on atomic array+mutvar lanes
- `f1fdd0812` 2026-12-11 19:10 [GEN] feat(stg-to-mstg): complete unboxed-sum, joinrec, CAF/dynamic lowering (w285-s8a)
- `e6d8bd5c2` 2026-12-11 19:03 [PERF] perf(rts): flatten monomorphic apply and WHNF peek hot paths (w285-s5a)
- `e09157128` 2026-12-11 18:59 [PERF] perf(opt): sink scalar captures in lambda-lift, prune dead scalar rec thunks in closure-env-slim (w285-s3a)
- `eaaa22e85` 2026-12-11 18:56 [GEN] driver: strengthen boot batch, launcher and numeric-FD pipe bounds
- `fd50d1c64` 2026-12-11 18:50 [GEN] feat(cli): GHC 9.14 flag parity — -fbackend=, -fmstg-in stdio, --dump-mstg (w285-s7a)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - -B /private/tmp/jvm-ghc-d3-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys
- aarch64-darwin-4.lan: active - -B /private/tmp/jvm-ghc-d4-clean/scripts/ghc_testsuite_compiler_adapter.py --config ghc_pkg=/nix/store/cl4yyabnr48mw07ys
- aarch64-darwin-5.lan: idle - reachable, queue idle

## Remote Build Queue

Running 4, queued 0, done 2, failed 18, cancelled 0.
- job-1850: [P1] perf-temurin-all-3aeaa4664 on aarch64-darwin-3.lan: running
- job-1851: [P1] perf-graal-all-3aeaa4664 on aarch64-darwin-4.lan: running
- job-1853: [P1] linux9-jvm-boot-and-perf-3aeaa4664 on x86_64-linux-9: running
- job-1855: [P1] perf-temurin-nofib-1e39e41ce on aarch64-darwin-5.lan: running

