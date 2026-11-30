# GHC-JVM Project Dashboard

HEAD `26a3f4fb5` - master - Generated 2026-11-30 18:04 UTC.

Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, `testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.

## Executive KPIs

- JVM warm geomean (Temurin 25): 1.55x vs ghc -O2 (13/38 < 1.0x, 25/38 < 2.0x)
- Upstream testsuite: 5,729/7,776 stock-passing (73.7%) on normal (-O0)
- Ecosystem readiness: 0/71 pkgs PASS, 0/9 apps PASS (flagship 10/10 probes pass; stackage 639 cells PENDING)
- TODO: 147 / 188 (78.2% [x]); flags: 126 permanent, 260 slated for retirement
- Fleet: 170 commits / 24h; 26 worktrees tracked

## Commit Velocity (Hourly)

Last 24h: 170 commits; 7d: 1135; 14d: 1542; 28d: 2121; 56d: 5658; Since 2026-08-20: 8,195 commits; peak 203/hr at 2026-09-21T20.


## Tracks (Engine % | Prod ghc and Corpus %)

| Track | Status | Engine | Prod | Evidence | Blocker |
| --- | --- | ---: | ---: | --- | --- |
| Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | QUALIFYING | 99% | 99% | 5,729/7,776 stock (73.7%) | Finish jvm-temurin opt (-O1) facet, then triage 902 FAIL:COMPILE + 1371 timeout cells and open the graal + O2 facets. |
| Stackage 9.14 Snapshot Build and Differential test-suite Campaign | ACTIVE | 99% | 98% | Wave 4 exitcode-stdio-1.0 differential runner landed + stackage-ffi shims | Climb the Wave 5+ topological package build order and shim the C-FFI surface (zlib/cborg/sqlite). |
| MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | PROD CUTOVER | 99% | 96% | 207/207 Boot.dll/jar + JSFFI 623/623 + HostVmFfi 518/518 + 6-ISA images + s390x S1 (2e34afc9f) + s390x S2 + ppc64 S2 | Close remaining mb-dotnet (.NET 10 full 35/35 + NoFib-114 live parity; collatz $wgo$fiber CLR StackOverflow next) |
| Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | ACTIVE | 95% | 75% | TODO.md High-Fidelity Packaging & Multi-Platform Distribution + Goal 0036 drop-in prefix installer | Packaging generators & local tarballs/.deb/.rpm/ghcup YAML are built (95% engine); live signed/notarized multi-OS artifact publication (Apple notarization, live APT/DNF hosting, Windows .msi verification, live ghcup release cut) remains open for alpha.1. |
| Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | ACTIVE | 90% | 65% | Initial standalone liblink + TimerManager + declarative toolchain plan + triads (34 tests OK) landed on master; remaining: wire directly into live stable-ghc-ng-9.14 hadrian/CI build. | Upstreamable slices landed in repo + patches; awaiting live stable-ghc-ng-9.14 CI/hadrian cutover verification. |
| Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | ACTIVE | 70% | 60% | generate_remediation_backlog.py (89 P2/P3 items) + backpack 135 unblocked + MVar/STM/bignum/PAP/ForeignPtr perf fixes + 5 RTS concurrency/FFI stress suites | Drain remaining P2/P3 clusters from docs/reports/remediation-backlog.json whenever spare local slots open. |
| Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | ACTIVE | 85% | 10% | CLI differential harness + alex/happy/hscolour + simplex-chat/cardano-node closures (35e5b0993) + shellcheck + cabal/pandoc + flag-simplex + --check 5/5 & 4/4 MATCH + final-signoff/simplex-live/cardano-live triads green | Kernel probes are complete (flagship-probes); full upstream executable builds + upstream test-suites across canonical variants remain open per app. |
| Dependent Haskell (Isolated Add-On Branch) | ISOLATED | 90% | 90% | 3650/3650 checks green (Java 25, CoreCLR 10, WasmGC, ARM64 Mach-O) | Kept strictly off master per repo policy; no cutover work scheduled. |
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

Work-breakdown audit: 5 IN_FLIGHT, 10 READY_PARALLEL, 4 DEP_GATED across 7 incomplete tracks.

Capacity and priority: P0 unblockers: 0 slices (0 IN_FLIGHT, 0 READY_PARALLEL); class L 0, M 8, H 1, X 10; ~2955 min total (H/X serialized on build lock).

- testsuite-pixel: P1 - 1 slices [M 30m]
- mstg-multibackend: P1 - 1 slices [M 30m]
- stackage-conformance: P2 - 4 slices [X 90m, X 180m, X 240m, X 360m]
- flagship-apps: P1 - 9 slices [M 90m, M 90m, M 90m, X 120m, X 240m, X 240m, X 180m, X 300m, X 480m]
- release-distribution: P2 - 1 slices [M 60m]
- dependent-haskell: P2 - 0 slices [complete]
- closed-loop-remediation: P2 - 2 slices [M 40m, M 35m]
- toolchain-liblink-alpha1: P1 - 1 slices [H 60m]

## Open & Distant TODOs (UNSTARTED)

36 unchecked items in TODO.md, tracked as UNSTARTED.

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


## Recent master Landings

- `26a3f4fb5` 2026-12-01 02:53 [RTS] fix(rts): topCatchRsp empty-state pin + two-state invariant docs + triad
- `2c046c63c` 2026-12-01 02:47 [MULTIBACKEND] feat(wasmgc): Tier 2/3 tail-sum/collatz parity + comment-safe opt guard triad
- `6447ae2f4` 2026-12-01 02:53 [CONSOLIDATION] chore(flag-sprawl): resync test_refs post slot1/slot2 cherry-picks
- `ffea5be5b` 2026-12-01 02:34 [PERF] fix(compiler): reconcile Wave34T/Wave28/Wave12/Wave4/Wave14/Wave33C/Wave17/Wave5 checks with genuine pipeline evolution + triad
- `e7ca99099` 2026-12-01 02:45 [RTS] rts/stm: fuse multi-carrier commit publish via TVar.publishWriteLocked
- `bfde65418` 2026-12-01 02:44 [CONSOLIDATION] chore(flag-sprawl): resync test_refs counts post slot5/slot12 commits
- `c4fc30f33` 2026-12-01 02:43 [GEN] flagship-real-builds: unlit/hscolour/ghc-pkg receipts + additive variant merging + triad
- `059a37b9c` 2026-12-01 02:28 [RTS] fix(rts): C2-leaf pushInfo via single cold outline; slow-mode direct for lazy-unwrapped entries + triad
- `e50537eae` 2026-12-01 02:24 [PIXEL] stackage: execute L0 71/71 stock matrix baseline + toolchain triad
- `666eb1c7b` 2026-12-01 02:35 [MULTIBACKEND] job-0130: foundation hygiene fixes, dashboard straddle regex, and LLVM triad SPDX headers
- `e8a540b5c` 2026-12-01 01:04 [RTS] fix(rts): SlimThunk budgets per header mode, PAP single-pass escape holders, lazy unwind fast paths + triad
- `d579bf690` 2026-12-01 00:54 [GEN] opt(peephole-licm): harvest loop workers from provably non-recursive rec-group members + triad
- `0c1999ad4` 2026-12-01 00:50 [CAS/IR] clr: fix tier2/primes Int64 -> Pap InvalidCastException via join-continuation analysis
- `f181bbac7` 2026-12-01 00:53 [RTS] fix(rts): STM/throwTo/MVar defect cluster + triad
- `4499d405d` 2026-11-30 23:26 [CONSOLIDATION] word-bitops/primes: scalarize single-field call-site results; fold -1 divisor guard
- `16cbd7e8d` 2026-12-01 00:34 [GEN] fix(cockpit): use ps auxww in probe_remote so 70-char /nix/store paths never truncate script names
- `d7fc4af90` 2026-11-30 23:51 [CONSOLIDATION] chore(flag-sprawl): resync test_refs counts post-slot5 commits
- `7a100be3a` 2026-11-30 23:33 [MULTIBACKEND] feat(wasmgc): Tier 1-2 emitter lowerings plus nullary join splicing
- `86250a0d2` 2026-11-30 23:41 [RTS] fix(rts): reconcile heap closure shapes with W25 wide-flat evolution + triad
- `983c2e665` 2026-11-30 23:31 [GEN] test(queue): sync panel-header assertion with deliberate queue-table redesign
- `764f076d8` 2026-11-30 23:23 [CONSOLIDATION] fix(queue): probe offline devShell before Nix wrap; resync flag-sprawl registry
- `986646a38` 2026-11-30 23:28 [PERF] perf(rts): integer-divmod zero-copy abs and exact-size shift backing
- `43ba83b5e` 2026-11-30 23:29 [STACKAGE] flagship-real-builds: general .cabal build-info forwarding, ghc-pkg pinning, GNU-sed suite PATH
- `932a3e9ea` 2026-11-30 23:24 [GEN] fix(mstg): lambda-lift skips workers capturing join points + primes SIGTRAP triad
- `231d08bb7` 2026-11-30 23:16 [RTS] fix(rts): enroll lock-free ByteArray stores, safety-only MVar wake bypass, MutVar lane-seam assertions + triad
- `9284b8025` 2026-11-30 22:51 [RTS] compiler(rts): freeze admitted lane capacity at 64/lane
- `9aa964bbe` 2026-11-30 22:19 [GEN] fix(checks): verify and land 8 repaired ghcjvm.compiler checks on fresh emission
- `a886b224b` 2026-11-30 22:19 [MULTIBACKEND] Batch 82 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B apply-trampoline tail-call triad
- `241eeece4` 2026-11-30 22:15 [STACKAGE] fix(array): reconcile ArraySizeCheck roster with Luna arrayview evolution (18->24 pre-existing, 32 emitters) + triad
- `1a68dbf87` 2026-11-30 22:06 [PIXEL] fix(testsuite): None-safe driver launch saves all verdicts; forward job-0119 flag batch
- `9291e5451` 2026-11-30 21:13 [GEN] lane97: unify BUILDQUEUE.md and remote-queue.json into one server-owned queue
- `c87763067` 2026-11-30 21:00 [GEN] ops(audit): add --tier2-pane flag to audit_token_burn.py (defaulting to tmux_roles/%1)
- `fed03ac87` 2026-11-30 20:22 [PERF] nofib: fail-fast --driver-timeout validation + Group D triad
- `97f5e7146` 2026-11-30 20:09 [GEN] feat(tracks): mechanical project-tracks.json -> TODO.md sync (Lane 96)
- `d7c5c8aa8` 2026-11-30 20:24 [GEN] fix(supervisor): expect env={'LC_ALL':'C'} in Popen test & guard Exception.add_note (RCA job-0130)
- `77002a86f` 2026-11-30 20:01 [PIXEL] feat(testsuite): add upstreamable stable-ghc-9.14 --use-test-mk mode & canonical TEST_HC_OPTS (Lane 95B)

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
    stackage-conformance["Stackage 9.14 Campaign (99/98 · P2)"]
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
    toolchain-liblink-alpha1["liblink & Toolchain Cleanup (90/65 · P1)"]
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
    class cas-declscc ccs-profiling pure-th zero-io-pkg-cas ghcd-daemon qual-consolidation jvm-performance flagship-probes done-core-jvm-rts done-resumable-irs done-llvm-bitcode-got done-direct-native-images done-artifact-abi done-host-vm-ffi done-perf-provenance-auditor done-transcript-archiver ncg-image-writer-depth pkgcas-v2-distributed doneC
    class ccs-profiling closed-loop-remediation jvm-performance mstg-multibackend stackage-conformance testsuite-pixel workC
```


## Estimated Timeline (Gantt)

Est. makespan: 27.2h (done ~2026-12-01 21:14 UTC); total work: 46.7h; effective parallelism: 1.7x; model: 6 Local L/M, 1 Build Lock, 2 Remote -j8.

Estimate calibration: 0.70x median actual/est over 217 samples (MAE 21.2m); calibrated ETA ~19.0h; P50 (nominal) ETA ~27.2h / P80 (conservative) ETA ~43.3h (80th-pct ratio 1.12x).

- toolchain-liblink-alpha1/alpha1-stable-ghc-ng-cutover: +0h00m -> +1h00m on BuildLock-1 [P1 H 60m]
- mstg-multibackend/mb-dotnet: -0h33m -> +0h05m on Local-1 [P1 M 20m (raw 30m · M 0.67x)]
- testsuite-pixel/pixel-triage: -1h14m -> +0h05m on Local-2 [P1 M 20m (raw 30m · M 0.67x)]
- closed-loop-remediation/rem-p2-perf-sub2x: +0h00m -> +0h27m on Local-3 [P2 M 27m (raw 40m · M 0.67x)]
- closed-loop-remediation/rem-p3-pixel-clusters: +0h00m -> +0h23m on Local-4 [P2 M 23m (raw 35m · M 0.67x)]
- flagship-apps/flagship:alex: +0h00m -> +1h00m on Local-5 [P1 M 60m (raw 90m · M 0.67x)]
- flagship-apps/flagship:happy: +0h00m -> +1h00m on Local-6 [P1 M 60m (raw 90m · M 0.67x)]
- stackage-conformance/stackage-l0-core-71: -0h37m -> +0h53m on Remote-1 [P2 X 90m] [critical]
- flagship-apps/flagship:cardano-node: +0h00m -> +8h00m on Remote-2 [P1 X 480m]
- flagship-apps/flagship:hscolour: +0h20m -> +1h20m on Local-1 [P1 M 60m (raw 90m · M 0.67x)]
- flagship-apps/flagship:simplex-chat: +1h30m -> +6h30m on Remote-1 [P1 X 300m]
- flagship-apps/flagship:cabal-install: +6h30m -> +10h30m on Remote-1 [P1 X 240m]
- flagship-apps/flagship:pandoc: +8h00m -> +12h00m on Remote-2 [P1 X 240m]
- flagship-apps/flagship:ghcup: +10h30m -> +13h30m on Remote-1 [P1 X 180m]
- flagship-apps/flagship:ShellCheck: +12h00m -> +14h00m on Remote-2 [P1 X 120m]
- stackage-conformance/stackage-l1-app-closure-300: +13h30m -> +16h30m on Remote-1 [P2 X 180m] [critical]
- stackage-conformance/stackage-l2-midtier-1000: +16h30m -> +20h30m on Remote-1 [P2 X 240m] [critical]
- stackage-conformance/stackage-l3-full-3500: +20h30m -> +26h30m on Remote-1 [P2 X 360m] [critical]
- release-distribution/dist-live-signed-release-cut: +26h30m -> +27h10m on Local-1 [P2 M 40m (raw 60m · M 0.67x)] [critical]

## Recent master Landings

- `26a3f4fb5` 2026-12-01 02:53 [RTS] fix(rts): topCatchRsp empty-state pin + two-state invariant docs + triad
- `2c046c63c` 2026-12-01 02:47 [MULTIBACKEND] feat(wasmgc): Tier 2/3 tail-sum/collatz parity + comment-safe opt guard triad
- `6447ae2f4` 2026-12-01 02:53 [CONSOLIDATION] chore(flag-sprawl): resync test_refs post slot1/slot2 cherry-picks
- `ffea5be5b` 2026-12-01 02:34 [PERF] fix(compiler): reconcile Wave34T/Wave28/Wave12/Wave4/Wave14/Wave33C/Wave17/Wave5 checks with genuine pipeline evolution + triad
- `e7ca99099` 2026-12-01 02:45 [RTS] rts/stm: fuse multi-carrier commit publish via TVar.publishWriteLocked
- `bfde65418` 2026-12-01 02:44 [CONSOLIDATION] chore(flag-sprawl): resync test_refs counts post slot5/slot12 commits
- `c4fc30f33` 2026-12-01 02:43 [GEN] flagship-real-builds: unlit/hscolour/ghc-pkg receipts + additive variant merging + triad
- `059a37b9c` 2026-12-01 02:28 [RTS] fix(rts): C2-leaf pushInfo via single cold outline; slow-mode direct for lazy-unwrapped entries + triad
- `e50537eae` 2026-12-01 02:24 [PIXEL] stackage: execute L0 71/71 stock matrix baseline + toolchain triad
- `666eb1c7b` 2026-12-01 02:35 [MULTIBACKEND] job-0130: foundation hygiene fixes, dashboard straddle regex, and LLVM triad SPDX headers
- `e8a540b5c` 2026-12-01 01:04 [RTS] fix(rts): SlimThunk budgets per header mode, PAP single-pass escape holders, lazy unwind fast paths + triad
- `d579bf690` 2026-12-01 00:54 [GEN] opt(peephole-licm): harvest loop workers from provably non-recursive rec-group members + triad
- `0c1999ad4` 2026-12-01 00:50 [CAS/IR] clr: fix tier2/primes Int64 -> Pap InvalidCastException via join-continuation analysis
- `f181bbac7` 2026-12-01 00:53 [RTS] fix(rts): STM/throwTo/MVar defect cluster + triad
- `4499d405d` 2026-11-30 23:26 [CONSOLIDATION] word-bitops/primes: scalarize single-field call-site results; fold -1 divisor guard
- `16cbd7e8d` 2026-12-01 00:34 [GEN] fix(cockpit): use ps auxww in probe_remote so 70-char /nix/store paths never truncate script names
- `d7fc4af90` 2026-11-30 23:51 [CONSOLIDATION] chore(flag-sprawl): resync test_refs counts post-slot5 commits
- `7a100be3a` 2026-11-30 23:33 [MULTIBACKEND] feat(wasmgc): Tier 1-2 emitter lowerings plus nullary join splicing
- `86250a0d2` 2026-11-30 23:41 [RTS] fix(rts): reconcile heap closure shapes with W25 wide-flat evolution + triad
- `983c2e665` 2026-11-30 23:31 [GEN] test(queue): sync panel-header assertion with deliberate queue-table redesign
- `764f076d8` 2026-11-30 23:23 [CONSOLIDATION] fix(queue): probe offline devShell before Nix wrap; resync flag-sprawl registry
- `986646a38` 2026-11-30 23:28 [PERF] perf(rts): integer-divmod zero-copy abs and exact-size shift backing
- `43ba83b5e` 2026-11-30 23:29 [STACKAGE] flagship-real-builds: general .cabal build-info forwarding, ghc-pkg pinning, GNU-sed suite PATH
- `932a3e9ea` 2026-11-30 23:24 [GEN] fix(mstg): lambda-lift skips workers capturing join points + primes SIGTRAP triad
- `231d08bb7` 2026-11-30 23:16 [RTS] fix(rts): enroll lock-free ByteArray stores, safety-only MVar wake bypass, MutVar lane-seam assertions + triad
- `9284b8025` 2026-11-30 22:51 [RTS] compiler(rts): freeze admitted lane capacity at 64/lane
- `9aa964bbe` 2026-11-30 22:19 [GEN] fix(checks): verify and land 8 repaired ghcjvm.compiler checks on fresh emission
- `a886b224b` 2026-11-30 22:19 [MULTIBACKEND] Batch 82 Slot 6 (mstg-multibackend P1 mb-llvm): LLVM Phase-B apply-trampoline tail-call triad
- `241eeece4` 2026-11-30 22:15 [STACKAGE] fix(array): reconcile ArraySizeCheck roster with Luna arrayview evolution (18->24 pre-existing, 32 emitters) + triad
- `1a68dbf87` 2026-11-30 22:06 [PIXEL] fix(testsuite): None-safe driver launch saves all verdicts; forward job-0119 flag batch
- `9291e5451` 2026-11-30 21:13 [GEN] lane97: unify BUILDQUEUE.md and remote-queue.json into one server-owned queue
- `c87763067` 2026-11-30 21:00 [GEN] ops(audit): add --tier2-pane flag to audit_token_burn.py (defaulting to tmux_roles/%1)
- `fed03ac87` 2026-11-30 20:22 [PERF] nofib: fail-fast --driver-timeout validation + Group D triad
- `97f5e7146` 2026-11-30 20:09 [GEN] feat(tracks): mechanical project-tracks.json -> TODO.md sync (Lane 96)
- `d7c5c8aa8` 2026-11-30 20:24 [GEN] fix(supervisor): expect env={'LC_ALL':'C'} in Popen test & guard Exception.add_note (RCA job-0130)
- `77002a86f` 2026-11-30 20:01 [PIXEL] feat(testsuite): add upstreamable stable-ghc-9.14 --use-test-mk mode & canonical TEST_HC_OPTS (Lane 95B)

## Remote Hosts

- aarch64-darwin-1.lan: idle - reachable, queue idle
- aarch64-darwin-3.lan: active - angerman         56431   0.0  0.2 437033936  30352   ??  SN    8:41AM   0:04.38 /nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw3
- aarch64-darwin-4.lan: idle - reachable, queue idle
- aarch64-darwin-5.lan: idle - reachable, queue idle

## Remote Build Queue

Running 1, queued 0, done 7, failed 13, cancelled 0.
- job-0027: [P0] d3-w94g-warm-t123-graal-post-e8a540b5c on aarch64-darwin-3.lan: running

