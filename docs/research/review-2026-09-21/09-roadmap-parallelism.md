# GHC-JVM — roadmap, deliverable-level dependencies, and a parallel execution architecture

- **Reviewer:** read-only program-architecture review, fresh context, no prior project state.
- **Tree pin:** `master` @ `4b33af2d` ("Refresh handoff hashes for Goal 0011 activation evidence"), 2026-09-21. 1,376 commits, 10,030 tracked files.
- **Method:** read-only. No file in the repository was created, modified, or deleted. No build or test suite was run. Every claim is labelled **FACT** (quoted text or observed command output), **INFERENCE** (derived from cited mechanism), or **HYPOTHESIS** (plausible, unverified).
- **External evidence:** the pinned GHC source tree was read read-only from the Nix store at `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` (contains `libraries/ghc-internal`, `libraries/ghc-bignum`, `compiler/GHC/Builtin/primops.txt.pp`; matches the `stable-haskell/ghc` @ `2c2ebfa8…` pin in `flake.nix:8` — **INFERENCE** from tree shape, the store path carries no git metadata).
- **Standing:** this is research. Per `AGENTS.md` rule 6 and `GROK_HANDOFF.md`, it is evidence to review, never authority. Nothing here amends a goal, an ADR, or an acceptance criterion.

---

## Part 1 — Where we are

### 1.1 Per-goal status

Status from `state/goal-state.json` and `goals/INDEX.md` (they agree — a dedicated gate `goal-status-consistency-check` enforces this, `Makefile:106`). Completion dates from `git log --grep='Goal NNNN COMPLETE'`. All **FACT** unless marked.

| Goal | Status | Completed | What it delivered in concrete code terms | Residual risk |
|---|---|---|---|---|
| 0000 foundation/pins | complete | 2026-08-20 (`244aa768`) | `flake.nix`/`flake.lock`, `sources/manifest.json`, `profiles/initial-profile.json`, `Makefile`, `scripts/run_agent.py` supervised subagent runner, `tests/foundation/` | `nixpkgs` is still a branch ref (`flake.nix:6`), so JDK/Python/bootstrap-GHC float on `nix flake update` (M9, **STILL OPEN**) |
| 0020 oracle provenance | complete | 2026-09-03 (`75c6720`) | `artifacts/native-ghc/manifest.json` binding the oracle GHC binary to `ghc_rev` by SHA-256 + Nix derivation; `nix/` offline recipes (8,276 lines) | Cross-host reproducibility explicitly **not** claimed; frontend buildable only on `aarch64-darwin` (M10, **STILL OPEN**, declared) |
| 0001 falsification spikes | complete w/ bounds | 2026-09-04/05 (`1c6d4f9c`) | `spikes/{stack,reachability,deadlock,ffi,classfile,storage}` — 30,370 lines; 32-graph reachability corpus + independent tracer; FFM downcall/upcall prototype | ADR 0003 host-GC interaction **UNTESTED** (HRP-007/008 vacuous under the WeakReference prohibition) — carried into 0012 |
| 0002 GHC→JSTG adapter | complete | 2026-09-06 (`5336d6a4`) | `patches/ghc/` overlay (15,949 lines): sentinel, v1 `jstg` validator, identity, adapter, AC8 plugin; 347 gate-wired tests | v1 is corpus-bounded (ADR 0009); superseded for bodies by v2 |
| 0003 JSTG v1 spec/validator | complete after revisions | 2026-09-07 (`e3b741e2`) | `docs/spec/JSTG-V1.md`, `schemas/`, v1 validator | AC5 partial (1 of 8), AC10 partial (23 of 24) per the 09-08 review; superseded by v2 |
| 0004 bytecode kernel | complete | 2026-09-10 (`28e90fea`) | `backend/` Python kernel (11,850 lines): admit→lower→split→name→emit→verify + `Emit.java` | **Frozen** by ADR 0011 item 5; still gated in `make check`; retirement is an open operator decision |
| 0021 stranded defects | complete | 2026-09-10 (`3d0c92bc`) | Repaired seven stranded HIGHs from the 09-08 review in `scripts/` supervision/sanitizer/runner | `make check` still carries a known-flaky member (M8) |
| 0022 executable JSTG v2 + dispatcher | complete | 2026-09-14 (`f0ddbb3a`) | `frontend/` (`stgToCmmHook`, 914 lines), `jstg2/` independent validator (5,062 lines), `jvm/compiler/` (4,522 lines), `jvm/rts/` dispatcher kernel; JSTG v2 spec | F2/F4 recorded open in the 0022 record; both closed in the shipped compiler during 0005 |
| 0005 strict end-to-end | complete | 2026-09-18 (`ea5fd3f9`) | Haskell source → JVM, strict subset; 102-program differential corpus + 31 negative cases; determinism builds; sandbox | Clean checkout 19/21 (four other-goal tests read untracked files — operator decision) |
| 0006 laziness/PAP/BH/CAF | complete | 2026-09-19 (`400cb6f0`) | `Thunk.java`, `Pap.java`, `Apply*.java`, `CafRegistry.java`, `ThunkUpdate.java`; ADR 0013 litmus L1–L5 | CAF/black-hole races proven by litmus, not by proof |
| 0007 explicit stack/sync exceptions | complete | 2026-09-20 (`a0fc4f2a`) | Stack segmentation, `UnderflowFrame`, `CatchFrame`, `HsException`; RAISE unwinding; 80-program stack corpus | — |
| 0008 async exceptions | complete | 2026-09-20 (`8ba136f6`) | `Async{Req,Resume,Unwind}.java`, `MaskFrame`, `ApStack`, safe-point delivery | — |
| 0009 scheduler/MVar/throwTo | complete | 2026-09-20 (`c7b7c2ec`) | `Scheduler.java`, `Capability.java`, `MVar.java`, throwTo acks | — |
| 0010 STM/sparks/timers/NIO/bound | complete (re-signed) | 2026-09-20, **reopened 2026-09-21**, re-signed `9060cffe` | `Stm.java`, `StmTxn.java`, `TVar.java`, `SparkPool`, `TimerService`, `NioWait`, `BoundThread` | **Adversarial review found C1–C3 (critical) + H1/H4/H6/H8/H10/H11 wake/commit defects after the goal was marked complete** (`866932da`, `90c80b1b`, `c4c74eac`, `061265f0`). The dominant quality signal in the last week. |
| 0011 memory/arrays/atomics/addresses | **active** | — | `HsArray`, `ByteArray`, `MutVar`, `NativeSegment` (uses `java.lang.foreign`), `Addr`, `StableTable`; `GOAL-0011-MEMORDER.md` | AC1–AC8 **PASS**, AC9 (no unresolved critical/high) **PENDING** — signing `make ready` + adversarial review (`oracle/0011/AC-STATUS.md`) |
| 0012 reachability/Weak#/deadlock | blocked | — | — | ADR 0003's host-GC interaction still untested (inherited from 0001) |
| 0013 primops + boot libraries | blocked | — | — | **The critical path. See Part 2 and the plan bugs.** |
| 0014 TH/GHCi | blocked | — | — | — |
| 0015 FFI/native profiles | blocked | — | — | Ordering collision with 0013 (plan bug #1/#2) |
| 0016 Cabal/packages | blocked | — | — | Separate-compilation model unowned (plan bug #3) |
| 0017 conformance | blocked | — | — | — |
| 0018 performance | blocked | — | — | No performance baseline exists anywhere; 0018 is the first measurement |
| 0019 release + version adapter | blocked | — | — | Version-adapter proof scheduled last (plan bug #4) |

### 1.2 Velocity

**FACT** (`git log --format='%ad' --date=short | sort | uniq -c`): 1,376 commits across 29 active days between 2026-08-20 and 2026-09-21 (no commits 09-11…09-13), **mean 47.4 commits/active-day**. Peak 204 (09-06). The 0006–0011 era (09-14…09-21, 8 days) is 170 commits, **21.3/day**.

Per-goal, measured between completion commits (**FACT**, `git rev-list` and `git log --numstat`):

| Goal span | Commits | `jvm/` (product) | `tests/` + `oracle/` (evidence) | Ratio |
|---|---:|---:|---:|---:|
| 0022→0005 | 73 | +1,327 / −133 | +54,967 / −630 | 41× |
| 0005→0006 | 31 | +2,286 / −144 | +12,116 / −439 | 5.3× |
| 0006→0007 | 10 | +779 / −58 | +10,528 / −9 | 13.5× |
| 0007→0008 | 7 | +819 / −34 | +7,834 / −16 | 9.6× |
| 0008→0009 | 5 | +519 / −1 | +7,787 / −1 | 15.0× |
| 0009→0010 | 6 | +1,387 / −3 | +8,169 / −6 | 5.9× |
| 0010-reopen + 0011 | 12 | +1,402 / −195 | +16,506 / −152 | 11.8× |

Whole-tree insertions since 2026-09-14 (**FACT**):

| Category | Trees | Insertions (8 days) |
|---|---|---:|
| Product code | `jvm` + `frontend` + `jstg2` | **19,714** |
| Evidence/corpus | `oracle` + `tests` | 121,097 |
| Governance/docs/tooling | `docs` + `scripts` + `goals` + `schemas` | 8,533 |
| **Pure hash bookkeeping** | `MANIFEST.json` + `SHA256SUMS` | **16,374** |

**Reading (INFERENCE).** Roughly **7.4 lines of evidence per line of product code**, and **0.83 lines of pure hash churn per line of product code**. The hash churn is mechanical overhead: `MANIFEST.json` holds 10,005 entries of which **8,795 are `oracle/` files** (**FACT**, parsed from `MANIFEST.json`), i.e. 88% of every manifest refresh describes evidence that did not change semantically. This is the single most mechanically wasteful governance artifact in the tree and it is also a guaranteed merge conflict between any two concurrent write agents.

**Quality-vs-velocity signal (FACT).** Goals 0007→0010 completed at 5–10 commits each over ~24 hours apiece. Goal 0010 was then reopened one day after completion because an adversarial review found three criticals and six highs (`866932da` "Reopen Goal 0010 after adversarial review; park Goal 0011"). **INFERENCE:** the current per-goal pace is at or past the point where the completion gate stops catching what the adversarial review catches. Any parallelism proposal that increases write throughput without increasing *independent review* throughput will make this worse, not better.

### 1.3 Prior-findings ledger

#### 2026-09-08 review (`docs/research/CODEBASE-REVIEW-2026-09-08.md`), R01–R20

| ID | Finding | Verdict | Evidence |
|---|---|---|---|
| R01 | Supervisor can leave an ordinary child alive | **RESOLVED** | `dc4be2b9` "R01 closed: the function named a group and measured its leader"; `e0f747f2` |
| R02 | Sanitizer retains credential-bearing `NIX_*`/`LC_*` | **RESOLVED** | `80b9943d`; `acb74f83` "Keep Nix toolchain stems, not every NIX_ or LC_ name" |
| R03 | Runner overwrites failed report with success | **RESOLVED** | `59c7b4d4` "a zero exit can no longer erase a reported failure" |
| R04 | Native-build wall cap waits on output | **RESOLVED** | `53b48ab9` "the wall cap was checked after a call that blocks" |
| R05 | Deadlock/weak composition clears a live weak too early | **RESOLVED** in the spike | `b3df90ee` "R05 closed"; `eef7c691` "R15 closed: the same defect, one cast apart" |
| R06 | Corpus `swapTup` surrogate does not swap | **RESOLVED** | `f16903b3` "R06 measured"; `b3a022ed` "Transcribe C5Unar.swapTup as a swap" |
| R07 | Classloader soak does not execute generated code | **STILL OPEN** | Not in Goal 0021's seven; `backend/adversarial/Soak.java` unchanged; also listed as an unmet retirement prerequisite (`PYTHON-BACKEND-RETIREMENT-PROPOSAL.md:63`) |
| R08 | Network policy declared but not enforced | **RESOLVED (as a declared bound)** | `59c7b4d4`; `c90d652b` "Do not claim network compliance"; `run_agent.py` hard-sets `network_compliant=False` |
| R09 | Class pool planning is per binding | **SUPERSEDED** | `0ab58451` "Refuse a class whose combined constant pool would overflow"; `b2e2d326`. But this landed in the **frozen Python backend**, not in `jvm/compiler` — see the plan-bug note on method-size limits |
| R10 | Acceptance records give incompatible answers | **RESOLVED** | Goal 0004 completed `7d0d5362`/`28e90fea` with a reconciled ledger |
| R11 | "3/N" claims lack a sampling model | **RESOLVED (procedurally)** | Counts-never-rates discipline is now pervasive and is confirmed by the 09-15 review §7 |
| R12 | Usage/clean-checkout docs lag | **RESOLVED** | `USAGE.md` now exists (14,961 bytes) |
| R13 | Worktree/lease inventory needs reconciliation | **STILL OPEN** | `.worktrees/` holds 97 entries; `state/leases.json` still carries a 2026-09-05 entry as its first record |
| R14 | Writable sandbox work dir holds trust inputs | **STILL OPEN (declared)** | `3fb38de7`, `19743294` narrowed it; the cross-launch trust separation is not recorded as closed |
| R15 | Stack verifier loses closure provenance through `Object` | **RESOLVED** | `eef7c691` "R15 closed" |
| R16 | Nested foreign attachment removes caller's context | **RESOLVED** | `1258012e` "Count nested attachBound so inner detach leaves the outer attach" |
| R17 | Malformed shard names escape typed refusal | **RESOLVED** | `328de343` "Require ASCII digits for shards and unboxed Int# literals" |
| R18 | Environment census control rejects a valid run | **RESOLVED** | `664f2b93`, `3fb38de7` narrowed the sandbox to a measured read set |
| R19 | FFI replay depends on compiler-driver spelling | **STILL OPEN** | No commit addresses `cc_resolved_path`/`compile_library`; `make ready` evidence in `oracle/0011/evidence/2026-09-20-completion-gate/make-ready-fail-ffi-spike.log` still shows an ffi-spike gate failure arm |
| R20 | New stopping rule changes acceptance procedure | **RESOLVED** | `e000a8b7`, `2220824e` "Fix AC10's stopping rule before round 21 runs" |

**Tally: 16 resolved, 4 still open (R07, R13, R14, R19).**

#### 2026-09-15 review (`CODEBASE-REVIEW-2026-09-15.md`), 12 Mediums + Lows

| ID | Finding | Verdict | Evidence |
|---|---|---|---|
| M1 | Staged V2.7 `interface` amendment unimplemented | **RESOLVED** | `6509ac68` "Record ABI interface hashes in JSTG v2" (the review itself records this at sign-off) |
| M2 | Python backend emit-path `RecursionError` ordering | **STILL OPEN** | `backend/` unchanged since freeze; ADR 0011 item 5 forbids feature work there. Argues for retirement, not repair |
| M3 | Non-exhaustive primitive case returns silently empty | **STILL OPEN (Python side)** | Same; the Java compiler faults instead (`Codegen.java:1043`) |
| M4 | Unbounded `Json.parse` recursion in the RTS | **RESOLVED** | `jvm/rts/src/ghcjvm/rts/Json.java:49` `MAX_MANIFEST_DEPTH = 128`; `parse(byte[], int maxDepth)` at `:62`; depth check at `:381` |
| M5 | Committed edits to `oracle/*/expected` not digest-pinned | **STILL OPEN** | `tests/foundation/` has `test_corpus_observed_frozen.py` (patches corpus) but no oracle-expected digest table |
| M6 | Native oracle leg never re-verified in any gate | **STILL OPEN** | `grep 'goal0005_expected' Makefile` → no match |
| M7 | 118 ungated `tests/provenance` modules, ~46 failing | **STILL OPEN** | `make check` (`Makefile:106`) lists 30 prerequisites; no `provenance` target among them |
| M8 | Known-intermittent gate member (d9c) | **STILL OPEN** | `oracle/0011/evidence/2026-09-20-completion-gate/make-ready.log` ends `[Makefile:39: d9c-attribution-probe-check] Error 1`; sibling logs `make-ready-fail-d9c.log`, `-fail-interrupt.log`, `-fail-pgroup.log` |
| M9 | `nixpkgs` floating branch ref | **STILL OPEN** | `flake.nix:6` `nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable"` |
| M10 | Frontend buildable only on `aarch64-darwin` | **STILL OPEN (declared)** | `flake.nix` unchanged in the relevant lines |
| M-compiler-1 | Crash exit 1 on malformed hex/literals | **PARTIALLY RESOLVED** | RTS `Main.java:108` now catches `RuntimeException | Error`; the compiler-CLI path was not separately verified in this review |
| M-frontend-2 | No cross-module arity/representation agreement | **RESOLVED** | `6509ac68` interface hashes; `ca65d7fa`, `60f0f6a4`, `e935e362`, `ddd1680b` negative corpus |

**Tally: 4 resolved (M1, M4, M-frontend-2, M-compiler-1 partly), 8 still open.** None is a critical or high.

#### Pending operator decisions (`OPERATOR-DECISION-BRIEFS-2026-09-16.md`)

| Brief | Decision | Verdict |
|---|---|---|
| A | Retire the frozen Python backend (`backend/`, 11,850 lines, 262 tests) | **STILL OPEN.** `backend-tests` is still the fourth prerequisite of `make check` (`Makefile:106`). Not one of the three "retirable now" modules has been removed |
| B | GHC-undefined primop edges → `target_defined` section in the profile | **STILL OPEN.** `grep target_defined profiles/initial-profile.json` → no match |
| C | F4 refusal granularity / owner attribution for "class emission failed" | **STILL OPEN.** No `65535`/method-size constant anywhere in `jvm/compiler/src` (searched); this is also the retirement proposal's unmet prerequisite 1 |
| Staleness audit | 5-commit refresh of goals 0006–0013 | **PARTLY SUPERSEDED.** 0006–0010 completed without the refresh; `goals/` shows +1,141/−256 since 09-14. Goals 0011–0013 remain at their 2026-08-20 text except 0011's status header. The flagged criterion-94 revision in 0013 is **still pending** |
| Staleness audit HYPOTHESIS | Add 0022 as a direct dependency of 0006 | Moot — 0006 complete |

**Overall ledger: 20 resolved, 12 still open, 1 partly superseded, across three prior review artifacts.**

---

## Part 2 — Deliverable-level dependency graph for goals 0011–0019

The question is not "what does the goal file say it depends on" but "what frozen interface or artifact does this deliverable actually consume". Below, each goal is broken into deliverables (D-codes), each with its **true** prerequisite. `POLICY` marks a deliverable whose only blocker is goal ordering.

### 2.1 Goal 0011 — primitive memory (active, AC1–8 pass)

| D | Deliverable | True prerequisite | Status |
|---|---|---|---|
| D11.1 | Arrays / MutVar / ByteArray + freeze/shrink | `Con`/`Info` field-shape family (ADR 0012 §7); JSTG v2 PrimReps | done (`258c8bd6`) |
| D11.2 | VarHandle atomics + JMM litmus | `rts-conc` (0009/0010) for multi-cap stress | done |
| D11.3 | Native segments / pinning / `Addr#` | **`java.lang.foreign` — already imported** (`NativeSegment.java:4-6`) | done |
| D11.4 | StablePtr / StableName tables | root-classification handoff → 0012 | done, cleanup deferred |
| D11.5 | Memory-order/lifetime inventory | — | `GOAL-0011-MEMORDER.md` |
| D11.6 | AC9 — no unresolved critical/high | independent adversarial review | **pending** |

**Key structural fact for everything below:** D11.3 means the **FFM memory half of the "native profile" is already in the tree at Goal 0011**, four goals before Goal 0015 is allowed to start. Only the *call* half (downcalls, upcalls, layouts, callbacks) lives in 0015. The FFM boundary is therefore already crossed and reviewed; 0015 is not an all-or-nothing new capability.

### 2.2 Goal 0012 — semantic reachability

| D | Deliverable | True prerequisite | Blocked by |
|---|---|---|---|
| D12.1 | Trace-descriptor generator + unclassified-field build gate | the **set of RTS object classes**, which keeps growing (0013 adds boot-lib shapes, 0015 adds foreign frames) | **Nothing today.** The *discipline* can be imposed now and maintained incrementally. Retrofitting it onto a finished object model in 0012 is strictly harder. **POLICY** |
| D12.2 | Global safepoint / root publication / timeout | `Scheduler`, `Capability` (0009/0010) | available now |
| D12.3 | HRP strong trace + ephemeron fixed point | D12.1 + D12.2 | available once D12.1 lands |
| D12.4 | Weak# / finalizer / blocked-indefinitely state machines | D12.3, `MVar`/`Stm` (done), `StableTable` (0011) | D12.3 |
| D12.5 | Logical compact copy / serialize / import | D12.1 only | **independent of D12.3/D12.4.** Its own work package |
| D12.6 | Independent bounded graph reference model + protected corpus | — | **Nothing. The 32-graph corpus and an independently authored tracer already exist in `spikes/reachability` from Goal 0001. POLICY** |
| D12.7 | Metrics / trigger policy / host-GC interaction tests | D12.3 | D12.3; also discharges the ADR 0003 "host-collector interaction is UNTESTED" bound |

### 2.3 Goal 0013 — primops + boot libraries (**the critical path**)

Hard numbers from the pinned GHC source (**FACT**, read-only greps):

- `compiler/GHC/Builtin/primops.txt.pp`: **585 `primop` entries**, 38 `primtype` entries.
- `jvm/compiler/src/ghcjvm/compiler/Primops.java`: **72 distinct `"…#"` names** handled today (of 108 distinct string literals). So the implemented surface is roughly **12% of the nominal inventory**, before counting generated sized/unaligned variants.
- `libraries/ghc-internal/src`: **736 `foreign import` declarations**, **553 distinct foreign symbols**; **585 `unsafe`, 46 `safe`, 30 `interruptible`, 40 `capi`, 29 `foreign import prim`**.
- `libraries/base/src`: **20 `foreign import`** (base is now mostly a re-export shell over `ghc-internal`).
- **54 of the 553 symbols are private GHC RTS ABI**, not ordinary C: `rts_getThreadId`, `rts_isThreaded`, `rts_setMainThread`, `rts_threadDelay_sp`, `rts_enableThreadAllocationLimit`, `RtsFlags`, `enabled_capabilities`, `shutdownHaskellAndExit`, `performGC`/`performMajorGC`/`performBlockingMajorGC`, `hs_free_stable_ptr`, `hs_iconv*`, `setNumCapabilities`, `getNumberOfProcessors`, `forkOS_entry`, eight `getOrSet*Store` globals, `arenaAlloc`/`arenaFree`, five `libdw*`.
- **46 distinct `__hscore_*` symbols**; `iconv` referenced from `GHC/Internal/IO/Encoding/Iconv.hs`, `Encoding.hs`, `Encoding/Failure.hs`, `TopHandler.hs`.
- `libraries/ghc-internal/ghc-internal.cabal.in:53-66` defines **three mutually exclusive bignum backend flags**: `bignum-native`, `bignum-ffi`, `bignum-gmp`, with `:392-399` enforcing exactly one. `GHC/Internal/Bignum/Backend/Native.hs` imports only `GHC.Internal.Prim`, `…Bignum.WordArray`, `…Bignum.Primitives` — **no FFI at all**.
- `foreign import prim` sites in `ghc-internal` (29) are in: `Prim/Panic.hs` (`stg_paniczh`, `stg_absentErrorzh`), `Prim/Ext.hs`, `AllocationLimitHandler.hs`, `Stack/Decode.hs` (13 sites), `Stack/CloneStack.hs` (`stg_cloneMyStackzh`, `stg_sendCloneStackMessagezh`), `Heap/Closures.hs` (`aToWordzh`, `reallyUnsafePtrEqualityUpToTag`), and four Wasm-only modules.

| D | Deliverable | True prerequisite | Blocked by |
|---|---|---|---|
| D13.1 | Primop extractor + versioned machine-readable inventory (585 rows, fields per plan §13) | **the pinned GHC source and nothing else** | **Nothing. Could have been generated at Goal 0002. POLICY — and it is the single highest-leverage unblock in the whole plan** |
| D13.2a | Numeric / representation / sized primop families | D13.1, `Primops.java`, JSTG reps | **available now. POLICY** |
| D13.2b | Array / ByteArray / atomic families | D13.1 + Goal 0011 (done) | **available now. POLICY** |
| D13.2c | Concurrency / exception families | D13.1 + 0009/0010 (done) | **available now. POLICY** |
| D13.2d | Weak / stable / compact / heap-inspection families | D13.1 + **0012** | genuinely 0012 |
| D13.3 | Class/method size-limit refusal with owner attribution | — | **Nothing. Brief C's cheap slice. Hard prerequisite for any `base`-scale module. POLICY** |
| D13.4 | `ghc-prim` + `GHC.Internal.{Types,Tuple,CString,Prim}` | D13.2a, D13.3 | D13.2a |
| D13.5 | **Bignum backend** (`bignum-native`) | D13.2a + D13.2b (`WordArray` is `ByteArray#` + `Word#` primops) | **no goal owns this. See plan bug #5** |
| D13.6 | JVM device layer: `System.Posix.Internals`, `GHC.IO.FD`, `GHC.Event`, encodings | `rts-conc` `NioWait` (0010, done) + an ADR choosing JVM-native over FFM downcalls | **the hidden long pole; see plan bugs #1/#2** |
| D13.7 | RTS intrinsics for the 54 private-RTS symbols + the non-Wasm `foreign import prim` set | `rts-core`/`rts-conc` | **collides with a declared non-goal; see plan bug #1** |
| D13.8 | `base` closure + ≥200 base-level programs | D13.4–D13.7 | the real end of the critical path |
| D13.9 | Support matrix / zero-unclassified scanner | D13.1 schema | **available now. POLICY** |

### 2.4 Goals 0014–0019

| D | Deliverable | True prerequisite | Blocked by |
|---|---|---|---|
| **0014** D14.1 | TH/iserv protocol schemas + frontend bridge + deterministic fake worker | profile/ABI identifiers only | **Nothing. POLICY** |
| D14.2 | JVM worker process + classloader isolation + cancellation | a runnable program (exists since 0005) | **Nothing structural. POLICY** |
| D14.3 | Q operations / reification / typed splices / TH corpus | `template-haskell` ⇒ `base` ⇒ D13.8 | genuinely 0013 |
| D14.4 | GHCi incremental loader | D14.2 + D13.8 | 0013 |
| **0015** D15.1 | FFI declaration lowering + ABI layout generator | **a JSTG v2 extension carrying FFI declarations** (today FFI is refused — negative case N03) | the spec change, not 0013 |
| D15.2 | Scalar/layout downcalls + controlled Nix C test library | D15.1; FFM already in-tree (D11.3) | **Nothing else. POLICY** |
| D15.3 | Owner scopes / pointer lifetime negatives | D15.2, `NativeSegment` (done) | D15.2 |
| D15.4 | Dynamic calls, upcall wrappers, reentrant + foreign-thread callbacks | D15.2 + `rts-conc` + `BoundThread` (done) | D15.2 |
| D15.5 | Safe/unsafe/interruptible scheduler integration | D15.4 | D15.4 |
| D15.6 | CAPI shims, foreign export, native packaging, loader allowlist | D15.2 | D15.2 |
| D15.7 | Private-RTS/Cmm/foreign-prim boundary scanner | pinned GHC + Hackage sources | **Nothing. POLICY** |
| **0016** D16.1 | Cabal compiler flavour/toolchain descriptor, package DB, unit ids | a GHC-flag-compatible compiler CLI (`scripts/ghc_jvm.py` exists) | **Nothing. Pure plumbing against today's 0005-subset compiler. POLICY** |
| D16.2 | Interface/recompilation-fingerprint model + `.hi`-without-native-`.o` decision | an ADR that does not exist | **plan bug #3** |
| D16.3 | Overlay status schema + unsupported-surface scanner | pinned sources | **Nothing (shares D15.7). POLICY** |
| D16.4 | `hsc2hs`/`c2hs`/`pkg-config`/C-source adapters | D15.6 | 0015 |
| D16.5 | ≥50 package qualification | D13.8 + D14.3 + D15.x | genuinely last |
| **0017** D17.1 | GHC-testsuite classification manifest + importer | the pinned GHC source (`testsuite/` is in-tree) | **Nothing. Large, additive, embarrassingly parallel. POLICY** |
| D17.2 | Differential/normalized runner + result database | generalization of `tests/goal0005/test_corpus_differential.py` | **Nothing. POLICY** |
| D17.3 | Claim-matrix generator (schema per COMPATIBILITY-CONTRACT §6) | a schema | **Nothing. POLICY** |
| D17.4 | Multi-GC/JVM/platform matrix | a runnable system | partially available now |
| D17.5 | The frozen campaign itself | everything | genuinely last |
| **0018** D18.1 | Benchmark harness + machine/JVM/GC/warmup/sample manifests | a runnable program | **Nothing. Measurement-only. POLICY — and the project has *no* performance baseline at all today ("Bounded performance baselines: Planned-absent", 09-15 review coverage matrix)** |
| D18.2 | Baseline report + per-commit regression tripwire | D18.1 | D18.1 |
| D18.3 | Optimizations (direct calls, specialization, HRP tuning) | D17.5 frozen baseline | genuinely last |
| **0019** D19.1 | Reproducible packaging / SBOM / checksums | JARs are already byte-reproducible | mostly available now |
| D19.2 | **Next-GHC adapter drill** (second pinned GHC, JSTG corpus export) | a second GHC pin + the JSTG spec | **Nothing. POLICY — and see plan bug #4** |
| D19.3 | Generated release docs / known limits | D17.3 + D17.5 | genuinely last |
| D19.4 | Upstream/fork inventory | the `bootlibs` patch set | D13.x |

### 2.5 The true graph

```mermaid
flowchart LR
  subgraph W0["Wave 0 — freezes (coordinator)"]
    F1["F1 primop table schema<br/>(585 rows from primops.txt.pp)"]
    F2["F2 JSTG v2.8<br/>FFI declaration records"]
    F3["F3 class/method size-limit<br/>refusal + owner attribution"]
    F4["F4 trace-descriptor schema<br/>+ unclassified-field gate"]
    F5["F5 bootlib strategy ADR<br/>bignum-native · JVM device layer<br/>· foreign-prim intrinsic list"]
    F6["F6 module split · per-module<br/>gates · per-module manifests"]
  end

  F1 --> P1["D13.2a numeric/rep primops"]
  F1 --> P2["D13.2b array/atomic primops"]
  F1 --> P3["D13.2c concurrency primops"]
  F1 --> P9["D13.9 support matrix"]
  F4 --> R1["D12.1 descriptors"]
  R1 --> R3["D12.3 HRP fixed point"]
  R1 --> R5["D12.5 compact serialize"]
  R3 --> R4["D12.4 Weak#/finalizer/deadlock"]
  R4 --> P4["D13.2d weak/stable/compact primops"]
  F2 --> FF1["D15.1/2 FFI decl + downcalls"]
  FF1 --> FF4["D15.4 upcalls/callbacks"]
  FF4 --> FF5["D15.5 safe/unsafe sched"]
  FF1 --> FF6["D15.6 CAPI/export/packaging"]

  F5 --> B1["D13.4 ghc-prim"]
  F3 --> B1
  P1 --> B1
  B1 --> B2["D13.5 bignum-native"]
  P2 --> B2
  B1 --> B3["D13.6 JVM device layer<br/>(NIO · java.nio.charset)"]
  F5 --> B3
  B1 --> B4["D13.7 RTS intrinsics<br/>(54 private-RTS + foreign-prim)"]
  B2 --> B5["D13.8 base closure<br/>+ 200 programs"]
  B3 --> B5
  B4 --> B5
  P3 --> B5
  P4 -.late.-> B5

  B5 --> TH["D14.3/4 TH corpus + GHCi"]
  B5 --> PKG["D16.5 50-package matrix"]
  FF6 --> PKG
  CAB["D16.1 Cabal plumbing"] --> PKG
  HI["D16.2 interface model ADR"] --> CAB
  PKG --> Q["D17.5 frozen campaign"]
  CONF["D17.1/2/3 corpus · runner · matrix"] --> Q
  Q --> OPT["D18.3 optimizations"]
  BENCH["D18.1/2 bench harness + baseline"] --> OPT
  OPT --> REL["D19.1/3 release"]
  ADPT["D19.2 next-GHC drill"] -.evidence.-> REL

  classDef now fill:#1b5e20,color:#fff,stroke:#2e7d32
  class P1,P2,P3,P9,R1,R5,FF1,CONF,BENCH,ADPT,CAB,HI now
```

Green nodes have **no unmet technical prerequisite today**. Under the current goal graph, every one of them is blocked by goal ordering alone.

### 2.6 Deliverables blocked only by POLICY

| Deliverable | Nominal goal | Could start | Why the goal number is the only blocker |
|---|---|---|---|
| Primop extractor + 585-row inventory | 0013 | **now** | Reads `primops.txt.pp` only |
| Numeric/array/concurrency primop families | 0013 | **now** | Their runtime substrates (0006–0011) are complete |
| Support-matrix / zero-unclassified scanner | 0013 | **now** | Schema-driven tooling |
| Class/method size-limit refusal | 0013 (implied) | **now** | Brief C already specifies the change |
| Trace-descriptor schema + build gate | 0012 | **now** | Cheaper as a standing discipline than as a retrofit |
| Independent reachability reference model + corpus | 0012 | **now** | Already exists in `spikes/reachability` |
| Logical compact serialization | 0012 | after F4 | Independent of Weak#/deadlock |
| FFI declaration records in JSTG v2 | 0015 | **now** | A spec change; `java.lang.foreign` already in-tree at 0011 |
| FFM downcalls + C ABI test library | 0015 | after F2 | No 0013 content is consumed |
| Private-RTS/Cmm boundary scanner | 0015/0016 | **now** | Static analysis over pinned sources |
| Cabal compiler-flavour + package DB plumbing | 0016 | **now** | Works against the 0005-subset compiler |
| GHC-testsuite importer + classifier + result DB | 0017 | **now** | Reads `testsuite/` from the pinned source |
| Differential runner generalization + claim-matrix generator | 0017 | **now** | Generalizes an existing runner |
| Benchmark harness + baseline (measurement only) | 0018 | **now** | The tree has no baseline at all; the user's own performance rule says instrument first |
| TH protocol + fake worker + JVM worker skeleton | 0014 | **now** | Only the TH *corpus* needs `base` |
| Next-GHC adapter drill | 0019 | **now** | Needs a second GHC pin, nothing else |

---

## Part 3 — Plan bugs, the critical path, and the wave plan

### 3.1 Plan bugs

#### Plan bug #1 — Goal 0013 must compile `foreign import prim`, which the plan declares a non-goal

**FACT.** `docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md:40` lists among explicit non-goals: "support for handwritten Cmm, `foreign import prim`, assembly, or C code dereferencing `StgClosure *` without explicit ports". §21 repeats it as a known hard boundary. `goals/0013-…md:97` requires: "Unsupported native-layout/Cmm/foreign-prim surfaces fail precisely rather than link incorrectly."

**FACT.** `libraries/ghc-internal/src/GHC/Internal/Prim/Panic.hs:75,78` declares `foreign import prim "stg_paniczh" panic#` and `foreign import prim "stg_absentErrorzh" stg_absentError#`. `GHC.Internal.Prim.Panic` is reachable from ordinary optimized code: `absentError` is what GHC's worker/wrapper pass inserts for absent arguments, which Goal 0005 already compiles at `-O1` (`b7e1f7f3` records the operator's R2 decision that "Goal 0005 carries the -O1 cross-module constructor").

**INFERENCE.** Goal 0013 AC5 ("Bootstrapped `ghc-prim` and selected boot-library closure build from clean checkout") and AC7 ("foreign-prim surfaces fail precisely") are, as written, jointly unsatisfiable: obeying AC7 makes `GHC.Internal.Prim.Panic` refuse, and `ghc-internal` does not build without it. Thirteen further sites in `Stack/Decode.hs` and two in `Stack/CloneStack.hs` (`stg_cloneMyStackzh`) are the same shape, and `cloneMyStack#` is named in `INVARIANTS.md` I-014 as a required proof obligation.

**Fix:** an ADR partitioning `foreign import prim` into (a) a named list of RTS intrinsics the JVM RTS implements (`stg_paniczh`, `stg_absentErrorzh`, allocation counters, `stg_cloneMyStackzh` over the explicit stack — which is *easier* on this architecture than on native GHC), (b) heap/stack-inspection forms classified target-defined, (c) Wasm-only forms excluded by profile, (d) everything else refused. Without that partition, Goal 0013 stops on its first `ghc-internal` module.

#### Plan bug #2 — the 0013 → 0015 ordering is a latent cycle

**FACT.** `state/goal-state.json` gives 0015 `depends_on: ["0013"]`. Goal 0013's non-goals say only "No ordinary external C package campaign; Goals 0015–0016" — silent on `ghc-internal`'s *own* 736 foreign imports. Goal 0013 deliverable 6 reads "JVM versions of selected low-level IO/concurrency/memory modules" (`goals/0013:63`); Goal 0015 deliverable 1 reads "FFI lowering/runtime layer and versioned platform descriptors" (`goals/0015:58`).

**INFERENCE.** The graph is acyclic **only** under the reading "`ghc-internal`'s libc layer is *replaced* by JVM implementations, not called through FFM". That reading is supported by plan §10.5 ("Swap appropriate low-level `base` device implementations for NIO/Selectors and platform adapters") but is never stated as a decision, and nothing in Goal 0013 forbids an implementer from reaching for a downcall — at which point 0013 depends on 0015 which depends on 0013.

**Scale of the replacement (FACT):** 553 distinct foreign symbols; 46 `__hscore_*`; `iconv` in four modules; 40 `capi` imports. **INFERENCE:** most of the libc surface has a direct JVM substitute (`java.nio.file`/`java.nio.channels` for fd I/O, `java.nio.charset` for iconv, `java.time` for `localtime_r`, an errno shim for the handful of paths that truly need it), and the remainder is the 54 private-RTS symbols which are RTS intrinsics either way. So the "replace" route is viable — but it is a multi-week port that no goal currently names as its own deliverable, and it sits on the critical path.

**Fix:** an ADR (Wave 0, F5) that (i) decides JVM-native device layer over FFM downcalls for `ghc-internal`, (ii) enumerates the exceptions that genuinely need a downcall, and (iii) states that Goal 0015's downcall slice may be developed in parallel because 0013 does not consume it.

#### Plan bug #3 — no goal owns the separate-compilation / interface-file model

**FACT.** ADR 0010's hook "chains to the real `codeGen`" so `.hi`/`.o` stay byte-identical to an unhooked build (`goals/0022:223`). That is a *transparency* device for the oracle, not a compilation model. The only downstream mention of interfaces is one Goal 0016 bullet, "JSTG/class/native interface/recompilation artifacts" (`goals/0016:22`), and one acceptance criterion. `hs-boot`, Backpack and mixins are one bullet each.

**INFERENCE.** Unresolved: does the shipped compiler keep invoking native `codeGen` and discard the `.o` (paying full native codegen cost per module, and requiring a native GHC on every user's machine), or does it emit `.hi` without `.o`? That decision determines the compiler CLI, the package-DB layout, recompilation-avoidance keys, and whether a JVM-only distribution is even possible. It is an architectural decision hiding inside a checklist item at the far end of the chain.

#### Plan bug #4 — the version-adapter proof is scheduled last, when it can no longer change the design

**FACT.** `docs/testing/RISK-REGISTER.md` R-027: "Version treadmill repeats Eta failure mode … Detection/gate: Goal 0019 adapter drill". INV-COMP-002 requires JSTG to be "not a serialized dump of unstable GHC datatypes" with "an adapter into the stable contract" per release. The drill runs in Goal 0019, after 0013–0018.

**INFERENCE.** If the drill shows JSTG v2 has absorbed 9.14-specific structure, the remedy is a spec change plus a frontend rewrite plus a re-freeze of every corpus captured against v2 — i.e. the entire 0013–0017 evidence base. Running a *bounded* drill early (export the existing 102-program corpus through a second GHC pin) costs one work package and converts the project's own named existential risk into an early signal. **This is the cheapest high-value reordering in the plan.**

#### Plan bug #5 — Integer/bignum has no home anywhere in the plan

**FACT.** `grep -rniE 'bignum|BigInteger|gmp|integer-gmp' goals/ docs/` returns **zero matches**. `Integer` is not mentioned as a strategy question in any goal, ADR, or architecture document.

**FACT.** `ghc-internal.cabal.in:53-66` requires exactly one of `bignum-native` / `bignum-ffi` / `bignum-gmp`. `Backend/Native.hs` imports only `GHC.Internal.Prim`, `Bignum.WordArray`, `Bignum.Primitives`.

**INFERENCE + recommendation.** `bignum-native` is the correct choice and it is *cheap on this architecture*: it needs only `ByteArray#`/`Word#` primops, which Goal 0011 has already delivered. It also avoids a licensing gate — GMP is LGPL/GPL, and `AGENTS.md` rule 11 requires a recorded license for every dependency, so `bignum-gmp` would force both an FFM dependency and a license decision. A `java.math.BigInteger`-backed accelerator behind the same `Bignum.Primitives` interface is a legitimate **Goal 0018** optimization, but it changes the `BigNat# = ByteArray#` representation assumption used across `Bignum.Integer`/`Natural`, so it must not be the bring-up route. **Record this as an ADR in Wave 0, or Goal 0013 will make it by accident.**

#### Plan bug #6 — the class/method size limit is an ownerless failure path on the path to `base`

**FACT.** `OPERATOR-DECISION-BRIEFS-2026-09-16.md` Brief C: "No size limit is pre-checked anywhere in the compiler … any JVM structural failure (64KB method cap, constant-pool overflow, `run()` switch size) becomes an **ownerless** Failure → exit 3 'a module could not be emitted', losing **the entire multi-module program**". `PYTHON-BACKEND-RETIREMENT-PROPOSAL.md:55` names it unmet prerequisite 1. I confirmed no `65535`/`64K` constant exists in `jvm/compiler/src`.

**INFERENCE.** `base`'s `GHC.Internal.Base`, `GHC.Internal.Read`, `GHC.Internal.Show`, `Data.Map`-scale modules are exactly the inputs that cross these limits, and the RTS's `Dispatcher` design puts every block of a module in one class's `run()` switch (ADR 0012), which concentrates the pressure. This is not a nice-to-have; it is a hard Goal 0013 prerequisite currently classified as a deferred operator decision.

#### Other oversights (shorter)

| # | Oversight | Evidence | Where it should live |
|---|---|---|---|
| 7 | **Text encoding / iconv.** `GHC.Internal.IO.Encoding.Iconv` plus `Encoding.hs`/`Failure.hs`/`TopHandler.hs` reference iconv; the plan gives it half a sentence (§10.5 "encodings") | grep, above | ADR F5 + a D13.6 sub-deliverable: `java.nio.charset` replacement, with a differential corpus for round-trip and `//TRANSLIT`-style failure modes |
| 8 | **Windows/POSIX profile split.** `platform_profile = pure \| ffm-<os>-<arch>-<abi>`; `ghc-internal` carries a large `mingw32_HOST_OS` surface (`__handle_ready`, `_get_osfhandle`, console handlers). A JVM runs on both. Nothing decides whether the JVM target presents as POSIX, as host-OS-transparent, or as a third profile | `foreign import` symbol list | ADR; affects `System.Posix.Internals` CPP and every package that does `#if mingw32` |
| 9 | **Floating-point printing/reading.** `GHC.Internal.Float` uses `__int_encodeDouble`/`__word_encodeDouble`; `show (0.1::Double)` / `read` round-tripping is a classic differential trap, and NaN payload canonicalization is already flagged (Brief B) but never tested | Brief B: "the corpus … never feeds a non-canonical payload through `dneg`/`dadd`" | A named test family under D13.2a and a `target_defined` row (Brief B) |
| 10 | **`unsafeCoerce#` / `reallyUnsafePtrEquality#`.** Plan §12.4 gives `unsafeCoerce#` one line. `reallyUnsafePtrEqualityUpToTag` is a `foreign import prim` in `Heap/Closures.hs`; pointer equality is used for sharing-based optimizations in `Data.Unique`, `Typeable`, and memo tables | grep, above | A classification row per COMPATIBILITY-CONTRACT §5 ("Unsafe observations") plus a test family; JVM reference `==` gives a *usable* answer but the compiler's own transformations change identity, so it must be classified implementation-dependent |
| 11 | **Java `OutOfMemoryError` → Haskell `HeapOverflow`.** INV-STACK-005 handles `StackOverflowError` (as an ADR violation); nothing maps `OutOfMemoryError` or allocation-limit exhaustion to GHC's `HeapOverflow`/`AllocationLimitExceeded` async exceptions | `Main.java:105-109` catches SOE and `RuntimeException \| Error` at the launcher only | Goal 0008/0009 territory, retrofitted; or a small remediation goal |
| 12 | **Startup time and metaspace.** 0018 AC mentions them; no earlier measurement. One JVM process per program run (`jvm/rts/.../Main.java:16-17`) means classloading dominates small programs | 09-15 review; retirement proposal gap 3 ("classloader unload over generations: none") | Wave 1 bench package |
| 13 | **Debugging / stack traces / IPE.** Plan §17 lists fiber/stack snapshots and IPE; no goal owns `HasCallStack`, `GHC.Stack`, or the 13 `Stack/Decode.hs` prims. `error` in `base` carries `HasCallStack` | grep, above | Should be a named D13.x sub-deliverable; on this architecture the explicit stack makes it *easier* than native, which is an argument for doing it early as a differentiator |

### 3.2 Critical path

Measured in **work packages** (a work package = one agent-ownable slice with a frozen input contract, roughly the size of one of the 5–10-commit goal spans observed in 0007–0010).

```
F1 primop table schema
  → D13.2a numeric/representation primops
    → D13.4 ghc-prim + GHC.Internal.{Types,Tuple,CString,Prim}      [needs F3, F5]
      → D13.6 JVM device layer (NIO, charset, errno shim)           [needs F5]
        → D13.8 base closure + 200 programs
          → D16.5 50-package matrix                                  [needs D16.1, D15.6]
            → D17.5 frozen conformance campaign
              → D18.3 optimizations
                → D19.1/D19.3 release
```

**Critical path length: 9 work packages**, of which four (`D13.4`, `D13.6`, `D13.8`, and the bignum/float/encoding sub-packages feeding `D13.8`) are the `bootlibs` module. **Boot-library bring-up is unambiguously the long pole**, and its length is set by the 553-symbol foreign surface and the 585-primop inventory, not by the RTS.

By comparison, the *current* plan serializes roughly 40 identifiable work packages through the 0011→0019 chain at a cap of two write agents. **INFERENCE:** the wave plan below runs the same ~40 packages in 9 waves at 4–6 wide, so the schedule length is bounded by the critical path (9) plus review latency rather than by 40/2 = 20 sequential slots. The realistic ceiling is not agent count but **independent-review throughput** — see the Goal 0010 reopening in §1.2.

### 3.3 Wave plan

Every work package below states: owner module · file allowlist · frozen input contract · definition of done · isolating gate · risk.

#### Wave 0 — enabling refactors and interface freezes (coordinator-owned; F6 first, then F1–F5 in parallel pairs)

| WP | Owner module | File allowlist | Depends on (frozen contract) | Definition of done | Isolating gate | Risk |
|---|---|---|---|---|---|---|
| **F6** module split | `infra`, `governance` | `Makefile`, `scripts/`, `state/`, new `<module>/MANIFEST.json`, `docs/roadmap/FILE-OWNERSHIP.md` | — | `make check-<module>` exists for 12 modules; per-module manifests; `state/leases/<run-id>.json`; root `MANIFEST.index.json` | `make check` unchanged in outcome; a planted cross-module edit is refused by the lease checker | Medium — touches the gate everything depends on. Must be one commit, gated twice |
| **F1** primop table | `primops` | `primops/` (new), generator script, `docs/` row template | pinned GHC `primops.txt.pp` (`ghc_rev` 2c2ebfa8) | 585 rows with plan §13 fields; generator reproduces byte-identically; generates (a) compiler switch stubs that *refuse*, (b) RTS intrinsic stubs that *refuse*, (c) failing test skeletons, (d) doc rows | `make check-primops`: regeneration is byte-identical; zero-unclassified scanner passes; every row has a test id | Low — pure generation. Highest leverage in the plan |
| **F2** JSTG v2.8 FFI records | `jstg-spec` | `docs/spec/JSTG-V2.md`, `schemas/jstg-v2.schema.json`, `jstg2/`, `jstg2/fixtures/`, `frontend/` | JSTG v2.7 | FFI declaration records specified with positive **and** negative fixtures per rule (the `test_fixtures.py` discipline); frontend emits them; validator refuses malformed ones; N03's current blanket refusal narrows to "declared but unimplemented" | `make jstg2-tests` | Medium — a spec change re-pins `test_normative_documents_frozen.py` and every fixture |
| **F3** size-limit refusal | `compiler` | `jvm/compiler/src/.../Codegen.java`, `Main.java`, corpus negatives | ADR 0011/0012 | Method-size, constant-pool and `run()`-switch limits pre-checked; failure attributed to `b.owner` and flows through the existing per-binding retry loop; diagnostic worded per Brief C | `make check-compiler` + an oversized-module negative corpus case | Medium — Brief C warns a pool overflow can refuse several innocent bindings; that is accepted and must be documented |
| **F4** trace-descriptor schema | `rts-core` | `jvm/rts/src/.../Info.java`, a new descriptor source, a build-time scanner | ADR 0003, REACHABILITY-AND-GC §4 | Every Java reference field in `jvm/rts/src` is classified into the §4 edge classes; an unclassified field **fails the build**; a planted unclassified field is seen failing | `make check-rts-core` | Low-Medium — retrofit over ~54 classes. Cheaper now than after 0013/0015 add more |
| **F5** bootlib strategy ADR | `governance` | `docs/adr/0014-*.md` | plan §13, §15; INV-FFI-003 | Decides: bignum backend = `bignum-native`; device layer = JVM-native (NIO/charset/time) with a named downcall exception list; `foreign import prim` partitioned into RTS-intrinsic / target-defined / profile-excluded / refused; Windows-vs-POSIX profile presentation | Operator acceptance commit | **High — this is the decision that makes 0013 ⊀ 0015 true rather than accidental. Must not be delegated** |

#### Wave 1 — six independent packages

| WP | Owner module | File allowlist | Frozen input | Done | Gate | Risk |
|---|---|---|---|---|---|---|
| 1.1 numeric/rep primops | `primops`, `compiler` | `primops/rows/numeric*`, `Primops.java`, `tests/primops/numeric/` | F1 | every numeric/sized/float row implemented or classified; differential corpus per family; Brief B's `target_defined` rows added to the profile | `make check-primops-numeric` | Low. Absorbs Brief B |
| 1.2 array/atomic primops | `primops`, `rts-mem` | `primops/rows/mem*`, `HsArray`, `ByteArray`, `MutVar`, `tests/primops/mem/` | F1, Goal 0011 | ditto for array/byte-array/atomic families; MemOrder rows for each | `make check-primops-mem` | Low |
| 1.3 HRP + reference model | `rts-reach` | new `jvm/rts/src/.../reach/`, `tests/reach/`, reuse `spikes/reachability` corpus | F4 | global safepoint + root publication + strong trace + ephemeron fixed point; agrees with the independent tracer on the 32-graph corpus under **all** enumeration orders (the A-09 amendment's standard) | `make check-rts-reach` | Medium — ADR 0003's host-GC interaction is still untested and must be discharged here |
| 1.4 FFM downcalls | `rts-ffi`, `compiler` | new `jvm/rts/src/.../ffi/`, `Codegen` FFI arm, `nix/ffi-testlib/`, `tests/ffi/` | F2 | scalar + struct/union downcalls against a Nix-built C oracle; owner scopes; use-after-close negatives | `make check-rts-ffi` | Medium — supply chain for the test library; INV-FFI-001/002 obligations |
| 1.5 conformance corpus | `conformance` | new `conformance/`, reads pinned `testsuite/` | — | GHC testsuite imported, classified by feature, result DB schema, runner that can execute the *existing* 0005–0011 corpora through it | `make check-conformance` | Low — purely additive, zero conflict with any other package |
| 1.6 bench baseline | `bench` | new `bench/` | — | harness with machine/JVM/GC/warmup/sample manifests; baseline over the existing corpus; startup and metaspace measured separately; raw samples retained | `make bench-check` (methodology only; numbers are evidence) | Low. Measurement only — must be explicitly scoped as *not* optimization |

Plus **two** read-only reviewers (the Goal 0010 reopening argues for raising the reviewer cap from one to two).

#### Wave 2

| WP | Module | Frozen input | Done | Gate |
|---|---|---|---|---|
| 2.1 concurrency/exception primops | `primops`, `rts-conc` | F1 | families implemented/classified with stress coverage | `check-primops-conc` |
| 2.2 Weak#/finalizer/deadlock | `rts-reach` | 1.3 | exactly-once transitions; blocked-indefinitely without losing catchable continuations; resurrection cases | `check-rts-reach` |
| 2.3 upcalls/callbacks/bound threads | `rts-ffi` | 1.4 + `rts-conc` | reentrant and foreign-thread callbacks; safe/unsafe/interruptible scheduler transitions | `check-rts-ffi` |
| 2.4 `ghc-prim` + core `GHC.Internal.*` | `bootlibs` | F3, F5, 1.1 | `ghc-prim` and `GHC.Internal.{Types,Tuple,CString,Prim,Prim.Panic}` compile and link; RTS intrinsics for the named prim list | `check-bootlibs-core` |
| 2.5 interface/separate-compilation ADR + model | `compiler`, `governance` | ADR | decides `.hi`-without-native-`.o`; recompilation keys defined | `check-compiler` |
| 2.6 differential runner + claim matrix | `conformance` | 1.5 | normalizer, result DB, generated claim-matrix skeleton per COMPATIBILITY-CONTRACT §6 | `check-conformance` |

#### Wave 3

2.2 → **3.1** weak/stable/compact/inspection primops (`primops`). 2.4 + 1.2 → **3.2** bignum-native + `GHC.Internal.Float` + numeric show/read (`bootlibs`). 2.4 + 2.3 → **3.3** device layer: FD I/O on NIO, encodings on `java.nio.charset`, errno shim, `GHC.Event` on the 0010 `NioWait` (`bootlibs`) — *the longest single package in the plan*. 2.5 → **3.4** Cabal flavour + package DB + recompilation (`cabal`). **3.5** TH protocol + worker skeleton (`th`). **3.6** next-GHC adapter drill (`frontend`, `jstg-spec`) — pulled forward from 0019.

#### Wave 4

**4.1** `base` closure + ≥200 programs (`bootlibs`) — critical path. **4.2** TH corpus + GHCi (`th`). **4.3** CAPI shims, foreign export, native packaging (`rts-ffi`). **4.4–4.5** two disjoint package-overlay groups (`overlay`). **4.6** diagnostics/IPE/`HasCallStack` (`rts-core` + `bootlibs`).

#### Wave 5

**5.1** 50-package matrix. **5.2** the frozen conformance campaign, run as parallel shards (the one place where many agents help *and* the protected-corpus rule already contemplates it: "Implementation agents only for individual discovered regressions"). **5.3** release packaging/SBOM.

#### Wave 6

**6.1–6.2** two disjoint optimization writers against the frozen baseline. **6.3** release docs, upstream inventory, final review.

---

## Part 4 — Module / submodule architecture

### 4.1 Candidate modules

| Module | Current paths | Inbound (consumes) | Outbound (provides) | Must be frozen first | Placement |
|---|---|---|---|---|---|
| `jstg-spec` | `docs/spec/JSTG-V2.md`, `schemas/jstg-v2.schema.json`, `jstg2/` (5,062 ln), `jstg2/fixtures/` | — | the JSTG v2 contract, an independent validator CLI, per-rule fixtures | v2.8 FFI records (F2); a primop feature vector | **(a) directory + own gate.** Its independence from producer and consumer is mechanically enforced (`jstg2/test_independence.py`) and must stay so |
| `frontend` | `frontend/` (914 ln), `patches/ghc/` (15,949 ln) | `jstg-spec` | JSTG documents; `.hi`/`.o` transparency | the GHC pin; the hook splice point | (a) |
| `compiler` | `jvm/compiler/` (4,522 ln, 7 files) | `jstg-spec`, `primops`, `rts-core` ABI | classfiles + `.link.json` | dispatcher ABI (ADR 0012); class naming; **size-limit refusal (F3)** | (a) → (b) once `bootlibs` starts |
| `rts-core` | `Abi`, `Code`, `Dispatcher`, `Fiber`, `Con`, `Info`, `Thunk`, `Pap`, `Apply*`, `*Frame`, `Linker`, `Loader`, `Json`, `HsException` | — | the RTS ABI | ABI constants, frame inventory, `Info` kinds, **descriptor schema (F4)** | (a) |
| `rts-conc` | `Scheduler`, `Capability`, `MVar`, `Stm`, `StmTxn`, `TVar`, `SparkPool`, `TimerService`, `BoundThread`, `NioWait`, `Async*`, `WaitEdge` | `rts-core` | scheduler + blocking API | BLOCK/YIELD protocol; wait-edge API | (a) |
| `rts-mem` | `HsArray`, `ByteArray`, `MutVar`, `NativeSegment`, `Addr`, `StableTable` | `rts-core` | value shapes, memory ops | `Con` field-shape family (ADR 0012 §7); MemOrder table | (a) |
| `rts-reach` | *new* (Goal 0012); seed from `spikes/reachability` | `rts-core`/`-conc`/`-mem` descriptors | HRP, `Weak#`, deadlock detection | descriptor schema + unclassified-field gate | (a) |
| `rts-ffi` | *new* (Goal 0015); `NativeSegment` already uses FFM | `rts-core`, `rts-mem` | downcalls, upcalls, owner scopes | FFI ABI table; safety classification | (a) |
| `primops` | *new*; today only `Primops.java` (72 of 585) | pinned `primops.txt.pp` | one generated table → compiler switch + RTS intrinsics + docs + test skeletons | **the table schema (F1) — the single most valuable freeze** | (a), fully generated |
| `bootlibs` | *none*; `boot/` is reserved in `FILE-OWNERSHIP.md` | `primops`, `rts-*`, `compiler` | patched `ghc-prim` / `ghc-internal` / `base` | overlay patch format; device-layer contract (F5) | **(c) flake input pinned by rev+hash, with the patch set in-tree under `patches/bootlibs/`** — see 4.3 |
| `conformance` | `tests/goal000N/`, `oracle/000N/` (8,795 manifest entries) | compiler + rts + bootlibs | corpus, differential runner, result DB, GHC-testsuite subset | runner/result-DB schema; normalizer ownership (I-060) | (a) for code; **evidence to a content-addressed store** |
| `bench` | *new* | a runnable program | harness, sample DB, baseline | methodology manifest | (a) |
| `infra` | `scripts/` (18,232 ln), `nix/` (8,276 ln), `MANIFEST*`, `artifacts/` | — | hashes, sandbox, agent runner, Nix | manifest scoping | (a) |
| `governance` | `goals/`, `docs/adr/`, `state/`, `goal-prompts/`, `AGENTS.md` | — | the goal graph | — | (a), coordinator-only, never leased |
| `legacy-backend` | `backend/` (11,850 ln, 262 tests) | — | — | — | **retire** (Brief A); it is a `make check` prerequisite paying full gate cost on every commit for a frozen artifact |

### 4.2 Honest assessment of real git submodules for an LLM-agent workflow

**In favour**

1. **Write isolation becomes physical.** A file allowlist stops being a lease file the runner must check and becomes a repository boundary git enforces. `state/leases.json` — a single JSON file every write agent must update — disappears as a conflict point.
2. **Gate isolation.** `make check` today has 30 prerequisites (`Makefile:106`) including `backend-tests` for a frozen artifact, `spikes-build-check`, and a known-flaky `d9c-attribution-probe-check`. The governor prompt's rule 4 requires the whole thing green *before every commit*. Per-repo gates would cut per-commit latency by roughly the ratio of module size to tree size.
3. **Manifest isolation.** Per-repo `MANIFEST.json`/`SHA256SUMS` would end the 16,374-line hash churn per 8 days and the guaranteed conflict between any two concurrent agents.
4. **Per-module 50-commit review clocks.** Today rule 5 stops *all* feature work; with six agents it would fire roughly every 8 days of wall time and halt everything.
5. **Pin bumps are legible interface events.** `git diff` showing `jstg-spec: abc→def` in the `compiler` repo is exactly the "frozen contract consumed" record the plan wants.

**Against (and these are the ones that bite this project specifically)**

1. **Atomic cross-module change becomes impossible, and this project's characteristic commit is cross-cutting.** `518e5280` "Admit and codegen function values, PAPs, and generic apply" touches compiler + RTS + tests + oracle in one commit. Under submodules that is four commits plus a pin bump, and *no single commit is buildable or bisectable*. This directly contradicts `AGENTS.md` rule 2 ("small, coherent, buildable commits") and rule 4 (failing-first regression *plus* fix, reviewable together).
2. **The strongest INV-TEST-001 mechanization breaks.** `tests/goal0005/test_order.py` recomputes *from git history* that expected outputs were frozen before any lowering commit that could have been steered by them — the 09-15 review calls it "the strongest implementation of INV-TEST-001 in the tree". Across repositories, "was the oracle frozen before the lowering commit?" becomes a cross-repo temporal question with no single history to recompute from. Likewise `test_normative_documents_frozen.py` pins document digests tree-wide.
3. **Bisect and blame die at every boundary** — for a project whose primary defect-finding instrument is adversarial review of a diff, and whose recent history is full of "repair round N found that repair round N−1 was one layer short".
4. **LLM agents handle submodules badly.** Detached HEADs, forgotten `--recurse-submodules`, committed-stale pins. The tree already carries 97 worktrees and a `state/leases.json` whose first record expired on 2026-09-05; adding submodule pin state is another drift surface with no gate.
5. **Review load multiplies.** `AGENTS.md` rule 6 makes the coordinator the sole integration governor; it would now review N diffs plus N pin bumps per logical change.

### 4.3 Recommendation

**Do not convert the monorepo to git submodules.** What the operator actually wants — "separate agents own separate things, with frozen interfaces" — is achieved by **module-scoped ownership + module-scoped gates + module-scoped manifests**. Git worktrees already give write isolation; what is missing is *gate* isolation and *manifest* isolation, and both are Makefile-and-tooling changes, not repository-topology changes.

Concretely:

- **(a) In-monorepo modules** for all thirteen code modules, each with its own `make check-<module>` target, its own `<module>/MANIFEST.json`, its own review clock, and an entry in a new module ownership table in `FILE-OWNERSHIP.md`. A root `MANIFEST.index.json` holds module manifest digests so the tree-wide integrity property survives.
- **(c) One flake input**: `bootlibs`. A patched fork of `ghc-prim`/`ghc-internal`/`base` is a genuine third-party tree with its own upstream, license, and rebase burden (Goal 0019 requires an "upstream/fork inventory with ownership and rebase burden"). Pin it by rev + hash per `AGENTS.md` build policy, and keep the *patch set* in-tree under `patches/bootlibs/` so patch changes stay atomic with the compiler/RTS changes that motivate them.
- **Evidence, not code, is the real size problem.** `oracle/` is 553 MB and 8,795 of 10,005 manifest entries. Move it to a **content-addressed evidence store referenced by digest** (the project already has the machinery: Goal 0020's hash-bound artifact chain). This is the single largest governance-overhead win available and it needs no interface freeze and no ADR about module boundaries.
- **(b) real submodules**: reserve for later, and only if the module-scoped scheme proves insufficient. The one plausible future candidate is `conformance` once the GHC-testsuite corpus dwarfs the code — and even then, a content-addressed corpus is the better tool.

---

## Part 5 — Governance changes required

Each needs explicit operator approval plus an ADR (`AGENTS.md` rules 5, 6, 8, 13 and `MULTI-AGENT-ORCHESTRATION.md` are all implicated).

| # | Artifact and current text | Proposed replacement | Why |
|---|---|---|---|
| **G1** | `docs/operations/MULTI-AGENT-ORCHESTRATION.md` §2: "Default maximum: `2 write-capable subagents / 1 read-only reviewer / 1 expensive build/test job`" | "Default maximum: one write-capable subagent per owned module, to a cap of **six**, plus **two** read-only reviewers, plus one expensive native/GHC build. Two agents may never hold write leases whose module sets intersect. Any slice that edits a frozen interface is coordinator-only regardless of module." | Two writers is the binding constraint on a 40-package remainder. Raising reviewers from one to two is not optional: Goal 0010 was marked complete and then reopened for 3 critical + 6 high one day later |
| **G2** | `GROK_HANDOFF.md` §Parallelism: "Never parallelize goals with a dependency relationship." | "Never parallelize two work packages where one consumes an interface the other has not yet frozen. Goal numbers are scheduling records, not dependency facts; the dependency of record is the frozen-interface graph in `docs/roadmap/INTERFACE-MAP.md`." | This single sentence is what forbids all sixteen POLICY-blocked deliverables in §2.6 |
| **G3** | `AGENTS.md` rule 8: "Every non-trivial task has an active goal." `state/goal-state.json`: `"active_goal": "0011"` (a single string) | Rule 8 → "…; several goals may be active concurrently when their work packages own disjoint modules and no active goal consumes an unfrozen interface of another." Schema → `"active_goals": ["0013", "0017", …]` plus a `work_packages` array with `{id, goal, module, requires_interfaces, provides_interfaces}` | The single-string field is a hard structural block on any concurrency above one goal |
| **G4** | Governor prompt rule 4: "`make check` (with a timeout) passes on the staged tree before each commit." `Makefile:106` lists 30 prerequisites | Two-tier: "`make check-<module>` passes before each commit in that module. `make check` (all modules) passes before each goal activation, each interface-freeze commit, and each completion record. A module gate may never be weakened to compensate for a slow global gate." | The biggest throughput change available. Today every commit pays for `backend-tests` (a frozen artifact), `spikes-build-check`, and a flaky `d9c-attribution-probe-check`. With six agents the global gate becomes a serialization point they all queue on |
| **G5** | `AGENTS.md` rule 5: "Every 50 commits, stop feature work for an … review. Plan it at 45." | "Every 50 commits **per module**, that module stops feature work for a review. A tree-wide review is required every 200 commits, at any interface-freeze commit, and at any change to an accepted ADR." | At 47 commits/day historic and six agents, the current rule halts the whole program every ~1–2 days |
| **G6** | Root `MANIFEST.json` (10,005 entries, 88% `oracle/`) + `SHA256SUMS`, regenerated by `make hashes` on every commit | Per-module `<module>/MANIFEST.json`; root `MANIFEST.index.json` of module digests; evidence trees hashed once at freeze and referenced by digest, not re-walked | 16,374 lines of pure hash churn in 8 days, and a **guaranteed merge conflict between any two concurrent write agents**. This is the most mechanical scaling failure in the governance design |
| **G7** | `state/leases.json` — one file, all leases, every write agent updates it | `state/leases/<run-id>.json`, one file per run; the runner computes overlap across the directory | Same conflict-point argument; also the current file still carries a 2026-09-05 entry as its first record (stale-metadata risk, R13) |
| **G8** | `docs/roadmap/FILE-OWNERSHIP.md` — coordinator-only list + "safe delegation examples" | Add a normative module table: module · owner role · gate target · manifest path · frozen interfaces · deny-list. Make the lease checker read it | Turns ownership from prose into a machine-checkable property |
| **G9** | `goals/INDEX.md` + `state/goal-state.json` goal→goal edges | Retain goal edges as the *narrative* record; add the work-package→interface graph as the *normative* one. `make goal-next` becomes `make wp-next` returning **all** currently unblocked packages | Without this, the governor has no mechanical way to find the parallel frontier |
| **G10** | Goal 0013 AC (`goals/0013:94`) — the staleness audit's flagged criterion-94 revision, still pending | Apply the audit's recommended revision **and** add the F5 partition of `foreign import prim` before activation | Plan bugs #1/#5 both land in Goal 0013's criteria; fixing them after activation would require an invalidating revision, which `AGENTS.md` rule 8 discourages |

### Governance overhead that scales badly with parallel agents

Ranked by measured cost:

1. **Global manifest refresh** (G6) — 16,374 lines / 8 days; O(agents²) conflicts.
2. **Global `make check` before every commit** (G4) — 30 targets including a frozen artifact's suite and a known-flaky probe; every agent queues on it.
3. **Single `active_goal` string** (G3) — a hard structural cap of one.
4. **Tree-wide 50-commit review halt** (G5) — with six agents it fires every 1–2 days and stops everyone.
5. **Single `state/leases.json`** (G7) — a write-conflict point on the concurrency-control mechanism itself.
6. **Single coordinator reviewing every diff** (`AGENTS.md` rule 6) — **do not relax this one.** It is the project's main quality mechanism, and the Goal 0010 reopening shows it is already at its limit. Scale it with more *reviewers* (G1), not by loosening the rule.
7. **`backend/` still gated** (Brief A) — 262 tests of a frozen artifact on every commit. Approving Brief A step 1 costs one commit and is free throughput.

---

## Appendix — evidence index

| Claim | Command / location |
|---|---|
| 585 primops | `grep -c '^primop ' <ghc-src>/compiler/GHC/Builtin/primops.txt.pp` |
| 72 primop names implemented | `grep -oE '"[a-zA-Z0-9]+#"' jvm/compiler/src/ghcjvm/compiler/Primops.java \| sort -u \| wc -l` |
| 736 foreign imports in `ghc-internal` | `grep -rh 'foreign import' <ghc-src>/libraries/ghc-internal/src \| wc -l` |
| 553 distinct foreign symbols; 54 private-RTS | symbol extraction + prefix classification, §2.3 |
| 585 unsafe / 46 safe / 30 interruptible / 40 capi / 29 prim | per-annotation greps over `ghc-internal/src` |
| bignum backend flags | `<ghc-src>/libraries/ghc-internal/ghc-internal.cabal.in:53-66, 392-399` |
| `Native.hs` needs no FFI | `<ghc-src>/libraries/ghc-internal/src/GHC/Internal/Bignum/Backend/Native.hs:12-30` |
| FFM already in-tree at Goal 0011 | `jvm/rts/src/ghcjvm/rts/NativeSegment.java:4-6` |
| No bignum/Integer mention in the plan | `grep -rniE 'bignum\|BigInteger\|gmp\|integer-gmp' goals/ docs/` → 0 hits |
| No `target_defined` in the profile | `grep target_defined profiles/initial-profile.json` → no match |
| `goal0005_expected --check` ungated | `grep goal0005_expected Makefile` → no match |
| `Json` depth limit added | `jvm/rts/src/ghcjvm/rts/Json.java:49,62,381` |
| `nixpkgs` still a branch ref | `flake.nix:6` |
| Manifest composition | `MANIFEST.json` parsed: 10,005 entries, 8,795 under `oracle/` |
| Commits/day, per-goal churn | `git log --format='%ad' --date=short`; `git rev-list A..B --count`; `git log A..B --numstat` |
| Goal 0010 reopening | `866932da`, `90c80b1b`, `c4c74eac`, `061265f0`, `9060cffe` |
| Goal 0011 AC state | `oracle/0011/AC-STATUS.md` |
| Gate flakiness | `oracle/0011/evidence/2026-09-20-completion-gate/make-ready.log` (`d9c-attribution-probe-check` Error 1) and sibling `-fail-*` logs |
| Clean checkout 19/21 | `oracle/0005/evidence/2026-09-18-clean-checkout/check-report.log` |
