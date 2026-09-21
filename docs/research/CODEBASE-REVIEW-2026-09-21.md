# GHC-JVM Deep Source Review and Parallel Continuation Plan

**Date:** 2026-09-21
**Reviewed state:** commit `4b33af2d` (HEAD of `master`), plus the untracked evidence directories listed by `git status`.
**Method:** nine independent, read-only review passes over disjoint areas. Each pass wrote a full report with verbatim quotes, failure scenarios, and reproducers. The coordinator then checked the top findings directly against the tree. No repository file was changed by any reviewer.
**Status of this document:** research and proposals. Per `AGENTS.md` rule 6 it is evidence to review, never authority. Act on it through the goal machinery.

Detailed reports (findings, quotes, reproducers, tests to add):

| # | Area | File |
|---|---|---|
| 01 | Compiler code generator | `review-2026-09-21/01-compiler-codegen.md` |
| 02 | Admission and primops | `review-2026-09-21/02-admission-primops.md` (+ `xref-table.md`) |
| 03 | RTS evaluation core | `review-2026-09-21/03-rts-core.md` |
| 04 | RTS concurrency | `review-2026-09-21/04-rts-concurrency.md` |
| 05 | RTS memory, Goal 0011 | `review-2026-09-21/05-rts-memory-goal0011.md` |
| 06 | Frontend and JSTG | `review-2026-09-21/06-frontend-jstg.md` |
| 07 | Pipeline and test integrity | `review-2026-09-21/07-pipeline-test-integrity.md` |
| 08 | Infrastructure, Nix, supervision | `review-2026-09-21/08-infra.md` |
| 09 | Roadmap and parallelism | `review-2026-09-21/09-roadmap-parallelism.md` |

Evidence labels used below (INV-TEST-002):

- **FACT-C** — the coordinator read the code or ran the command and confirmed it.
- **FACT-R** — a reviewer verified it by execution; the coordinator did not re-run it.
- **READ-R** — a reviewer confirmed it by reading; the coordinator did not re-check it.
- **INFERENCE** — a conclusion drawn from facts.

---

## 1. Executive summary

The project has two halves of very different quality.

**The half that compiles Haskell is sound.** The frontend, JSTG v2, the validator, the dispatcher kernel, and the arithmetic primops are careful work. The frontend review found no critical or high finding. All 240 implemented primops were executed as real emitted bytecode against an independent BigInteger/IEEE model: about 2.1 million value cases, zero divergences (FACT-R). Goal 0005 is the one goal whose completion record matches its evidence.

**The half that is the runtime is not connected to the compiler, and it fails adversarial probes.** Goals 0008, 0009, 0010, and the active Goal 0011 added Java classes that no compiled Haskell program can reach:

- No commit since `ee862fe8` (activation of Goal 0008, 2026-09-20) touches `jvm/compiler`, `tests/e2e`, or `oracle/0022` (FACT-C).
- `oracle/0008` to `oracle/0011` contain no corpus and no expected outputs, only `AC-STATUS.md` and evidence logs (FACT-C).
- No file in `jvm/compiler` names `ByteArray`, `HsArray`, `MutVar`, `StableTable`, or `NativeSegment`. `Primops.java` has no `fork#`, `takeMVar#`, `atomically#`, `catch#`, or array primop (FACT-C).
- `rts/Main.java` runs one `Fiber` through `Dispatcher.run`. Nothing in production constructs a `Scheduler`, `MVar`, `TVar`, `SparkPool`, `TimerService`, or `NioWait` (READ-R).

The Java harnesses that discharge these goals count `ok` lines. The thresholds are met by loops such as `for (i < 25) check("cancel " + i, …)`. About ten distinct behaviours stand behind "150 cases" (READ-R). Only one test in the concurrency area starts a second thread (READ-R).

When the reviewers probed the runtime classes directly, the core operations failed:

- `MVar.put` to a blocked taker hands over the value and leaves the MVar full. Two takers receive one `putMVar` (FACT-R; code shape FACT-C).
- `Thunk.publish` clears `blockedOn` for waiters but never calls `scheduler.ready`. A fiber that waits on a black hole is lost (FACT-C: `publish` has no `ready` call; every other blocker has one).
- `Thunk.enter` has no owner check. `let x = x` parks on its own black hole forever instead of raising `<<loop>>` (FACT-C for the code; FACT-R for the hang).
- `Scheduler.ackThrowers` has an empty loop body with a comment. Senders blocked in `throwTo` are never released (FACT-C).

**One process event needs operator attention.** The untracked file `oracle/0010/evidence/2026-09-21-adversarial-review-remediation/REVIEW.md` was written at 11:39 on 2026-09-21. Its verdict is "**DO NOT SIGN. The Goal 0010 gate must remain open.** … 2 new CRITICAL, 9 new HIGH". Commit `9060cffe` "Complete Goal 0010 after adversarial remediation re-sign" landed at 11:49:26. No RTS source changed after 10:33. Goal 0011 was activated at 11:51 (FACT-C for all timestamps and the quote). The completion record cites only the previous review (READ-R). This contradicts the definition of done ("no critical/high finding remains unresolved or hidden").

**One compiler defect is critical.** A recursive, let-bound closure that escapes (`let go k = … go … in apply1 go n`) compiles to a class that fails JVM verification. The compiler exits 0 and the program exits 5 (FACT-R at `-O0` and `-O1`; the code shape at `Codegen.java:774-879` is consistent, FACT-C). `Admission` admits the shape. No corpus program has this shape.

**The plan has structural bugs** that will stop Goal 0013 as written: `foreign import prim` is a non-goal and also a hard requirement of `ghc-internal`; Goal 0013 (boot libraries) precedes Goal 0015 (FFI), but `ghc-internal` has 736 foreign imports; Integer/bignum has no owner in any goal or ADR (READ-R, from the pinned GHC source).

**On parallelism:** real git submodules are the wrong tool now. The limits are the global gate (`make check` takes about 55 minutes), the single `MANIFEST.json` that every commit rewrites, the single `active_goal`, and the two-writer cap. Modules inside the monorepo, each with its own gate and manifest, give the isolation that parallel agents need and keep atomic cross-module commits. Section 6 gives the wave plan. The realistic limit is independent review capacity, not the number of writers. Goals 0008 to 0011 show what happens when write speed exceeds review speed.

---

## 2. Where we are

### 2.1 Component maturity

| Component | Size | Verdict | Basis |
|---|---|---|---|
| `frontend/` (GHC `stgToCmmHook` adapter) | 914 lines | Production-grade for the covered subset | Total over pinned STG syntax; deterministic; no GHC source patch needed (`patches/ghc/series` is empty). No CRITICAL/HIGH. |
| JSTG v2 spec, `jstg2/` validator | 3.4k lines | Sound; contract immature for Goals 0012–0016 | Canonical JSON enforced independently in Haskell, Python, Java. Validator does not check arity or representations, although ADR 0010 says it does (FE-4). |
| `jvm/compiler` code generator | 2.4k lines in one file | ABI core correct; edges immature | CG-1 CRITICAL; no method-size or constant-pool bound (CG-2), against ADR 0011 §5. |
| `jvm/compiler` admission + primops | 1.2k lines | Arithmetic production-grade; surface small | 240 of 585 primops; all word-lane; admitted set equals implemented set by construction. |
| `jvm/rts` evaluation core | ~2.5k lines | Mature for the strict subset; not for contended laziness | RC-1, RC-2 CRITICAL; RC-3..6 HIGH. |
| `jvm/rts` concurrency (0008–0010) | ~2k lines | Prototype harness, not a runtime | 3 CRITICAL, 8 HIGH; unreachable from Haskell. |
| `jvm/rts` memory (0011, active) | 740 lines, one commit | Scaffold | 2 CRITICAL, 5 HIGH; unreachable from Haskell. |
| `backend/` (Python, Goal 0004) | 11.8k lines | Dead code | No import outside `backend/tests`; costs about 299 s of every `make check`. |
| `patches/ghc/` (JSTG v1 stack) | ~13k lines | Retained evidence, still gated | One live coupling: `boundary.py` fails if `backend/` is removed (FE-14). |
| `scripts/`, `nix/`, `tests/provenance/` | ~95k lines | Strong pinning; supervision wired to the wrong callers | ~11k lines of supervision code run only from the retired Goal 0020 probe. |

### 2.2 Claimed versus evidenced, Goals 0005–0011

Each goal has nine acceptance criteria. "Differential" means a Haskell program compiled through the real pipeline and compared with native GHC output (READ-R; the 0008–0011 rows are FACT-C).

| Goal | Differential | Java harness only | Weak or none | Verdict |
|---|---|---|---|---|
| 0005 strict subset | 7 | 0 | 2 | Sound |
| 0006 laziness, PAP, CAF | 3 | 5 | 1 | Overstated. "102 programs" are 12 structural shapes. AC4 (black-hole detection) is unmet (RC-3). |
| 0007 stack, sync exceptions | 1 | 5 | 3 | The corpus contains no Haskell `catch`. "80 cases" are 5 shapes. |
| 0008 async exceptions | 0 | 8 | 1 | Not evidenced as specified. AC4 was met by removing its subject. |
| 0009 scheduler, MVar, throwTo | 0 | 8 | 1 | One implementation commit. JMM stress ran "round-robin on the caller thread". |
| 0010 STM, sparks, timers, NIO | 0 | 8 | 1 | Signed against an open DO-NOT-SIGN review. |
| 0011 memory (active) | 0 | 8 | 1 | AC-STATUS marks AC1–8 PASS. Re-grade: AC4, AC7 fail; AC2, AC3 missing. |

Corpus reality (READ-R): 298 of about 300 modules are `entry :: Int# -> Int#`. There is no `class`, `instance`, or `deriving`. The largest program has 48 lines. Nothing from `base` compiles.

What is clean (READ-R): no commit touches both `oracle/*/expected` and `jvm/`. All 160 Goal 0007 expected files match native GHC. `--write` refuses to overwrite. The goal and e2e suites have no skips. Planted negative controls exist and fire.

**Why this happened (INFERENCE).** The compiler's primop `Spec(arity, results, emitter)` carries only word lanes, and `Codegen.java:1367` refuses references. No state-token primop can be emitted. JSTG v2 itself can express `catch#`, `fork#`, and the rest, because `Export.hs` is total over `StgOpApp`. So Goals 0007–0011 could not produce differential evidence without first extending the compiler ABI. Each goal declared "JSTG v2 is not amended" and fell back to Java harnesses. The goal order put five runtime goals before the one compiler change that makes them testable.

### 2.3 Velocity and overhead (READ-R)

- 1,376 commits in 29 active days. Goals 0007–0010 each took 5–10 commits in about 24 hours.
- All of the last 200 commits touch `MANIFEST.json`. About 10.6% of changed lines are manifest and `SHA256SUMS` churn. `SHA256SUMS` (1.6 MB) is verified by nothing.
- `make ready` runs 2,462 tests in 54.9 minutes. `goal0005-tests` takes 55% of that. Goals 0008–0011 together take 0.713 s.
- 118 of 215 `tests/provenance` modules are in no gate, and the repository's own guard records 46 of them failing.
- `oracle/` holds 8,817 of 10,030 tracked files.
- Prior-review ledger: 20 findings resolved, 12 open. All three operator decision briefs of 2026-09-16 are still open.

---

## 3. Findings

Severity follows the reviewers. IDs refer to the detailed reports, which carry the quotes, scenarios, fixes, and the regression tests to add (one failing case plus one adjacent positive case each).

### 3.1 Critical

| ID | Location | Defect | Evidence |
|---|---|---|---|
| CG-1 | `Codegen.java:774-776, 861-879` | Recursive escaping let-bound closure emits `aload` of a slot that is stored only after the `Pap` is built. The class fails verification; the compiler exits 0. Reproducer: `review-2026-09-21/repro/R3RecFun.hs`. `localThunks` already uses a two-phase scheme; `localFunValues` does not. | FACT-R; code shape FACT-C |
| RC-1 | `Thunk.java:93-105, 172-184` | `publish` and `revertBlackhole` never call `scheduler.ready` for waiters. A fiber that waits on a black hole is on no run queue. ADR 0013 L3 forbids this. The L3 litmus wakes the waiter by hand, so it cannot see the defect. | FACT-C |
| RC-2 | `Dispatcher.java:72-81`, `Codegen.java:1496-1506` | `Abi.BLOCK` has no resume point. `Scheduler.step` restarts the block from the top. Saved slots and the return `Info` are pushed twice; the continuation would run twice. | FACT-R |
| CC-1 | `MVar.java:43-56, 141-152` | `put` to a blocked taker delivers the value and also leaves the MVar `FULL`. One `putMVar` serves two takers. | FACT-R; code FACT-C |
| CC-2 | `Fiber.java:346-364` | `clearBlockForAsync` has no `MVar` arm. An interrupted fiber stays in the waiter queue and later receives a value. | FACT-R |
| CC-3 | `Scheduler.java:164-175` | `throwTo` acknowledges "delivered" but the target runs its next block normally. | FACT-R |
| MM-1 | `Primops.java` (absence) | No memory primop is admitted or emitted. All six Goal 0011 runtime classes are dead code. | FACT-C |
| MM-2 | `oracle/0011/AC-STATUS.md:20-27` | AC2, 3, 4, 5, 7 are marked PASS against artefacts that lack the behaviour (no alignment code exists in `jvm/`). | FACT-R |
| TI-1 | `oracle/0008..0011/` | Four goals added nothing that passes through the compiler. | FACT-C |
| TI-2 | `oracle/0008/AC-STATUS.md` AC4 | The criterion requires "no replay relative to the pinned native oracle". The evidence states there is no `noDuplicate#` lowering and no native differential, and marks the AC met. | READ-R |
| TI-3 | `SchedCheck`, `AsyncCheck`, `StmCheck`, `MemCheck` | Case thresholds are met by loop counters over identical checks. | READ-R |
| CC-14 | process | Goal 0010 was signed ten minutes after an uncommitted review said DO NOT SIGN. | FACT-C |

### 3.2 High

| ID | Location | Defect | Evidence |
|---|---|---|---|
| RC-3 | `Thunk.java:120-133` | No owner on `BLACKHOLE`; self-reference hangs instead of `<<loop>>`. Goal 0006 AC4 is unmet. | FACT-C / FACT-R |
| RC-4 | `LitmusCheck.java` | L1, L2, L4, L5 are single-threaded. Replacing `setRelease`/`getAcquire` with plain access leaves all 12 checks green. The memory-order authority of ADR 0013 §5 cannot falsify its own table. | FACT-R |
| RC-5 | `Fiber.java:460-491` | `stackSummary` recurses per segment. At the advertised depth it overflows the Java stack under `-Xss256k`, or prints a 15 MB diagnostic. | FACT-R |
| RC-6 | `ApStack.java:45-65`, `AsyncUnwind.java:37-45` | An async-interrupted thunk is never re-published with its value. The second force faults "ApStack entered twice". | FACT-R |
| CC-4 | `Scheduler.java:183-188` | `ackThrowers` has an empty body. | FACT-C |
| CC-6 | `Scheduler.java:190-192` | `throwTo` to a finished fiber re-queues it and throws `ArrayIndexOutOfBoundsException`. | FACT-R |
| CC-7 | `Scheduler.java:107-124`, `Stm.java:56-58` | A fiber parked on `retry` is still dispatched. | FACT-R |
| CC-9 / RC-8 | `CatchFrame.java:35-46` | The handler runs at the saved mask. GHC runs handlers masked. | FACT-R |
| CC-10 | `NioWait.java:114-166` | Two waiters and two signals give one wake. | FACT-R |
| CC-12 | `MVar.java:45-46`, `Fiber` | `MVar.put` publishes `FULL` before it writes `value`; `Fiber` has no volatile field; the queues are plain `ArrayDeque`. 2,979 of 200,000 cross-thread takes returned `null`. | FACT-R; write order FACT-C |
| CG-2 | `Codegen.java:304-313, 362-398` | No method-size, constant-pool, or block-count bound, and no sharding. About 2–3k blocks is the ceiling. One large module aborts the whole compile with an ownerless failure. This sits on the road to `base`. | FACT-R (mechanism) |
| MM-3 | `StableTable.java:80` | `mkName` keys a `ConcurrentHashMap` by `.equals`. Equal but distinct referents collapse. | FACT-R |
| MM-4 | `ByteArray.java:113-124` | `migrateFromPin` and `unpin` skip the `mutate()` check. A frozen array's bytes change. | FACT-R |
| MM-5 | `ByteArray.java:103-111` | `pin()` copies instead of aliasing. No `Addr` can be derived, so `byteArrayContents#` cannot be built on this type. | FACT-R |
| MM-6 | `NativeSegment.java:12-17` | `Arena.ofConfined()` throws `WrongThreadException` from any other thread, including the bound-thread carrier. | FACT-R |
| MM-7 | `ByteArray.java:60-77` | No byte order is pinned anywhere. Tests round-trip through the same order, so they pass on a broken implementation. | FACT-R |
| TI-4..7 | oracle 0006/0007, `tests/provenance` | Corpus counts are clones; 0007 has no exception; Goal 0009 is one commit; 118 provenance modules ungated with 46 failing. | READ-R |
| IN-1 | `Makefile:277-278` | `make clean` runs `rm -rf .cache`. The Nix GC roots of the multi-hour oracle GHC builds live under `.cache`. | FACT-C |
| IN-2 | `scripts/run_spike_gates.py:76,85` | `make ready` runs six spike builds with no timeout, no process group, and the full unsanitised environment. | READ-R |
| IN-3 | `scripts/procgroup.py:23-30` | After the kill, an unbounded `proc.communicate()`. A `setsid` grandchild that holds the pipe hangs the compile driver and every corpus runner. | FACT-C |
| IN-4 | `scripts/supervise_nix_realization.py:302-306` | The kill reaches only the client process group; daemon-side builders survive. | READ-R |

### 3.3 Medium and low, by theme

- **Untyped crashes on malformed input** (open since 2026-09-15): CG-3, CG-4, CG-5, PR-3, PR-4, RC-9, RC-10, FE-2, FE-5. The standalone compiler never runs the validator, so reader gaps become exit 1 with a stack trace, outside the documented exit contract.
- **GHC divergences not declared:** PR-1 `double2Int#` saturates where GHC truncates to `INT64_MIN`. PR-2 `quot`/`rem` by zero throws a Java `ArithmeticException` that unwinds the Java stack past every `CatchFrame` (an INV-STACK concern once `catch#` exists). RC-7 a synchronous exception reverts the thunk to unevaluated, so the body runs again; GHC installs a raise closure.
- **STM:** CC-15 `identityHashCode` lock order is not total; CC-16 torn `(version, value)` snapshot; CC-17 `orElse` is not composable; CC-18 exceptions escape `atomically` as Java throwables. The "independent" STM model was edited by the implementation commit (INV-TEST-001).
- **Infrastructure:** IN-7 lease file has no atomic write, and one lease is 15 days stale. IN-8 a denylist hit runs `git checkout -- .` and `git clean -fd`, which destroys the evidence. IN-9 `resources.py` cannot fail; `.cache` is 179 GB. IN-11 the `jvm` target starts with `rm -rf .build/jvm` and eight gates call it, so `make -j` is unsafe; `javac` comes from `PATH`, outside Nix. IN-12 the dev shell lacks `coreutils` but `make frontend` needs `timeout`. IN-13 `build_env()` inherits the whole environment on `ImportError`. IN-15 the sandbox sets only `RLIMIT_CPU`. FE-9 the frontend builds with `-Wall` and no `-Werror`.
- **Frontend:** FE-1 `--jstg-no-hook` is ignored when `--jstg-out` is given, so a transparency control run can pass vacuously. FE-3 `requires` is parsed but has no caller. FE-13 the whole document is built as Haskell `String`; this will not scale to `base`.

---

## 4. Plan-level bugs (READ-R, from the pinned GHC source)

1. **`foreign import prim` is a non-goal and also a requirement.** `GHC/Internal/Prim/Panic.hs` declares `stg_paniczh` and `stg_absentErrorzh`; `-O1` worker/wrapper emits `absentError`. Goal 0013 AC5 and AC7 cannot both hold as written. There are 29 such sites.
2. **Goal 0013 before Goal 0015 is a latent cycle.** `ghc-internal` has 736 foreign imports over 553 symbols; 54 are private RTS symbols. The order works only if the device layer is replaced with JVM code (NIO, `java.nio.charset`, an errno shim). No ADR records that decision.
3. **No goal owns separate compilation and interface files.** It is one bullet in Goal 0016.
4. **The second-GHC adapter drill is last (Goal 0019)**, after the evidence it could invalidate.
5. **Integer/bignum has no owner.** `grep -rniE 'bignum|BigInteger|gmp' goals/ docs/` finds nothing. Recommendation: `bignum-native`. It needs only `ByteArray#` and `Word#` primops and has no GMP licence question. A `BigInteger` backend is a Goal 0018 optimisation. Note: those primops are **not** delivered yet (MM-1).
6. **Class and method size limits have no owner** (Brief C; CG-2).
7. Also without an owner: text encoding and iconv, Windows against POSIX profile, floating-point printing, `reallyUnsafePtrEquality#`, Java `OutOfMemoryError` to `HeapOverflow`, startup and metaspace, `HasCallStack`/IPE.

Primop inventory: 585 declarations in the pinned `primops.txt.pp`; 240 implemented; 345 remain. (A grep finds 72 literal names in `Primops.java`; the `sized()` generator produces the rest. FACT-C.)

---

## 5. Modules, and why not git submodules yet

### 5.1 Recommendation

Keep one repository. Create modules inside it. Each module gets its own `make check-<module>` gate, its own `MANIFEST.json`, its own 50-commit review clock, and one row in a normative ownership table that the lease checker reads.

Real git submodules fail this project in four ways (INFERENCE from READ-R facts):

- The typical commit here is cross-cutting. `518e5280` touches compiler, RTS, tests, and oracle. With submodules that becomes four commits and a pin bump, and no single commit builds. That breaks `AGENTS.md` rules 2 and 4.
- `tests/goal0005/test_order.py` recomputes from git history that expected outputs were frozen before the lowering commits. That is the strongest INV-TEST-001 mechanism in the tree, and it needs one history.
- Bisect and blame stop at every boundary, and adversarial diff review is this project's main defect finder.
- Flake inputs and submodules need a push. Rule 13 forbids pushes.

Two exceptions are worth taking:

- **`bootlibs` as a flake input pinned by revision and hash**, with the patch set in-tree under `patches/bootlibs/`. It is a real third-party tree with its own upstream and rebase burden.
- **`oracle/` evidence moved to a content-addressed store referenced by digest.** It is 88% of the manifest. Goal 0020 already built the needed machinery.

### 5.2 Module map

| Module | Paths today | Must be frozen first |
|---|---|---|
| `jstg-spec` | `docs/spec/`, `schemas/`, `jstg2/` | JSTG V3 contract (section 6, F2) |
| `frontend` | `frontend/`, `patches/ghc/` | GHC pin, hook splice point |
| `compiler` | `jvm/compiler/` | Dispatcher ABI; primop `Spec` with reps; size-limit refusal |
| `rts-abi` | `Abi`, `Info`, `Code` | ABI constants, `Loader.RTS_ALLOWLIST` |
| `rts-stack` | `Fiber` registers and segmented stack, `UnderflowFrame`, `StackCapture` | `Stack` SPI |
| `rts-core` | `Dispatcher`, `Thunk`, `Pap`, `Apply`, `Con`, `ApStack` | `ResumePoint` SPI (fixes RC-2) |
| `rts-exn` | `HsException`, frames, `AsyncUnwind` | — |
| `rts-link` | `Json`, `Loader`, `Linker`, `CafRegistry`, `Main` | — |
| `rts-conc` | `Scheduler`, `MVar`, `Stm*`, `TVar`, timers, NIO, sparks | `Waker.ready(Fiber)` (fixes RC-1); `Blocker.cancel(Fiber)` (fixes CC-2 and removes the `instanceof` chain in `Fiber.java:346-364`) |
| `rts-mem` | `ByteArray`, `HsArray`, `MutVar`, `NativeSegment`, `Addr`, `StableTable` | byte order, index model, alignment policy |
| `rts-reach` | new; seed from `spikes/reachability` | trace-descriptor schema |
| `rts-ffi` | new | FFI ABI table |
| `primops` | new; one table generated from `primops.txt.pp` | the table schema |
| `bootlibs` | new | bootlib strategy ADR |
| `conformance` | replaces `tests/goalNNNN/`, `scripts/goalNNNN_expected.py` | runner and result schema |
| `bench` | new | methodology manifest |
| `infra`, `governance` | `scripts/`, `nix/`, `goals/`, `docs/adr/`, `state/` | coordinator-owned |

What blocks the RTS split today (READ-R): about 22 public mutable `Fiber` fields owned by four subsystems; package-private methods used across 20 files; litmus plants shipped inside production `Thunk`; tests that declare `package ghcjvm.rts` and reflect on `Fiber.rsp`.

`Codegen.java` (2,434 lines) splits into `CodegenTypes`, `Names`, `ClassEmit` (with sharding), `Manifest`, `FreeVars`, `Frames`, `Calls`, `Closures`, `Cases`, `Values` behind one package-private context. `Values` and `Frames` are the ABI core and need one owner. `Closures`, `Cases`, and `Calls` are then three disjoint packages.

---

## 6. How to continue

### 6.0 Stop and tell the truth first (serial; coordinator and operator)

These steps are not parallel work. They decide whether the later waves build on rock.

1. **Do not sign Goal 0011.** Re-grade `oracle/0011/AC-STATUS.md`.
2. **Commit the untracked DO-NOT-SIGN review** and the other untracked evidence directories. A completion record must not cite, or omit, evidence that is not in git.
3. **Decide how to repair Goals 0006 (AC4), 0007 (exception half), 0008, 0009, 0010.** Two options. (a) Reopen each goal. (b) Open one remediation goal, in the style of Goal 0021, named "make the runtime reachable and differential". Recommendation: (b). The repair is one connected piece of work, and a goal revision with retained history satisfies the goal discipline. Mark the five goals "complete (harness level); differential evidence owed to Goal 00NN" so the state file stops overstating.
4. **Adopt three evidence rules** in `docs/testing/ORACLE-POLICY.md`:
   - An acceptance criterion about Haskell semantics is met only by compiled Haskell compared with native GHC, unless the criterion says otherwise.
   - Case thresholds count distinct structural shapes (a census), not files or `ok` lines.
   - A completion commit must reference every review of that goal, and the gate checks that no review with an open CRITICAL/HIGH exists.
5. **Fix the three safety defects now:** IN-1 (`make clean` and the GC roots; move the roots to `.gcroots/` first), IN-3 (`procgroup.py` drain), IN-2 (spike-gate timeouts). Fix CG-1 with its failing-first test.
6. **Operator decisions that are overdue:** Brief A (retire `backend/`; port `backend/tests/plant/` first; remove the FE-14 coupling; saves about 5 minutes per gate), Brief B (`target_defined` profile section; 11 rows measured, including PR-1), Brief C (size-limit ownership; CG-2).
7. **Bootlib strategy ADR** (operator-owned, not delegable): `bignum-native`; JVM device layer with a named downcall exception list; partition of `foreign import prim` into RTS-intrinsic, target-defined, profile-excluded, refused; POSIX/Windows presentation. Then revise Goal 0013's criteria before activation.
8. **Governance changes** (each needs operator approval and an ADR): writers 2 → 6 and reviewers 1 → 2 or 3; replace "never parallelise dependent goals" with "never parallelise across an unfrozen interface"; `active_goal` string → `active_goals` array plus a work-package graph; two-tier gate (module gate per commit, global gate at activation, freeze, and completion); per-module review clocks with a tree-wide review every 200 commits; per-module manifests; one lease file per run. **Keep rule 6** (single integration governor). Scale it with reviewers.

### 6.1 Wave 0 — enabling freezes (coordinator-owned; pairs can run in parallel)

| WP | Module | Done when | Closes |
|---|---|---|---|
| F6 build layout | `infra` | `BUILD_ROOT`; per-module `*-build`/`*-test` targets that write disjoint roots with atomic `mv`; Java modules built by a Nix derivation with a pinned JDK; `check` composed of `gate-*` units; `ready` depends on `check-report`; per-module manifests with a root index | IN-11, G4, G6 |
| F1 primop table | `primops` | 585 rows generated from the pinned `primops.txt.pp` (name, operand reps, result reps, `CanFail`, target-defined marker). It generates refusing compiler stubs, refusing RTS stubs, failing test skeletons, and doc rows. Regeneration is byte-identical. | single source of truth for `Admission`, `Primops`, tests |
| **F-ABI primop calling ABI** | `compiler`, `rts-abi` | `Spec` carries operand and result representations, reference lanes, and the `State#` token. `BLOCK` has a `ResumePoint`. One owner. | **The keystone.** Makes every RTS feature reachable from Haskell. Closes RC-2, PR-3, PR-7. |
| F-SPI | `rts-core`, `rts-conc` | `Waker`, `Blocker.cancel`, `ResumePoint`, `Stack` interfaces; `Fiber` becomes coordinator-owned | RC-1, CC-2 class |
| F2 JSTG V3 contract | `jstg-spec` | One document, written once, before Goal 0012: structured vec reps; `externals.arg_reps`; `externals.foreign`; `constructors.hash`; `interface.units`; tick payloads; the closed set of future `requires` names. All are transcriptions of types in the pinned GHC source. Land FE-2, FE-3, FE-5 first so the reader refuses what it does not read. | five serial schema rounds → one |
| F3 size limits | `compiler` | Method, constant-pool, and switch limits pre-checked; failure attributed to the owning binding; class sharding | CG-2, Brief C |
| F4 trace descriptors | `rts-core` | Every Java reference field in `jvm/rts/src` is classified into an edge class; an unclassified field fails the build | Goal 0012 prerequisite |
| F7 conformance harness | `conformance` | `conformance/<feature>/<Case>/TEST.toml`; one `run.py --features … --shard k/n --jobs J`; `observes = […]` with refusal of a case whose declared observation cannot appear in its output; `--census` of shapes; existing 0005–0007 corpora run through it | TI-3, TI-4, TI-8 |
| F5 bootlib ADR | `governance` | See 6.0 step 7 | plan bugs 1, 2, 5 |

### 6.2 Wave 1 — about ten independent packages

Frozen inputs in brackets. Each package owns disjoint files and has its own gate.

| WP | Module | Work |
|---|---|---|
| 1.1 | `primops` | Overflow and wide arithmetic (`addIntC#`, `timesWord2#`, `quotRemWord2#`; 9) [F1] |
| 1.2 | `primops` | Bit manipulation (`popCnt`, `clz`, `ctz`, `byteSwap`, `bitReverse`, `pdep`, `pext`; 35) [F1] |
| 1.3 | `primops` | Sized `quotRem` (6) and, after a libm-fidelity ADR, floating point (~50) [F1] |
| 1.4 | `rts-mem` A | `ByteArray`: MM-4, 5, 7, 8, 12; all widths; copy, compare, resize [byte-order and alignment policy] |
| 1.5 | `rts-mem` B | `HsArray`, `MutVar`, new `SmallArray`, `Atomics`: MM-10, MM-11 |
| 1.6 | `rts-mem` C | `NativeSegment`, `Addr`, `StableTable`: MM-3, 6, 9; `Addr#` arithmetic; a root registry for Goal 0012 |
| 1.7 | `rts-conc` S1 | Scheduler lifecycle: `ready`/`block` as the only queue mutators; a decided threading rule (the ADR that ADR 0013 §1 already demands); CC-3, 4, 6, 7 [F-SPI] |
| 1.8 | `rts-link` | RC-9, RC-10, RC-16; in-process malformed-manifest tests; `Main` exit contract |
| 1.9 | `compiler` | `Codegen` split; `Closures` (CG-1 class, CG-12), `Cases` (CG-6, CG-9) |
| 1.10 | `rts-reach` | HRP and reference model against the 32-graph spike corpus under all enumeration orders [F4] |
| 1.11 | `conformance` | GHC testsuite importer (`primops/should_run`, `codeGen/should_run`); headline metric: admitted fraction [F7] |
| 1.12 | `bench` | Measurement-only baseline: startup, metaspace, per-phase timers. No optimisation. |
| 1.13 | oracle capture | Native GHC outputs for concurrency and exception programs. This can start today; it needs no ABI. |

Then, behind 1.7: **S2 MVar** (CC-1, CC-12), **S3 STM** (CC-15..18; make the model protected), **S4 wait structures and IO** (CC-10, CC-11), **S5 async and mask** (CC-9, RC-6; serialise with S2, both touch `Fiber`). Behind F-ABI and 1.4–1.6: **compiler wiring of memory primops** and the Goal 0011 differential corpus. Behind 1.7 and F-ABI: the exception and concurrency primop families (24 + 19 + 8) and their differential corpora. These close the debt of Goals 0007–0010.

### 6.3 Waves 2–6 (summary; detail in report 09)

- **Wave 2:** `Weak#`, finalizers, deadlock detection; FFM downcalls then upcalls; `ghc-prim` and core `GHC.Internal.*`; the interface-file and separate-compilation ADR; differential runner and claim matrix.
- **Wave 3:** `bignum-native`, `GHC.Internal.Float`, numeric show/read; the device layer (FD I/O on NIO, encodings on `java.nio.charset`, errno shim, `GHC.Event` on `NioWait`), which is the longest single package; Cabal flavour and package DB; TH protocol skeleton; **the next-GHC adapter drill, pulled forward from Goal 0019**.
- **Wave 4:** `base` closure and ≥ 200 programs (critical path); TH corpus and GHCi; CAPI, foreign export; package overlays; diagnostics and `HasCallStack`.
- **Wave 5:** 50-package matrix; the frozen conformance campaign in parallel shards; release packaging.
- **Wave 6:** two disjoint optimisation writers against the frozen baseline, under the instrument-measure-hypothesise-fix-measure-validate loop; release documents and final review.

**Critical path: nine work packages.** Four of them are `bootlibs`. The present plan serialises about 40 packages at two writers. The wave plan runs them 4–6 wide (INFERENCE).

### 6.4 The constraint that matters

More writers without more reviewers reproduces Goals 0008–0011 at larger scale. For every wave:

- one fresh read-only adversarial reviewer per two writers;
- every Java harness paired with an independent reference model (generalise `tests/goal0010/stm_model.py`, and protect it);
- every concurrency litmus must start real threads and must fail when the ordering primitive is weakened (RC-4 shows the present ones do not);
- no completion commit while any review of that goal holds an open CRITICAL or HIGH.

---

## 7. Remaining uncertainty

- The coordinator confirmed twelve top findings by reading code or running commands (marked FACT-C). All other execution results are the reviewers' and were not re-run. The reproducers are in `review-2026-09-21/repro/` and in the detailed reports.
- CG-1 was not re-executed by the coordinator. The code shape matches the reviewer's `javap` evidence.
- Timing figures (54.9 min gate, 298.6 s backend tests) come from the reviewers' reading of retained gate logs.
- Work-package counts and the wave widths are estimates, not measurements.
- The reviewers did not run `make check` or `make ready`. This review says nothing about the present gate state.
- This report and the `review-2026-09-21/` directory are untracked. They are not in `MANIFEST.json`.
