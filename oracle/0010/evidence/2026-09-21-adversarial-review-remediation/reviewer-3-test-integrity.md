# Reviewer 3 — Test design, self-confirmation risk, oracle integrity

Domain: StmCheck.java, StmTraceDump.java, tests/goal0010/stm_model.py, tests/goal0010/test_stm.py, tests/foundation/test_normative_documents_frozen.py. Commits `90c80b1b`, `c4c74eac`, `061265f0` (range `866932da..7f2b46c4`; `7f2b46c4` hash refresh only). Read-only.

## Verdicts on the three prior test-integrity findings

### 2.1 H10 — "reference model never compared against RTS": PARTIALLY-FIXED

Fixed [FACT]: `StmTraceDump.java` (new, `061265f0`) emits normalized RTS traces for two scripts; `test_stm.py:53-94` runs the Java dump, runs the Python `StmModel` on the same scripts, and compares full ordered event strings with `assertEqual`. Wired into `make check` via `goal0010-tests` (`Makefile:210-212`); retained evidence (`stm-trace-dump.out`, `test-stm.out` EXIT:0) matches. A real differential check, order-sensitive, no visible weakening of the comparison itself.

Not fixed [FACT]:
- The frozen settling condition (GOAL-0010-FREEZE.md §3, line 44): "AC1: reference model and RTS agree on commit/**abort**/**retry**/orElse traces for the pinned seed scripts." The implemented agreement covers exactly two scripts: `xor-seed` (commit) and `orelse-right` (orElse). The retained dump contains only `stm-new,stm-read,stm-write,stm-commit,stm-orelse` events — no abort, retry, wake, or cancel-watch is ever compared. `test_stm.py:96` admits it: "Extra model-only boundary scripts still exercised (cancel / park)".
- Independence compromised by construction [FACT]: the `061265f0` model diff rewrote `_commit` with the docstring "Match RTS: apply writes, then stm-commit, then deferred stm-wake." — when the remediation changed the RTS's wake ordering, the model was edited in the same commit to reproduce the new RTS shape. The model has mirrored the RTS through two successive shapes. Same-author-same-shape risk from prior H10 realized again, one level deeper.
- Asymmetric normalization [FACT]: `StmTraceDump.joinStm` (lines 48-54) drops `stm-resume-armed`/`stm-resume` "for model comparison; model has no resume". Structurally blind to resume defects.
- Can the check pass while the RTS is wrong? [INFERENCE] Yes — for every behavior the two scripts do not exercise: abort paths, retry-park watch registration (the prior H10 divergence of one `stm-retry` per park vs per watched TVar still unreconciled by any test), wake-on-write with watchers, cancel, multi-TVar atomicity.

### 2.2 Prior finding (b) — AC1 settling condition unimplemented: PARTIALLY-FIXED

A check now exists, implementing a strict subset (commit + orElse) of the frozen condition (commit/abort/retry/orElse); yet `AC-STATUS.md:17` marks **AC1 PASS** citing exactly this evidence. Also [FACT]: at intermediate tip `90c80b1b`, `test_stm.py` was *renamed* to `test_reference_model_agrees_with_rts_seed_scripts` while its body was still model-only — a test whose name claimed RTS agreement it did not perform, and that tip's gate (`remediation-gate`, GATE_DONE exit=0) ran it green. Substance arrived one commit later.

### 2.3 Prior finding (c) — self-confirming tests: PARTIALLY-FIXED

Fixed [FACT + INFERENCE]: the dispatch is in the production method — `Fiber.clearBlockForAsync` at HEAD handles Thunk, TVar (`Stm.cancel`), NioWait.Registration, TimerService.Handle. `remediationAsyncCancelPath` (StmCheck.java:73-92) calls that method, not the manual API — the prior self-confirmation mechanism is gone for STM. Failing-first holds for the STM branch: parent `clearBlockForAsync` handled only Thunk, so `c1-async-clear` and `c1-no-stale-wake` both fail on the parent.

Not fixed [FACT]: only the TVar branch is tested. The NioWait branch (Fiber.java:352-355) is literally an empty if-body ("best-effort settle only") and the TimerService branch (356-357) has zero test coverage. No test drives end-to-end delivery (Dispatcher/AsyncHarness/throwTo → blocked target); `throwTo` appears only in the Goal 0008/0009 corpora, which predate these wait kinds.

## New findings

### N1 [H] — The C2 and C3 "failing-first" regressions pass on the parent code

**C3** [FACT code / INFERENCE counterfactual]: `remediationPublishOrder` (StmCheck.java:57-70) is single-threaded; a torn read is observable only by a concurrent reader between the two publishes. Parent `TVar.commitWrite` (`866932da`: VERSION CAS then VALUE setRelease) passes all three checks. Additionally `c3-not-torn` (line 69) is tautological — implied by `c3-payload-before-version` passing. The repo already contains the correct pattern (`Thunk.plantPublishStateBeforePayload`); no analogous concurrent litmus was written for TVar.

**C2** [FACT code / INFERENCE counterfactual]: `remediationMultiTVarAtomic` (StmCheck.java:119-146) produces its abort via the *pre-commit read-set validation loop*, which already existed at the parent. The conflicting write to `a` lands before `txn.finish`, so on the parent code validation aborts with zero writes applied and `a=9, b=1` — all three c2 checks pass. The actual C2 defect (a version change between validation and `commitWrite`) is unreachable in this single-threaded script. `StmCheck` contains no concurrency at all (only `Thread.sleep` at line 397).

Consequence [INFERENCE]: a reintroduced version-before-payload publish or non-atomic multi-TVar commit is invisible to this corpus; the only regression protection for C2/C3 is code review. Violates AGENTS.md rule 4 and the goal's own matrix ("failing-first regression where practical" — practical here via a concurrent litmus or interleaving hook).

### N2 [H] — `timer-cancel-ready` cannot detect regression of the M4 fix it was added to protect

[FACT] StmCheck.java:367: `check("timer-cancel-ready", s.caps.get(0).runq.contains(g) || g.blockedOn == null, "")`. [INFERENCE] Delete `TimerService.cancel`'s `ready()` call: the fiber becomes unblocked but never rescheduled (precisely the M4 defect), and the disjunction still passes on its `blockedOn == null` arm. The correct assertion is conjunction. Prior M7 class recreated in a check added during remediation.

### N3 [H] — AC1 and AC9 signed beyond what the tests establish

[FACT] AC-STATUS marks AC1 PASS on the subset check and AC9 "PASS (pending signing ready)" with "C1–C4, H1–H11 closed or freeze-bounded." [FACT] Only C1 and H7 received plausibly failing-first tests; H1, H4, H8, H11 received no test at all — no `h1-*`, `h4-*`, `h8-*`, `h11-*` cases exist at HEAD; no test drives `throwTo` at an STM/NIO/timer-blocked fiber; the SparkPool sync fix is exercised only single-threaded; the wake-before-block recheck (H11) is untested. [INFERENCE] "Closed" without a regression overstates; per rule 4 these required failing-first regressions, and H4 was practical in this deterministic harness. (`h7-resumed` is the one solid addition: parent had no `stmResumeBody`/resume events and would leave the TVar at 1, so the check fails on parent behavior.)

### N4 [M] — AC8's BOUND_PARK check is a compile-time tautology

[FACT] StmCheck.java:499: `check("edge-bound-park-kind-exists", WaitEdge.Kind.BOUND_PARK != null, "")`. The underlying claim is real in code (`BoundThread.java:46-52` constructs a BOUND_PARK WaitEdge) but stores it nowhere retrievable, so no exposure assertion is possible. AC-STATUS line 24 cites "BOUND_PARK construction in BoundThread" as AC8 evidence — an untested construction.

### N5 [M] — Frozen-documents test edited inside the remediation commit; the re-pinned map redefines undelivered promises as delivered

[FACT] The exact diff to `tests/foundation/test_normative_documents_frozen.py` in `061265f0`:

```diff
@@ -265,7 +265,10 @@ NORMATIVE_DOCS = {
     # 2026-09-20: Goal 0010 freeze and interface map, before activation.
     # Goal file status ready; criteria as written.
     "docs/testing/GOAL-0010-FREEZE.md": "905c3b20057c5f04",
-    "docs/architecture/GOAL-0010-INTERFACE-MAP.md": "008666b55b6122d9",
+    # 2026-09-21: M1 delivered-vs-deferred + NioDevice alias + pruned waitEdges
+    # note (adversarial M1/M3 closure). Acceptance criteria unchanged.
+    # Was 008666b55b6122d9.
+    "docs/architecture/GOAL-0010-INTERFACE-MAP.md": "780596da61eb637f",
```

It does not add Goal-0010 documents (already pinned), does not weaken the mechanism, adds no exemption — it re-pins the interface-map hash after editing that document in the same commit. The mechanism is the test's sanctioned "conscious line" (comment with old hash); freeze hash and goal AC text untouched in range. INV-TEST-003 exposure is in the document content [FACT]: the map diff renames "`NioWait` / `NioDevice`" to "`NioWait` (`NioDevice` alias)", relabels "native thread-ID helper" to "JVM carrier tid helper", and adds a self-certified "2a. Delivered vs deferred" table whose last row re-scopes "Production callers outside harness" to "**Bounded** — exercised by StmCheck/corpus; compiler emission … Goals 0013+". Two of five rows are relabels of undelivered promises rather than deliveries, made in the remediation commit that the corresponding adversarial finding (M1) pertains to. Graded M because no acceptance criterion, expected result, or threshold moved and the prior finding was itself Medium — but the direction (normative doc edited to match code, after observing the failure, gate kept green in the same commit) is the motion INV-TEST-003 exists to police.

### N6 [M] — Freeze AC7 retuned after the failing review; goal AC text still demands native OS-thread identity

[FACT] `866932da` (one second before `90c80b1b`) rewrote the freeze's bound-thread pin and §3 AC7 from "stable native tid" to "stable JVM carrier thread id (Thread.threadId()) … OS gettid deferred to an FFM route", labeled "this freeze (H6 revision 2026-09-21)", and re-pinned the freeze hash in the same commit. The freeze's pins table still ends "Do not retune these after a failing run." [FACT] `goals/0010-…md` line 96 still reads "Bound Haskell actions observe stable native OS-thread identity" (AC section byte-identical, protected). Authoritative goal text and operational freeze criterion now diverge; AC-STATUS signs AC7 PASS against the weaker freeze text. Mitigation: the prior review's disposition explicitly permitted "relabel honestly with an explicit goal/freeze revision", and the revision is dated and commented. Residue: the goal-level criterion is satisfied by neither implementation nor revision.

### N7 [M] — NIO ingress test performs manual run-queue surgery that hides a production double-state

[FACT] StmCheck.java:443-444: "Parked waiters stay off the run queue for this ingress probe" followed by `si.caps.get(0).runq.remove(fi);`. `Scheduler.newFiber` enqueues the fiber and `waitReadable` does not dequeue it, so a BLOCKED fiber sits on the run queue; the test removes it by hand rather than failing on the inconsistency. [INFERENCE] The corpus accommodates the M10-class double-state instead of asserting its absence.

### N8 [L] — Residual tautologies, fabricated accounting, swallowed IOException

[FACT] `stm-runq-stable` (StmCheck.java:252) still asserts monotone `>=` growth with a detail string referencing a "runqΔ" it never computes; `spark-at-most-once` still only asserts an empty deque returns null; `sparkAccount` (line 342) still fabricates fizzles from `rnd.nextBoolean()`; `Scheduler.pollIngress` (Scheduler.java:86-90) swallows `IOException` as "no events" — [INFERENCE] a genuinely broken selector degrades silently to a pass.

### N9 [L] — `stm-cases` is an executed-assertion census, not a coverage measure (now at least an honest one)

[FACT] Verified name-by-name: the 199 in `…h10-m1-m3-m6/stmcheck.out` is exactly the number of `check()` executions at HEAD (51 static call sites × loop multiplicities); 195 at `c4c74eac` = 199 minus the 4 checks `061265f0` added. Evidence matches the committed source exactly — the prior C4 is genuinely corrected — but the number measures corpus executions, not behavioral coverage.

## What held up (positive)

Evidence-to-code consistency: retained outputs reconcile line-for-line with HEAD source; `test-stm.out` shows both Python tests passing; `goal0010-tests` wired into `make check`; the `90c80b1b` +33 lines added the Java-executing harness (previously no Python test ran any Java). The trace agreement uses order-sensitive exact-string equality; no order-insensitive weakening; no broad catch-that-passes in StmCheck. The frozen-documents test mechanism was not weakened; goal AC text byte-identical in range.

## Could not verify

Nothing executed (read-only mandate); failing-first verdicts are static reconstructions from quoted parent source; the decisive transplant experiment (new c2/c3 tests onto parent tree) not runnable. Pin digests not recomputed (relied on git diffs plus gate claim). The 3861-line make-ready.log not audited line-by-line (integrity lane). Dynamic behavior of `bound()`'s threadId() stability and real-timer tolerance unobserved.

## Bottom line

The remediation fixed the *mechanisms* of self-confirmation (production-path cancel dispatch, a real model-vs-RTS differential, retained runs), but the protection is materially hollower than claimed: the two critical-defect regressions that name C2/C3 cannot fail on those defects, the frozen AC1 settling condition is only half-implemented yet signed PASS, four HIGH fixes carry no tests, and one normative document plus one frozen AC pin were retuned during remediation to make undelivered promises read as delivered.
