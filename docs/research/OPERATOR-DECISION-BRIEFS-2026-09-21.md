<!-- SPDX-License-Identifier: Apache-2.0 -->
# Operator decision briefs — 2026-09-21

**Start here.** Master is at `review-1421`: the infra repairs (IN-1, IN-2, IN-3, CG-1, procgroup truncation, gate guards) are integrated, and `make check-report` / `make ready` were green on that tip. Feature work is stopped. Decide D1, D2, and D3 before any further RTS concurrency repair or Goal 0012; decide D7 before Goal 0013 planning. Frozen branches: `agent/grok/0010-repair2`, `agent/grok/0010-repair3`. Wait/wake design revision 3: `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r3.md` and `goals/DRAFT-wait-wake-ownership-r3.md` (not registered).

## D1. Goal 0010 and Goal 0011 status

**Question.** Do Goal 0010's completion and Goal 0011's active status still stand after a DO-NOT-SIGN review and three repair rounds that did not converge?

**Options.**

1. Void the `9060cffe` signing. Return Goal 0010 to active under the unregistered wait/wake remediation draft. Re-grade Goal 0011 `AC-STATUS` (findings MM-1..MM-7) before more 0011 work.
2. Keep Goal 0010 complete and record the open CRITICAL defects as debt. For Goal 0011: hold, re-grade, or park it behind the remediation.

**Consequences.**

1. The state file stops saying nine of nine criteria are met. Repair3 stays frozen; the remediation, once activated, is the only place those semantics may be fixed. Goal 0011 does not build on a signed 0010 that the review rejected.
2. Downstream goals keep a "complete" predecessor whose own review says the gate must stay open. Debt can be forgotten. Parking 0011 without re-grading leaves MM-1 (no memory primop emitted) marked passed.

**Evidence.**

- FACT. `9060cffe` (2026-09-21 11:49:26 +0900) "Complete Goal 0010 after adversarial remediation re-sign." `goals/0010-stm-sparks-timers-nio-bound-threads.md` status is `complete` and says the prior signing `e9c52b3f` is void.
- FACT. `docs/research/CODEBASE-REVIEW-2026-09-21.md` §1: the DO-NOT-SIGN review was written at 11:39 the same day; no RTS source changed after 10:33. Ledger row CC-14 in `oracle/0000/evidence/2026-09-21-periodic-review-1334/LEDGER.md` records the same pair.
- FACT. `goals/0011-primitive-memory-arrays-atomics-addresses.md` status is `active`. MM-1..MM-7 are in `docs/research/review-2026-09-21/05-rts-memory-goal0011.md`.
- FACT. Repair3 `27fe23bf` is DO-NOT-INTEGRATE (`oracle/0010/evidence/2026-09-21-repair3-independent-review/REVIEW.md`, committed on `agent/grok/0010-wait-protocol-design` `0cc68b03`). Three rounds, one architectural cause.

**Recommendation.** Option 1 for 0010: void `9060cffe` and attach the reopen to the remediation goal, not to a repair4. For 0011: re-grade AC-STATUS now, and do not park it as if the primop gap were only a scheduling choice.

**Blocked until then.** Any claim that Goals 0008–0010 semantics hold under concurrency. Further Goal 0011 implementation that treats AC2–AC5 and AC7 as passed. Integration of repair3.

---

## D2. Activate the wait/wake remediation, and which protocol option

**Question.** The second design review of revision 2 has returned, and revision 3 records the rules it required. Do you activate the draft, and which of the two remaining shapes does it implement? This brief does not choose.

**Options.** Both of the following are a reviewer's input, labelled as such. Option 1 is withdrawn by its author. Option 3 is not a candidate.

1. Reviewer 1's input. Keep the ownership model. Implement under Option 2 first (one RTS lock). Record Option 4 as the target. One `postToOwner` funnel. Defer lock granularity to Goal 0018. That reviewer's own strongest objection: a global lock hides JMM problems.
2. Reviewer 2's input. Keep the ownership model. Use Option 4's fiber rules from day one (one owning capability per fiber; cross-capability effects by message). Use Option 2's single lock only as the first implementation of the object locks. That reviewer's own strongest objection: every failed round failed by adding mechanism, and an inbox adds five new surfaces that fix zero ledger defects.
3. Do not activate. Leave the draft unregistered.

**What each choice costs.**

1. The two rules that change the state machine — a fiber that is `BLOCKED` but already unlinked, and the obligation when `cancel` returns `lost` — are invisible under Option 2. A later move to Option 4 re-derives invariant 2 and re-audits every cancel path. Ledger row RC-4 says a global lock is not accepted as the publication proof, and Goal 0009 AC5 says the same thing in the goal's words ("without Java monitor behavior becoming an accidental public guarantee"). Option 2 alone cannot satisfy that row. Activating it requires a written decision about RC-4 before activation, not after a harness fails to fail. What you gain is that the JMM half of today's defects is deleted, and no inbox is built yet.
2. The inbox is specified in revision 3 (drain point, FIFO append, migration forward, `DONE` target, shutdown, scheduler-root classification) and still has to be built: message allocation, message lifetime, the drain point against INV-STACK-003, migration forwarding, and shutdown. Those five surfaces fix none of the ledger defects on master. What you gain is that the state machine the harness is written against is the one Option 4 actually has, and RC-4 stays a real proof obligation instead of a row that must be struck.
3. The stop stays in force. No RTS concurrency patch is authorized. Goals 0008–0010 stay unrepaired. Neither reviewer's objection is paid, and neither is discharged.

**Evidence.**

- FACT. Revision 1 review: `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review/REVIEW.md`, committed on `agent/grok/0010-wait-protocol-design` at `8db72950`. Verdict: not a basis for choosing Option 1 as specified. Revision 1 of the note and of the draft are unchanged on that branch.
- FACT. Second review: `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review-r2/REVIEW.md`, committed unchanged at `dd1d3865990f80108929d630f71feeb5023eb614`. Verdict: ready after minor revisions. The option choice is ready; activation was not, until those revisions landed.
- FACT. Revision 3 of the note is `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r3.md`. Revision 3 of the draft is `goals/DRAFT-wait-wake-ownership-r3.md`. Same commit. Revision 2 of each file is unchanged. Revision 3 chooses nothing. It records both recommendations above as input.
- FACT. The review's models (real threads, sources under that review directory): value conservation holds for the corrected link-under-the-lock and payload-before-release rules (8000 hand-offs, zero null, duplicate, lost, or stranded). `inv2` (BLOCKED but already unlinked) is zero on every Option 2 row and on every Option 4 row without a canceller, and non-zero on every Option 4 row with a canceller. `OPT2_PLAIN`, the same protocol with the ordering removed, matched Option 2 on those conservation counters. Cancelling after `lost` destroyed 48 values over 6000 puts; not cancelling destroyed 0.
- FACT. The draft is still not in `goals/INDEX.md` or `state/goal-state.json`.

**Recommendation.** No choice. Do not activate in this commit. Both positions are input from the reviewers. The operator picks one, or picks neither.

**Blocked until then.** Every edit under `jvm/rts` that parks or wakes a fiber. A repair4 branch. Registration of the draft goal. If the pick is reviewer 1's, also blocked until RC-4 is decided in writing. If the pick is reviewer 2's, the first harness commit is blocked until its author has re-read WE-5 and WE-11, which the draft's pre-execution gate already says.

---

## D3. Differential evidence for Goals 0006 AC4, 0007, 0008, 0009

**Question.** Do you reopen each of those goals, or open one remediation goal, and where does the primop calling-ABI extension live?

**Options.**

1. One remediation goal ("make the runtime reachable and differential"). The ABI extension is its first compiler slice.
2. Reopen Goals 0006, 0007, 0008, and 0009 separately, each growing its own primop subset.
3. Leave them complete and record the missing differential evidence as debt.

**Consequences.**

1. One history, one ABI, then differential tests. Matches the codebase review's step 6.0.3 option (b).
2. Four goals edit `Codegen.primop` and will conflict. Each can still ship a Java harness and call it evidence.
3. The state file keeps overstating what native GHC was compared against.

**Evidence.**

- FACT. On `master` `4230ecb0`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1367-1368` throws `primop … given a reference` when `v.ref()` is true. A `State#` token or a reference-lane primop cannot be emitted.
- FACT. `docs/research/CODEBASE-REVIEW-2026-09-21.md` §2.2 names Goals 0006 AC4 and 0007–0009 as harness-level completions for that reason. Goal files `0006`–`0009` are status `complete`.
- FACT. The existing options note for the ABI is `oracle/0000/evidence/2026-09-21-review-1334-repair-design/RC2-AND-PRIMOP-ABI.md` (on the infra branches; RC-2 is explicitly not a blind patch). The review's F-ABI row is `CODEBASE-REVIEW` §6.1.

**Recommendation.** Option 1. Put the calling-ABI extension in that one remediation goal, as a compiler slice that precedes new RTS semantics, not as a side edit inside each reopened goal. Do not start it before D2's protocol choice if the slice also introduces `ResumePoint`.

**Blocked until then.** Reopening 0006–0009 one by one. Any completion claim that a Java self-check is a native-GHC differential for those criteria.

---

## D4. Brief A — retire `backend/`

**Question.** Do you remove `backend/` from the gate, and in what order relative to `backend/tests/plant` and the FE-14 coupling?

**Options.**

1. Port `backend/tests/plant` into a live tree, delete the FE-14 requirement that `backend/` exist, then drop `backend-tests` from `check`.
2. Drop `backend-tests` from `check` now and leave the tree and FE-14 in place.
3. Keep `backend/` gated.

**Consequences.**

1. The frozen Goal 0004 suite stops running on every gate. FE-14 cannot fail closed on a missing directory you just deleted.
2. `corpus-phase-check` / `boundary.py` still requires a non-empty `backend/`. Removing the tests without the coupling leaves a directory that exists only to satisfy a scan.
3. Every `make check` keeps paying for 262 tests of a frozen artifact.

**Evidence.**

- FACT. `patches/ghc/identity/boundary.py` sets `DENY_REQUIRED = ("backend/",)` and fails closed if that root is missing or empty (FE-14, `docs/research/review-2026-09-21/06-frontend-jstg.md`).
- FACT. `backend/tests/plant/` contains 13 files today.
- FACT. `make check-report` on repair3 `27fe23bf` ran `backend-tests`: `Ran 262 tests in 172.517s` and passed. The same target on infra2 `092f4299`: `Ran 262 tests in 143.716s`.
- INFERENCE. `docs/research/CODEBASE-REVIEW-2026-09-21.md` says "about 299 s". That figure was **not** reproduced today. Cite 173 s and 144 s, not 299 s, until someone measures a run that hits 299.

**Recommendation.** Option 1, using the measured ~2.5–3 minutes rather than the report's 5 minutes as the savings estimate. Do not delete `backend/` in the same commit that still has `DENY_REQUIRED`.

**Blocked until then.** A commit that removes `backend/` while `boundary.py` still requires it. Treating the 299 s figure as measured.

---

## D5. Brief B — `target_defined` profile rows

**Question.** Do you add a `target_defined` section for the 11 measured primop edges, and is PR-2 only a documentation row?

**Options.**

1. Add the 11 rows to the profile now. Treat PR-2 (division by zero as a Java `ArithmeticException`) as an RTS defect, not only a profile row.
2. Add all 11 rows, including PR-2, as accepted target-defined behaviour.
3. Defer the whole table until Goal 0013.

**Consequences.**

1. Silent numeric disagreements become named. PR-2 still has to stop unwinding the Java stack (`INV-STACK-005`) or be explicitly accepted as a Java exception.
2. Callers can rely on saturation and on a Java exception for `quot`/`rem` by zero. That is a compatibility promise.
3. Goal 0013 adds more primops on top of an unwritten table. The same edges stay invisible.

**Evidence.**

- FACT. `docs/research/review-2026-09-21/02-admission-primops.md` contains a table of **11** edges (lines 357–367): `quot`/`rem` by zero (PR-2), three `minBound/(-1)` and `quotInt8#` rows, `double2Int#` NaN/out-of-range (PR-1), four shift-count rows, `chr# (-1#)`, and sNaN through `+##`.
- FACT. The same file says `grep` of `target_defined` under `profiles/` was empty at review time. Not re-grepped as a gate today; the briefs of 2026-09-16 are still described as open in `CODEBASE-REVIEW` §2.3.

**Recommendation.** Option 1. Land the table as a profile edit with a failing differential for PR-1. Do not mark PR-2 target-defined until you accept a Java exception crossing the Haskell stack, or you schedule the catch on the explicit stack.

**Blocked until then.** A compatibility claim that these edges match native GHC. Goal 0013's "none unclassified" criterion, if it is read as already satisfied.

---

## D6. Brief C — class and method size limits (CG-2)

**Question.** Who owns JVM class and method size limits, and does the first fix shard classes or only refuse with an owner?

**Options.**

1. Pre-check method size, constant-pool size, and switch shape; attribute the failure to the owning binding; refuse that binding. Shard only after the envelope is stated.
2. Shard every oversized class immediately.
3. Leave the failure module-wide and ownerless.

**Consequences.**

1. One oversized binding no longer aborts the module with an ownerless error. Sharding waits until someone states a size envelope (`01-compiler-codegen.md` asks for that number; `RESOURCE-BUDGETS.md` does not have it).
2. Determinism and the JAR hash become part of the first commit. Easy to get the split wrong before the limit is named.
3. CG-2 stays HIGH. A wide `case` (CG-6) still blows the 64 KiB method limit with no owner.

**Evidence.**

- FACT. `docs/research/review-2026-09-21/01-compiler-codegen.md` CG-2: no bound, no sharding, failure has no owner. ADR 0011 §5 requires the compiler to re-establish method size, constant-pool limits, and deterministic refusal.
- FACT. `docs/research/OPERATOR-DECISION-BRIEFS-2026-09-16.md` recommends attributing emission failure to the block owner already known in `buildClass`. That brief is still open (`CODEBASE-REVIEW` §2.3).
- FACT. `CODEBASE-REVIEW` §6.1 row F3 names the same work as a Wave 0 freeze for module `compiler`.

**Recommendation.** Option 1, as the 2026-09-16 brief's attribution slice, and do not start sharding until the envelope is a number in an ADR or the budget doc.

**Blocked until then.** A claim that oversized modules fail per binding. Parallel work that assumes `Codegen.java` has already been split into `ClassEmit`.

---

## D7. Bootlib strategy ADR before Goal 0013

**Question.** Which bignum backend, which I/O layer, how is `foreign import prim` partitioned, and do you revise Goal 0013's criteria before activation?

**Options.**

1. ADR first: `bignum-native`; a JVM device layer with a named downcall exception list; partition `foreign import prim` into RTS-intrinsic, target-defined, profile-excluded, and refused. Then revise the Goal 0013 criteria (the pending criterion the staleness audit flagged).
2. FFI-first for the device layer, and pick `bignum-ffi` or `bignum-gmp`.
3. Activate Goal 0013 on the current criteria and let the first `ghc-internal` module force the choice.

**Consequences.**

1. Goal 0013 does not make the bignum choice by accident. `bignum-native` avoids a GMP licence decision. It is not cheap until MM-1 is false: the report's "only `ByteArray#` and `Word#`" still depends on primops the compiler does not emit (D3).
2. FFI-first collides with Goal 0015 being after Goal 0013, and `bignum-gmp` adds an LGPL/GPL dependency under rule 11.
3. AC "unsupported foreign-prim fails precisely" and "`ghc-internal` must build" cannot both hold. The build stops on `stg_paniczh` / `stg_absentErrorzh`.

**Evidence.**

- FACT. Pinned source `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghc-internal/ghc-internal.cabal.in` lines 53–66 declare `bignum-native`, `bignum-ffi`, and `bignum-gmp` (all default false). Lines 392–399 set `buildable: False` unless exactly one of the three is enabled.
- FACT. `goals/0013-primop-completeness-and-boot-libraries.md` is `blocked` on Goal 0012. Line 97: "Unsupported native-layout/Cmm/foreign-prim surfaces fail precisely rather than link incorrectly." `docs/research/review-2026-09-21/09-roadmap-parallelism.md` G10 calls the staleness-audit item `goals/0013:94` and says it is still pending. The foreign-prim sentence is line 97 in today's file; the "94" cite has drifted.
- FACT. Plan non-goal versus this criterion is `CODEBASE-REVIEW` §4 and roadmap §3.1 plan bug #1. Counts of 736 foreign imports and 29 `foreign import prim` sites are that report's measurements, not re-counted in this commit.

**Recommendation.** Option 1, with an explicit dependency on the primop ABI (D3) before `bignum-native` is called cheap. Revise line 97's criterion in the ADR's wake, before activation, not after.

**Blocked until then.** Activation of Goal 0013. Adding GMP. Treating the JVM device layer as already decided by the FFI profile ADR.

---

## D8. ADR 0013 amendment for recursive PAP groups

**Question.** Do you accept, reject, or send back the proposal that recursive PAP payloads are published by `Pap.seal` (`VarHandle.releaseFence`) rather than by JLS 17.5 final-field freeze?

**Options.**

1. Accept the proposal as a new ADR after the review that is already required. Do not edit the accepted ADR 0013 text.
2. Reject it and require a publication mechanism that restores "none after construction" for the payload.
3. Leave the proposal pending and do not integrate the infra2 lowering.

**Consequences.**

1. The code on infra2 matches a written row. Reviewers can still reject the fence as too weak (the wait/wake note's confinement rule is the other half).
2. The `unsafeSharingEnv` element stores after the constructor must go, or the freeze text stays false.
3. `1f63b199` and its repair `39d06916` stay off master. CG-1 remains open on master.

**Evidence.**

- FACT. Proposal file `docs/adr/0013-amendment-proposal-pap-recursive-group-release-fence.md` was added in infra2 commit `39d06916` ("CG-1: seal recursive Pap groups"). Tip of that branch is `092f4299`. The accepted ADR `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md` was not edited on that branch (the independent review of `5f45716e` said no accepted ADR was modified; `39d06916` adds a separate proposal).
- FACT. A fresh review of the infra2 delta `5f45716e..092f4299` is running. This brief does not record its verdict.

**Recommendation.** Option 3 until that review is pasted. If the review accepts the fence, option 1 is a separate operator commit that adds a new ADR, not an in-place edit.

**Blocked until then.** Integration of the infra2 CG-1 commits. Any edit to accepted ADR 0013 or `GOAL-0006-FREEZE`.

---

## D9. Governance for parallel module work

**Question.** Do you adopt the writer cap, reviewer cap, `active_goals` array, two-tier gate, per-module manifests, per-module review clocks, and one lease file per run from report §5 and §6.0 step 8?

**Options.**

1. Adopt the package as an ADR, but do not raise the writer cap until per-module manifests and the two-tier gate exist.
2. Raise writers from 2 to 6 now, on the current single `MANIFEST.json` and single `make check`.
3. Change nothing until the 50-commit review halt is done.

**Consequences.**

1. Parallel module work has a machine-checkable ownership table before two agents share a file. The single integration governor (rule 6) stays.
2. Two agents will conflict on `MANIFEST.json` on almost every commit. The global gate becomes the queue.
3. The halt still happens at 50 commits. The structural cap of one active goal remains.

**Evidence.**

- FACT. `docs/research/CODEBASE-REVIEW-2026-09-21.md` §5 (one repo, modules inside it, not submodules yet) and §6.0 step 8 (writers 2→6, reviewers 1→2 or 3, `active_goals`, two-tier gate, per-module manifests and review clocks, one lease file per run, keep rule 6).
- FACT. `docs/research/review-2026-09-21/09-roadmap-parallelism.md` Part 5 rows G1–G10 are the same package. G10 is the Goal 0013 criterion in D7.
- FACT. `git rev-list --count review-1334..master` at `4230ecb0` is **49**. `git rev-list --count review-1334..master -- MANIFEST.json` is **47**. Fraction **47/49**. Tag `review-1334` is `46ff952e` (2026-09-19). Rule 5 plans a review at 45 and stops feature work at 50. Today's design and briefs commits are **not** on `master`, so they did not produce this 49.
- FACT. A green `make check` was not run today. `make check-report` wall, header start to last target log: repair3 `27fe23bf` about **2461 s**; infra2 `092f4299` about **1367 s** (`09:39:09Z` to the `e2e` log). `check` is fail-fast, so those are the full-picture times, not a passing `check`.

**Recommendation.** Option 3 for this week, and option 1 as the content of the review the 49-count is about to require. Do not take option 2.

**Blocked until then.** A second writer on `master`. Editing `AGENTS.md` rule 5, 6, or 8. Splitting `MANIFEST.json`.

---

## D10. Fresh-worktree gate inputs

**Question.** How does a fresh worktree supply the gitignored inputs `make check` needs, without repeating the `.cache` symlink hazard?

**Options.**

1. A documented `make worktree-bootstrap` that copies `patches/ghc/sentinel/build/Sentinel.{o,hi}` and the two ignored `Hub.o` files from a named donor tree, and refuses to create a `.cache` symlink.
2. Tests that need those inputs skip with a loud marker when they are absent outside the main tree.
3. Leave it undocumented. Operators copy by hand.

**Consequences.**

1. `adapter-tests` can run on a fresh worktree. The recipe is reviewable. A symlink is a hard error, which matches IF-2 (`clean` must not walk a symlinked `.cache`).
2. A red sentinel test becomes a skip. That is how a missing product turns into a green gate. Loud is better than silent, and it is still a weakened check.
3. The next fresh worktree fails `adapter-tests` the way repair3's first `make check` did, and someone will be tempted to symlink `.cache` because the old `clean` was `rm -rf .cache`.

**Evidence.**

- FACT. Repair3's first `make check` stopped at `adapter-tests` because the worktree lacked gitignored sentinel products. After `Sentinel.{o,hi}`, both `Hub.o` files, and a `.cache` symlink were supplied, `make check-report` got past `adapter-tests` (directive 5 log). The `.cache` symlink was accepted only because that branch's `clean` was still `rm -rf .cache`, which removes the link and not the target.
- FACT. IF-2, as repaired on infra2 and reviewed at `5f45716e`, refuses to traverse a symlinked `.cache`. A bootstrap that creates that symlink is the bug IF-2 closed.
- INFERENCE. Option 2 will be used to make a gate pass when the products are merely not copied. That is the INV-TEST-003 pattern (do not weaken a check after a failure).

**Recommendation.** Option 1. Copy, do not link `.cache`. Do not add the target in this commit; this brief only asks for the decision. Option 2 is not recommended.

**Blocked until then.** Treating a fresh-worktree `adapter-tests` failure as an RTS regression. Any `.cache` symlink on a branch whose `clean` walks `.cache`.
