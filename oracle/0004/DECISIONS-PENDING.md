<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 — the decisions, with their artifacts

(The title said *four*. A fifth surfaced on 2026-09-08; see the end.)

## CURRENT STATE — read this before the decision list

Written at 100% context, replacing an earlier summary that said everything
was ready and blocked solely on decisions. **That is no longer accurate.**

**No operator approval has been received on any of the four decisions.**
**No further test run or full gate is authorized.** The infrastructure retry
allowance is spent (three gate attempts, two R06 attempts).

| item | actual state |
|---|---|
| R06 patch | header defect **repaired**; independently rechecked: `git apply --check` = 0, `--numstat` shows exactly 1 addition / 1 deletion in each of the four files. **Runtime behaviour still unverified.** |
| MEDIUM-R patch | draft 8, applies, static pre-flight clean. **Unverified.** |
| first bounded driver | **REJECTED** in static review for six defects — no new session/group, leader-only liveness (catalogue R01), deadline excluding setup and non-monotonic, `set -e` discarding failure status, missing sequence scripts, no offline/sanitized execution. Retained at `superseded/driver-REJECTED.md`. **Never executed.** |
| driver `run_bounded.py` | Reviewed at depth for the first time and repaired across three rounds. **Six original HIGH: four closed, one downgraded on measurement, one standing as a MEDIUM.** Two further repair-review rounds closed six more. Review of this file is **closed** on the third reviewer's recommendation — the decision it informs is already made, the defect-injection rate is not falling, and the residual risk is dominated by what static review cannot reach. **Only sequence A is admissible** (see decision 4). Ten self-test files pass. The launch-to-registration gap stays declared and needs a design that does not exist. Full log: `evidence/2026-09-08-r20-proposed-revision/DRIVER-REVIEW-FINDINGS.md`. |
| cleanup-review findings | HIGH launch ownership **OPEN** (a sigmask attempt was reverted: it masks only the calling thread, the child inherits the block and could ignore SIGTERM, and no mask covers a KILL before publication — needs a launch handshake). HIGH stale-PGID **OPEN** (the command-line anchor authenticated any group running the same executable; `owns_group` now refuses unconditionally and the reaper reports UNRESOLVED rather than signalling). MEDIUM post-status misattribution addressed in source, **unreviewed**. The design at `evidence/2026-09-08-r20-proposed-revision/OWNERSHIP-AND-DEADLINE-DESIGN.md` has been reviewed and its mechanism **REJECTED**; it is no longer awaiting review. `driver-selftest/test_ownership_spec.py` is an **unrun, incomplete sketch** against that rejected mechanism — invalid `sleep` invocation, assertions on return codes rather than on whether a child was signalled, no cleanup of the sessions it creates, and cases 9-15 unconditional TODOs. Retained as a record of the case list only; do not run or repair it. |
| what is still untested | cleanup after the **controller itself** dies — nothing establishes that. `reap_leftovers.py` and `run_verification.sh` are written and **unrun**; `driver-selftest/test_reaper.py` exists with no passing claim attached. |
| wrapper | `run_verification.sh` — the authorised invocation. 3030s bounds the **normal path only**; the claim that it bounds every path is **WITHDRAWN** — no all-path proof has been accepted. The four cancellation defects are **still OPEN**; two sub-parts are repaired (an expired budget no longer floors to 1 and so cannot start new work; the in-flight reaper keeps `wait`'s real status instead of substituting `reap.status`). **Unrun.** Reviews are FINAL, not in progress: `.agent-runs/codebase-review-2026-09-08/cleanup-review-1d4420eb.md` and `ownership-design-review-2809f2dd.md`. The wrapper still computes budgets in the shell with dynamic helper reads; the design's fixed-constant and reserved-cleanup rules are **proposed, not implemented**. |
| external cleanup | `reap_leftovers.py` — imports the driver's own `census`/`reap_group` rather than reimplementing them. Reports CLEAN / LEFTOVER / **UNRESOLVED**; a ledger whose completeness cannot be established is never CLEAN, for empty *and* nonempty ledgers. The superseded `.sh` version is under `superseded/`: it reimplemented the census fail-open and parsed pgids with `sed`, dropping every entry but the last. **Unrun.** |
| R20 patch | **RESOLVED 2026-09-10.** The operator authorised Invalidating revision 1 to `GOAL-0004-FREEZE.md`, scoping §5 clause 1 and its escape sentence to commits changing tracked source under `backend/` or `patches/`. Applied to the freeze, with what was learned and the arithmetic showing it changes no verdict (0 source commits since `8b591a81`). AC10 is PASS-WITH-BOUND. |
| ownership mechanism | **REJECTED.** The group-anchor design failed final review with four HIGHs: `exec` drops the token from argv; a group TERM kills the anchor exactly when a TERM-resistant grandchild still needs identity; pre-fork reservation does not finish the launch protocol. The structural one: **inspection is not atomic with signalling** — check succeeds, members exit, pgid is reused, signal hits a stranger, and another `ps` only moves the race. That is why five predicates in a row failed; they were one losing shape. Candidate direction (a process signalling its **own** still-live group via an inherited control channel) is **noted, not approved, not designed**. `owns_group` returns `False`, so the reaper refuses to signal and reports UNRESOLVED. |
| threat model | Now stated, correcting my own claim: the token is **not** unforgeable — argv and the ledger are readable, so any same-user process can copy it. The design covers **accidental** misidentification among cooperating same-user processes, not a hostile peer, which can already signal these processes directly. |
| gate rerun after history correction | **OWED and UNEXECUTED.** `AGENTS.md:31` requires it after the metadata-only rewrite that stripped 11 forbidden `Claude-Session:` trailers. The rewrite was independently verified to preserve every tree, author, date and subject, so no gate-visible content changed — but that is an argument, not a gate run. Blocked by the hold and the spent retry allowance. **Not waived.** |
| session bound | A **200k soft-token incident** was recorded (200.9k observed). Remaining work in that session was bounded to records and handoff: no implementation, no live tests, no Nix, no builds. Attempting the ownership design in a session that long is how six consecutive regressions happened. |
| seven repository-wide HIGHs | **all OPEN**, and **none workable under Goal 0004**: R01-R05, R08 and R15 cite no path under `backend/**`, which is this goal's allowed scope. R05/R15 additionally belong to Goal 0001, which is complete and must not be re-opened — decision 5. |
| `tests/provenance` slice1/slice2 | **failing, undiagnosed**, no threshold moved |
| full gate | **has never passed** on the integrated tree |
| periodic review gate | **open at 50**, `make review-status` rc=1, tag deliberately deferred |

Monitor continuity and evidence: `.agent-runs/codebase-review-2026-09-08/monitoring.json`.

A note on the artifacts below, since it bears on how much to trust them: the
MEDIUM-R patch took **eight** drafts and the driver has taken five, each
earlier one presented as complete and each found defective by someone reading
the resulting source rather than my summary of it. `git apply --check`
establishes syntax, never semantics. Assume the same of anything here not
marked independently rechecked.

---

Every proposal below is 

## 1. MEDIUM-R — may I change two assertions?

**Artifact**: `evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch`
(9 hunks, 247 lines; `git apply --check` clean — syntax only). **Six**
superseded drafts under `superseded/`, each named for the defect that
superseded it: INCOMPLETE, NO-CALLSITE, NO-REGRESSION, WRONG-METHOD,
SIZE-ONLY, MISSED-959.

**Asks**: convert **both** production assertions — `test_profile_does_not_allow_slash_or_all_tmpdir`
and `test_writes_outside_work_are_denied_and_work_write_succeeds` — from
requiring the work-wide write allow to asserting the production profile
emits **no** `file-write*` at all, and route the write plant through an explicit
`write_scratch` opt-in confined to a strict subdirectory of the work
directory.

**Why**: `cp/` — the classpath `Launch` loads — and every `.sb` profile live
inside the directory the current allow covers. Measured: `Launch.class`
truncated 6484 -> 1 bytes; launch 1 rewrote its profile to `(allow default)`
and launch 2 then listed the home, `count=252`. Emit and `Launch` complete
with **no** write allow (rc=0, `values=3`), so the pipeline needs none of it.

**Instruction source**: the recurring **Supervisor check-in**'s STANDING
RULES — *"Never weaken a test; test changes need explicit operator
approval."* A distinct source from the code-review monitor. The project's
general anti-masking rule does **not** cover this change; citing it earlier
overstated the constraint.

**Yes** -> apply, then **Sequence B** of decision 4 verifies it: one green
`test_sandbox` run, then the failing control (revert the scratch grant to
work-wide inside the builder), which must redden the trust-anchor regression
and the production-profile assertion. An earlier version of this index
pointed at a run that listed only the R06 modules and budgeted no control —
it could not have verified this patch.
**No** -> MEDIUM-R stays declared with its measurements. Clause 2 stays unmet.

---

## 2. R06 — may I correct four `swapTup` fixtures?

**Artifact**: `evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch`
(four lines, one per file).

**Asks**: change `(SlotRef("us0"), SlotRef("us1"))` to
`(SlotRef("us1"), SlotRef("us0"))` in `test_corpus_lower.py:89`,
`test_lower.py:85`, `test_admit.py:31`, `test_emit.py:38`.

**Why**: `Sentinel.hs:22-25` is `case t of (# a, b #) -> (# b, a #)` — a
swap. The dump prints `[us us]` for both binders because GHC drops Uniques
and cannot disambiguate; the source can. `test_execute.py:152` already uses
the swap, so the suite holds two contradictory transcriptions of one binding.
Not covered by `admit.py:28-30`, which bounds bodies the tree cannot check.

**Consequence is UNMEASURED.** Two attempts failed on an incomplete export.
The broad tracebacks were lost, so the failure mode is **not established** —
an earlier note here called them ImportErrors, which the retained evidence
does not support. Neither attempt says what the correction breaks.

**Yes** -> apply and measure in decision 4's run.
**No** -> R06 stays declared. Clause 2 stays unmet.

---

## 3. R20 — invalidating revision to §5?

**Artifact**: `evidence/2026-09-08-r20-proposed-revision/r20-revision.patch`
(2 hunks, +53; `git apply --check` clean).

**Asks**: amend `docs/testing/GOAL-0004-FREEZE.md` §5 so a round over an
unchanged tree counts when it re-runs the suite in a clean export and
re-executes the touched controls, and so an append-only review attestation
forces no round and is owed no later review.

**Why**: §5 cannot terminate as written. The commit recording the second
clean round is itself a commit after that round; and a round over unchanged
code cannot count. Confirmed independently by a read-only policy reviewer
(`.agent-runs/codebase-review-2026-09-08/r20-policy-review-cb9883f3.md`).

**The bar is untouched**: two rounds with no HIGH, every MEDIUM closed or
declared, a HIGH still resets the count. Attestations exclude
`oracle/expected/`, `oracle/protected/`, contracts, `goals/`, `docs/adr/`,
`docs/spec/`, `docs/policy/`, `docs/testing/`, source pins and goal-state.

**This is an operator act.** Changing a goal's criteria after results are
visible needs an explicit invalidating revision, and the freeze is in the
normative frozen set. I will not apply it.

**Yes** -> §5 becomes satisfiable either way. Applying it also moves a
normative pin: recompute the digest as `test_normative_documents_frozen.py`
does — `sha256` after `_normalise`, first 16 hex — and update
`NORMATIVE_DOCS` in the same commit. The guard is not disabled.
**No** -> AC10 cannot be decided by any number of further rounds.

---

## 4. Budget — one bounded verification job?

**Artifact**:
`evidence/2026-09-08-r20-proposed-revision/BUDGET-REVISION-PROPOSAL.md`.

**Asks**: one additional infrastructure job. The allowance is one per slice
and is spent — three gate attempts and two R06 attempts, accounted for in
`2026-09-08-retry-budget-breach/` and `2026-09-08-r06-unmeasured/`.

**Scope**: Sequences A (R06), B (MEDIUM-R, including its failing control),
or C (both, in separate exports), specified exactly in the proposal —
modules named per sequence; **2400s in-process aggregate inside a 3030s
wall-clock maximum**; TERM then KILL with the graces stated in the
amendment; direct child exit captured, full log retained, export cleaned up.
Test processes: **A=1, B=3, C=4** — the control is two separately named
invocations, not one. Never `make
ready`, `make check`, or a discovery sweep.

**The amendment text** to be committed to the goal file *before* any run is
quoted verbatim in the proposal. This evidence file does not itself raise
the cap.

**No thresholds move. No criterion weakens.**

---

## What none of these touch

Seven repository-wide HIGHs remain **OPEN**, two of them (R05, R15) against
**Goal 0001, which is marked complete** — whether that reopens its acceptance
is a separate operator decision. The `tests/provenance` slice1 and slice2
supervision failures remain undiagnosed and handed off, with no threshold
moved. No full gate has passed on the integrated tree.

The periodic review gate is **open at 50** and `make review-status` returns
rc=1. Its tag is deliberately deferred: placing it would reset the counter
over commits no round has reviewed.


---

## 5. R05 and R15 have nowhere to be fixed — newly surfaced, not yet decided

Checked because a stop hook asserted Goal 0001 was incomplete and that two
goals were active at once. **Both claims are wrong**, and the record now
says why:

* `state/goal-state.json` — `0001: complete`, `0004: active`, `0020: complete`.
* `goals/0001-*.md` header says `Status: complete`. Its body says the goal
  "stays blocked until 0020 completes" and that 0020 "must complete before
  this goal may return to ready" — that condition is **satisfied**, because
  `goals/0020-*.md` is `Status: complete`. The file reads as
  self-contradictory only if you stop at the body.
* Exactly one goal is active. There is no §5 violation.

**The consequence nobody recorded.** The goal file, lines 197-201, closes
Goal 0001's six joints with a verdict each, all PASS-WITH-BOUND, and then
says: *"Do not re-open them; re-activating a complete goal violates this
file's own 'only ONE goal is active at a time'."*

R05 (deadlock/weak composition clears a live weak too early) and R15 (stack
verifier loses closure provenance through `Object`) are HIGH findings whose
subject matter is Goal 0001's. So they cannot be repaired under Goal 0001
without breaking the no-re-open rule, and they are out of scope for Goal
0004, whose allowed paths are `backend/**`. The external catalogue's
recommended order (§5.1) says to fix R01-R05, R08 and R15 in bounded slices,
which no currently active goal permits.

They are therefore **stranded**: real, HIGH, and with no goal that may touch
them. That is a decision, and it is not mine:

* **(a)** open a new goal for the Goal 0001 repairs, making it the one active
  goal after 0004 closes; or
* **(b)** carry R05 and R15 as declared, measured debt against 0001's
  PASS-WITH-BOUND verdicts, which means amending 0001's completion record to
  name them — an edit to a complete goal; or
* **(c)** decide the two findings do not hold, which needs someone to say so
  against the catalogue's evidence.

I am not choosing between these. Nothing about them blocks the other four
decisions, and nothing about them is repairable under the active goal.


---

## 6. Fix-2 and Fix-1 — a smaller change that may be worth more than the redesign

Newly surfaced 2026-09-08 after four ownership design rounds, three of them
rejected. Full memo: `evidence/2026-09-08-r20-proposed-revision/LANDING-PLAN-AND-RECOMMENDATION.md`.

**The constraint everything follows from:** with a plain `Popen` child as
process-group leader, you cannot learn its exit status without releasing its
pgid. `wait`, `poll` and `waitpid(WNOHANG)` all reap; `os.waitid(…WNOWAIT)` is
measured absent on this CPython. So a fix must give up the leader's status
(unacceptable), or the right to signal the group after the step completes (the
minimal fix — leftovers get reported, not killed), or interpose a process that
holds the pgid and reports over a pipe (revision 3, which is why it needs a
new process).

**Two defects verified in the tree**: reap-then-signal in the driver, and a
`kill -KILL` authorised by a substring match over `ps` output in the wrapper,
with up to 210s between check and kill.

**Fix-2 (wrapper)** — pure deletion, one file, ~55 lines removed, no Python
touched. Closes the resemblance kill entirely, plus a second instance of the
same defect at `:181`/`:189` that revision 3 never noticed. One trap: the
`controller_retired` verdict gate at `:81`/`:271-278` must be rewritten in the
same commit or every cancellation exits 2.

**Fix-1 (driver)** — ~20 lines, closes reap-then-signal globally. **Needs one
measurement first**: does a completed `nix develop -c python3 -m unittest`
step leave descendants in its pgid? If it does, PASS becomes unreachable. The
resource hold currently bars that run, so Fix-1 waits on the hold, not on more
design.

**Revision 3** — recommended NOT to land. Its mechanism survived attack, but
the change set it implies is 10 files, atomic with no coherent intermediate
state, 210s short of its own cleanup budget before it adds anything, holed in
two places with no authorised repair, and carrying a case table its own text
declares absent rather than passing.

**The decision**: land Fix-2 now; measure then decide Fix-1; keep hypothesis
(a) and shelve revision 3. All three are yours, not mine. |


---

## Decision 4 UPDATED — do not approve the budget revision in its current form

First depth review of `run_bounded.py` found **six HIGH**; full memo at
`evidence/2026-09-08-r20-proposed-revision/DRIVER-REVIEW-FINDINGS.md`.

**Measured, not argued:** the mutation control can never be satisfied.
`_verbose_ok` requires a one-line `... ok`, but `unittest -v` emits a
**two-line** description whenever the test has a docstring, and `GREEN_TEST`
has one. A cleanly passing green control classifies as
`ok-names-another-test`, so **sequences B and C cannot return 0 at all**. My
own 17-case classifier suite missed it because every fixture used the
no-docstring form — it encoded my assumption about the format rather than the
format.

**And sequence A can report PASS on exit codes alone**: the suite log is
written and never parsed, so a zero-test or fully-skipped collection passes;
`git apply` success does not establish the tree changed, so an all-context
patch passes. An unmodified tree running nothing reports PASS.

So the only sequence that can pass is the one with **no sensitivity evidence
behind it**. Spending the authorised run now buys either nothing (B, C) or a
confident wrong verdict (A). Fix-1's measurement is separate and much smaller
and does not need this driver.

Also verified: the AUTHORIZED gate reads the *parent* directory and never
compares the file's contents to anything, so one approval covers every sibling
attempt directory for any sequence, commit and patch pair, unlimited times. |


---

## Decision 4, FINAL FORM — the arithmetic, not a judgement

Superseding the earlier "do not approve in its current form". The driver now
refuses an inadmissible plan **before spending anything**, and the numbers are
settled:

| sequence | needs | admissible (2400 − 180 cleanup) | result |
|---|---|---|---|
| **A** (R06 only) | 1710s | 2220s | **fits**, ~510s slack |
| B (MEDIUM-R + control) | 2550s | 2220s | refused |
| C (both) | 4110s | 2220s | refused |

Per-step reap is **120s**, not 90s: each grace loop tests the clock at the top
and *then* censuses, so each can overrun by a full census budget. The earlier
90s figure was a floor.

**The proposal asks for C.** C cannot run under the proposed budget, and
neither can B. Three ways forward, all yours:

1. **Authorise sequence A only.** It fits with real slack, and it is the R06
   consequence measurement that decision 2 has been waiting on.
2. **Raise the aggregate.** B needs ~2730s; C needs ~4290s.
3. **Split B into two jobs** — the green suite and the mutation control as
   separate authorisations.

Option 1 needs no budget revision at all, which may make decisions 2 and 4
separable for the first time.

## What running sequence A would and would not establish

**Would**: whether the R06 fixture correction breaks any of the five modules
that pass with the wrong transcription — the measurement decision 2 needs.

**Would not**: anything about MEDIUM-R sensitivity. That is sequence B, which
does not fit.

## State at `f68459ad`

* Fix-2 **accepted** after three reviews; the wrapper's four `kill -KILL`
  sites are zero, and it signals only one pid it owns, once, before any
  command substitution.
* Ownership: mechanism **rejected**; hypothesis (a) — ownership by unreaped
  parenthood — survived adversarial attack and is the one durable result of
  four design rounds. The candidate direction is recorded, not designed.
* Ten self-test files pass, covering the classifier (against **generated**
  unittest output, not hand-written fixtures), suite outcomes, the census, the
  supervision gate, live supervision with real signals, the registry under
  contention, and the approval gate and admission arithmetic.
* The gate rerun owed after the metadata correction is **still outstanding**.
* The seven repository HIGHs are **all open** and **none is workable under
  Goal 0004's scope**.

Nothing is approved. Six decisions stand.
