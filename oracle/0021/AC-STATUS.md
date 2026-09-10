<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0021 — acceptance status

**This file is authoritative** over every other document in this goal. A row is
not satisfied by source presence or by an agent's report.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | R01 closed, or declared with its measurement | **PASS** | **Round 1 found this NOT closed (H1) and it was reopened and repaired.** The catalogue names three sites; the first pass repaired one, and `run_supervised` still returned `exit_code=0, stop_reason=None` with an orphan alive. Now: the group is terminated whenever any member remains, absence is proven, and the proof rides on `SupervisorResult.group_cleanup_proven`; an unverifiable census authorises **no signal** and reports `False`. All three of AC1's named coverages exist — leader-exit-with-live-child, ordinary completion, and the TERM-ignoring child. Controls assert about the **supervisor**, not the proxy. `evidence/2026-09-10-r01-repair/` |
| 2 | R02 closed, or declared | **PASS** | `KEEP_PREFIXES = ("NIX_","LC_")` replaced by the named properties — POSIX locale categories, the enumerated Nix toolchain set, and a shape pattern for triple-salted wrapper markers. **Zero drift measured over all 20 live `NIX_`/`LC_` names.** Drop-one shows each family load-bearing. `evidence/2026-09-10-r02-repair/` |
| 3 | R03 closed | **PASS** | The child's own verdict is no longer overwritten: `least_successful(derived, reported)` — the only direction that cannot manufacture a success. Identity (`run_id`, `goal_id`) validated before a report is evidence. **Bound:** `base_commit` noted, not enforced. `evidence/2026-09-10-r03-r08-repair/` |
| 4 | R04 closed | **PASS** | Deadline checked first each iteration; selector-based read with a bounded wait; raw reads so a newline-less fragment cannot block past the cap. A silent child that previously ran 30s under a 2s cap **and exited 0** is now killed at the cap. `evidence/2026-09-10-r04-repair/` |
| 5 | R08 closed, or `network_compliant` recorded unverified | **PASS** | The claim is cleared **unconditionally** — nothing observes compliance in any run, so no run may certify it. Schema types the field boolean, so the honest value is `False` with the reason in `scope_check.notes`. `evidence/2026-09-10-r03-r08-repair/` |
| 6 | R05 closed as an instrument, with its Goal 0001 consequence stated | **PASS** | Mark split from clear: `SemanticPass.markOnly` + `clearInactiveAgainst`, so `DeadlockPass` clears against the **final** marked set. DEAD-009 red before / green after. **Goal 0001 verdicts UNCHANGED** — deadlock rc=0 with DEAD-001..008 all PASS and `r7_unseen=0`; reachability `verify` rc=0, `oracle_disagree=0`, `r7_unseen=0`. `evidence/2026-09-10-r05-repair/` |
| 7 | R15 closed as an instrument, with its Goal 0001 consequence stated | **PASS** | Argument tags are read; a CLOSURE consumed by a call returning an erasing reference makes the method UNRESOLVED, which is the fail-closed channel the class contract already promised. `ErasedLocalBlock` red before / green after. **Goal 0001 verdicts UNCHANGED** — findings per probe byte-identical (`GoodBlock=0, DeadLocalBlock=0, HiddenLocalBlock=2, HiddenStackBlock=1, MergeBlock=1`), every negative control still firing. `evidence/2026-09-10-r15-repair/` |
| 8 | mode-1 repaired or declared with mechanism and rate bound | **PASS-WITH-BOUND — declared, NOT repaired** | Satisfied by the criterion's *declared* branch, and it is worth being explicit that the failure is still open. **Mechanism:** the gate that fires is `_slot_has_active_claims`, live condition `sole_wait_claimed and not wait_invoked`, established at `e3b741e2` (2026-09-07) and the claimant — the background reaper drain loop — at `oracle/0004/evidence/2026-09-10-mode1-mechanism/`. **Rate bound:** 0 failures in ~40 draws on 2026-09-10 bounds it at ~3/40 and establishes nothing about zero; at the prior ~12% rate a clean run of that length happens more than one time in five. **Bound:** what remains is the contract decision both diagnoses converged on — should the launch-failure path release its sole-wait claim? If it should, this is a product defect in `scripts/d9c_subprocess_budget.py`; if it may not, the test's expectation is too strong and changing it needs explicit operator approval. **No third instrumentation pass is to be commissioned.** |
| 9 | `make ready` green in the MAIN tree | **PASS-WITH-BOUND** | **This row read PASS at `1ffceb95` and was FALSE.** Round 2 (H-A) found the gate deterministically red: the H1 repair changed `scripts/agent_supervisor.py` again (`a1246e14` -> `ab5beed5`) and the five Goal 0020 clearance records still pinned the old digest — the exact consequence Invalidating revision 1 exists to record, **recreated by the very next repair and not recorded**. The cause was procedural: after the H1 fix I ran `foundation-tests` and the spike gates but **not** `make ready`. Digests updated; `test_d9c_one_shot_execution_clearance` 25/25 OK. **A row claiming a green gate is only valid against a gate run at that row's own pin.** Bound unchanged: `make ready` contains the open mode-1 failure, so green is evidence the tree *can* pass. |
| 10 | `AGENTS.md:31` gate rerun executed | **PASS** | Discharged by that same rc=0 `make ready`. |
| 11 | Independent adversarial review of this goal's own repairs, on a stated pin | **PASS** | Round 3 pin `42a1e204` (Goal 0021 repairs `d6135653..1f5fa35b`, plus N2). Grok + Copilot Luna: **no HIGH in this goal's own repairs.** Copilot reported one HIGH (AC9 not re-gated at `42a1e204`); verified against `git diff bea7d042..42a1e204` and regraded medium — digest-pinned runner files are unchanged, the gate was not shown red, and AC9 does not claim this pin. Opus/Sol/Qwen quota-skipped; DeepSeek unusable. Controls 7/7 OK. `evidence/2026-09-10-review-round-3/` |

**All seven stranded HIGHs are closed** — R01, R02, R03, R04, R05, R08, R15 —
each with a negative control red before and green after and a positive control
green in both directions. Both instrument repairs leave every Goal 0001 verdict
unchanged, verified by running both spike gates in full.

**The one consequence is resolved.** R01's repair invalidated a Goal 0020
clearance binding; the scope that forbade recording it was itself the defect —
this goal mandated work whose completion it forbade, the same shape as the
freeze's §5 clause 1. Invalidating revision 1 amends the scope to cover a
repair's own record consequences and nothing more: no permission field was
touched, and every record in that package still reads `launchable: false`.
See `evidence/2026-09-10-clearance-conflict/` for the escalation as first
written, and the revision in `goals/0021-stranded-defect-repair.md` for why
updating the digests is the record telling the truth rather than a concession.

## Declared bounds

Every bound in this goal, in the file that claims authority over them.

* **R03 / `base_commit`.** Run identity is `run_id` and `goal_id`; `base_commit`
  is noted, not enforced. **Not covered:** a report whose `run_id` and `goal_id`
  match but whose `base_commit` does not is accepted, with the mismatch recorded
  in `scope_check.notes` and nowhere else.
* **R03 / the severity rank (L2).** The six-way ordering is **not exercised**:
  the child's report is loaded only when the derived status is already
  `completed`, so this reduces to *completed loses to everything*. A
  mis-ordering among the other five is unobservable today. The rank is bound to
  the schema enum by `test_every_schema_status_is_ranked` so it cannot go stale.
* **R02 / drift.** Zero drift is measured against **this host's** environment,
  20 names, all of them `NIX_`. **The `LC_` family was measured against
  nothing.** A `NIX_` variable another machine sets and this one does not would
  be dropped.
* **R04 / two defensive fixes with NO control (M1).** The drain-before-break
  runs only when a write and an exit land strictly between a select timeout and
  the following `poll()` — microseconds, not schedulable; a test with a child
  writing 1.2s in stays green with the drain deleted. The EOF-while-running
  guard cannot be reached through this wrapper at all, because `make` holds a
  copy of the pipe's write end for the whole build. Both are cheap and correct;
  neither is verified. A test asserting the second was written and **deleted**
  when mutation showed it green either way.
* **R04 / the fourth catalogued follow-up** — a surviving descendant after a
  normal exit — is **not covered**.
* **R05 / shape coverage.** DEAD-009, DEAD-010 and DEAD-011 construct three
  shapes: a weak keyed on a wait-reachable object, a waiter on that weak's
  value, and a genuinely unreachable key. **Not covered:** the catalogued
  follow-up's alternating weak/wait chains and order permutations. The
  native-registry roots are added before the mark phase and so are unaffected,
  but nothing enforces that a future root discovery also precedes the clear —
  the obligation that a `markOnly` caller must call `clearInactiveAgainst` is
  structural, not checked.
* **R05 / the Goal 0001 consequence.** Every deadlock and reachability verdict
  is unchanged, run in full. That is a statement about the **suite**, which
  before DEAD-010 could not observe the composition at all; it is not a claim
  that the spike justifies the combined weak/wait algorithm in general.
* **R15 / breadth (L3).** The new rule is a **reporting** rule, not an analysis.
  It fires on every reference-returning call that consumes a CLOSURE, including
  an instance method on a closure receiver, and cannot distinguish a helper that
  returns the closure from one that discards it. Real generated code routing
  closures through erased signatures would be reported UNRESOLVED **in bulk**
  rather than analysed. On the probe corpus it fires only in `ErasedLocalBlock`
  and the five counts are byte-identical, so no Goal 0001 verdict moves.
* **R01 / scope of the census (L4, round 2).** The census is **group-scoped**: a
  descendant that calls `setsid()` leaves the pgid and is invisible, so
  `group_cleanup_proven` can be True with it alive. Correct for the field's
  definition, and **not** covered.
* **R01 / a stale test NAME (L5, round 2).**
  `tests/provenance/test_d9c_p0_slice3_daemon_disappearance.py:185` is called
  `test_wait_process_group_gone_is_leader_only` — the R01 defect stated as a
  property. Its body checks something else entirely and still holds (that the
  generic helper does not reach into the Goal 0020 builder proof), so it is a
  stale name, not a stale test. **Renaming is a test change and needs operator
  approval**; until then the name invites the regression back.
* **R03 / two more hand-copied schema fragments (L1, round 2).**
  `run_agent.py:48-62` duplicates the status enum and the `scope_check` keys in
  the no-`jsonschema` fallback. Unbound, but they fail closed, and `jsonschema`
  is pinned in `flake.nix:86` and present, so the fallback is dormant here.
* **R05 / no R7 negative for the new DEAD cases (L3, round 2).** DEAD-009, 010
  and 011 are not in `DeadMain.runNegative`. By mutation, 010 and 011 do red for
  the reasons they name; **DEAD-009 stays green under both mutants**, because
  its falsifier is the eager clear inside `SemanticPass.run`, which no gate
  mutant reintroduces.
* **Pre-existing: `spikes/stack/results/stack-cases.txt` (L8, round 2)** is a
  tracked artifact whose `unboundedAccel` line flips between JVM runs, so any
  gate run dirties a clean checkout. Not introduced here; named so it is not
  mistaken for this goal's doing.
* **AC9 / the gate.** One green `make ready` of a suite containing a known
  intermittent failure is evidence the tree **can** pass, not that it does.
  The recorded run is `bea7d042`. Pin `42a1e204` adds N2 and tests that do
  not touch `REQUIRED_RUNNER_PATHS`; AC9 is not recertified at that later
  pin (round 3 F1, Copilot HIGH regraded).

## Defects introduced by this goal's own repairs — FOUR, not one

An earlier version of this section said "One". That was false, and it was false
in the direction that flatters the work.

1. **The first `report_identity_matches` also enforced `base_commit`**, which
   broke `test_success_fake_agent` because a fixture writes a placeholder there.
   Caught by a positive control before it shipped; it is how the R03 bound above
   was found rather than shipped.
2. **H1's first repair added a silent five-second wait** and still returned
   success with an orphan alive — a behavioural change that closed nothing.
3. **Removing `proc.poll()` from the supervisor's `finally` removed the reap**,
   leaving the leader a zombie. A zombie appears in a pgid census, so cleanup
   looked unprovable on every ordinary exit;
   `test_sigterm_handler_pattern_reaps_child` failed 3 of 3.
4. **The zombie filter parsed a column that can be empty.**
   `ps -eo pid=,pgid=,state=` prints no state for a process mid-transition —
   measured on a reparented orphan — so requiring three fields **silently
   dropped that member** and the census missed the exact runaway it exists to
   find. Now `maxsplit=2` on the two always-present fields, with a missing state
   treated as live.

Three of the four are the dominant defect class, and 3 and 4 sit inside the fix
for 2.

## Defects in the verification probe — five, all found before it was trusted

Recorded because the probe is the instrument these repairs are judged against,
and every one is this repository's dominant class: a proxy standing in for the
property it names.

1. `ROOT = parents[3]` landed on `oracle/`. Six loud `PROBE ERROR` lines.
2. R03 guard "inside any `If`/`Try` in the file" — true of nearly every
   statement. Reported DOES NOT REPRODUCE for a live defect.
3. Narrowed to "any `If`/`Try` between node and function" — called a broad
   wrapping `try:` a guard. DOES NOT REPRODUCE again.
4. **Would have passed the defective file.** Widened to "any node mentioning
   `report['status']`", which counted the *write* as a read, since walking an
   `Assign` walks its target.
5. Scanned raw source text, so it matched `readline()` inside the repair's own
   **comment**. A probe that reads commentary measures the wrong document.

Both surviving predicates are now verified **in both directions** — the original
code must REPRODUCE and the repaired code must not. A one-sided check would have
accepted defect 4.
