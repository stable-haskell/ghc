<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0021 — acceptance status

**This file is authoritative** over every other document in this goal. A row is
not satisfied by source presence or by an agent's report.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | R01 closed, or declared with its measurement | **PASS** | `process_group_alive` took a real group census (`ps -eo pid=,pgid=`) instead of `ps -p <leader>`. Negative control red before / green after; positive control green in both directions; a census that cannot be taken answers ALIVE, not absent. `evidence/2026-09-10-r01-repair/` |
| 2 | R02 closed, or declared | **PASS** | `KEEP_PREFIXES = ("NIX_","LC_")` replaced by the named properties — POSIX locale categories, the enumerated Nix toolchain set, and a shape pattern for triple-salted wrapper markers. **Zero drift measured over all 20 live `NIX_`/`LC_` names.** Drop-one shows each family load-bearing. `evidence/2026-09-10-r02-repair/` |
| 3 | R03 closed | **PASS** | The child's own verdict is no longer overwritten: `least_successful(derived, reported)` — the only direction that cannot manufacture a success. Identity (`run_id`, `goal_id`) validated before a report is evidence. **Bound:** `base_commit` noted, not enforced. `evidence/2026-09-10-r03-r08-repair/` |
| 4 | R04 closed | **PASS** | Deadline checked first each iteration; selector-based read with a bounded wait; raw reads so a newline-less fragment cannot block past the cap. A silent child that previously ran 30s under a 2s cap **and exited 0** is now killed at the cap. `evidence/2026-09-10-r04-repair/` |
| 5 | R08 closed, or `network_compliant` recorded unverified | **PASS** | The claim is cleared **unconditionally** — nothing observes compliance in any run, so no run may certify it. Schema types the field boolean, so the honest value is `False` with the reason in `scope_check.notes`. `evidence/2026-09-10-r03-r08-repair/` |
| 6 | R05 closed as an instrument, with its Goal 0001 consequence stated | **PASS** | Mark split from clear: `SemanticPass.markOnly` + `clearInactiveAgainst`, so `DeadlockPass` clears against the **final** marked set. DEAD-009 red before / green after. **Goal 0001 verdicts UNCHANGED** — deadlock rc=0 with DEAD-001..008 all PASS and `r7_unseen=0`; reachability `verify` rc=0, `oracle_disagree=0`, `r7_unseen=0`. `evidence/2026-09-10-r05-repair/` |
| 7 | R15 closed as an instrument, with its Goal 0001 consequence stated | **PASS** | Argument tags are read; a CLOSURE consumed by a call returning an erasing reference makes the method UNRESOLVED, which is the fail-closed channel the class contract already promised. `ErasedLocalBlock` red before / green after. **Goal 0001 verdicts UNCHANGED** — findings per probe byte-identical (`GoodBlock=0, DeadLocalBlock=0, HiddenLocalBlock=2, HiddenStackBlock=1, MergeBlock=1`), every negative control still firing. `evidence/2026-09-10-r15-repair/` |
| 8 | mode-1 repaired or declared with mechanism and rate bound | **UNRESOLVED** | Mechanism established twice (`e3b741e2`, then `oracle/0004/evidence/2026-09-10-mode1-mechanism/`). **No third diagnosis is to be commissioned.** What is open is the contract decision both converged on: should the launch-failure path release its sole-wait claim? |
| 9 | `make ready` green in the MAIN tree | **FAIL — operator decision pending** | **rc=2 after the repairs**, and NOT from the intermittent failure. R01 changed `scripts/agent_supervisor.py`, which Goal 0020's one-shot execution-clearance package pins by digest in five records under `oracle/0001/evidence/**` — outside this goal's scope. Three options with a recommendation at `evidence/2026-09-10-clearance-conflict/`. Previously (before the repairs): | rc=0 twice on 2026-09-10, artifacts at `oracle/0004/evidence/2026-09-10-check-report/`. **Bound:** `make ready` contains the open mode-1 failure, where green is the majority outcome. ~40 clean draws bound its rate at ~3/40 and establish nothing about zero. |
| 10 | `AGENTS.md:31` gate rerun executed | **PASS** | Discharged by that same rc=0 `make ready`. |
| 11 | Independent adversarial review of this goal's own repairs, on a stated pin | **NOT STARTED** | No round has run against `oracle/0021`. |

**All seven stranded HIGHs are closed** — R01, R02, R03, R04, R05, R08, R15 —
each with a negative control red before and green after and a positive control
green in both directions. Both instrument repairs leave every Goal 0001 verdict
unchanged, verified by running both spike gates in full.

**One consequence is unresolved and it is the operator's:** R01's repair
invalidates a Goal 0020 clearance binding. See `evidence/2026-09-10-clearance-conflict/`.

## Declared bounds

* **R03 / `base_commit`.** Run identity is `run_id` and `goal_id`, which is the
  defect R03 names. `base_commit` is a different property, and existing fixtures
  write a placeholder there rather than a claim; enforcing it rejected a report
  that was not lying about its identity and broke a passing control. **Not
  covered:** a report whose `run_id` and `goal_id` match but whose `base_commit`
  does not is accepted, with the mismatch recorded in `scope_check.notes` and
  nowhere else.
* **R02 / drift.** Zero drift is measured against *this host's* environment, 20
  names. A `NIX_` variable that some other machine needs and this one does not
  set would be dropped. The enumeration is the property as observed here.
* **AC9 / the gate.** As above: one green run of a suite containing a known
  intermittent failure is evidence the tree can pass, not that it does.

## Defects introduced by this goal's own repairs

**One, caught by a positive control before it shipped.** The first
`report_identity_matches` also enforced `base_commit`, which broke
`test_success_fake_agent` — a fixture writes a placeholder there. That is how
the bound above was found rather than shipped.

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
