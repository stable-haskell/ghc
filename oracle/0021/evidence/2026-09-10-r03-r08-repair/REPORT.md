<!-- SPDX-License-Identifier: Apache-2.0 -->
# R03 and R08 closed

Both live in `scripts/run_agent.py`, so they are one slice and one commit.
R03 is sequenced first in Goal 0021 because it is the defect that makes every
agent report in this repository untrustworthy as evidence — including reports
this goal would otherwise rely on.

## R03 — a zero exit could erase a reported failure

A run has two independent verdicts: one the runner **derives** from process exit
and path scope, and one the child **reports** about itself. They can disagree,
and `run_agent.py:257` resolved that by overwriting the child's with its own.
Nothing anywhere in the file read the report's own status first — every
condition tested `stop_reason`, `exit_code`, scope flags, or the derived
variable. So a child exiting 0 while reporting `failed` was saved `completed`,
with its failure summary still sitting beside the wrong verdict.

**Repair:** resolve by severity. `least_successful(derived, reported)` returns
whichever verdict is less successful, over an explicit rank. That is the only
direction that cannot manufacture a success.

**Second half — identity.** `validate_schema` checked the report's *shape* and
never its *subject*, so a schema-valid report belonging to another run satisfied
it completely. `report_identity_matches` now requires `run_id` and `goal_id` to
match the task, and a mismatch is treated as a malformed report.

**DECLARED BOUND:** `base_commit` is **noted, not enforced**. Run identity is
`run_id` and `goal_id`, which is the defect R03 names; `base_commit` is a
different property and existing fixtures write a placeholder there rather than a
claim. Enforcing it rejected a report that was not lying about its identity and
broke a passing control. **Not covered:** a report whose `run_id` and `goal_id`
match but whose `base_commit` does not is accepted, with the mismatch recorded
in `scope_check.notes` and nowhere else.

## R08 — compliance asserted with nothing behind it

`network_policy` was read from the task schema and never consumed when launching
a child, while the default report asserted `network_compliant: True`.
Environment filtering is not network isolation.

**Repair:** the claim is cleared **unconditionally**, not only when a task
declares a policy — nothing observes compliance in any run, so no run may
certify it. The schema types the field boolean, so the honest value is `False`
with the reason in `scope_check.notes`. An unobserved property is not satisfied.

## Coverage — failing-first, with the positive controls kept

    before repair:  Ran 8 tests ... FAILED (failures=3)
    after repair:   Ran 8 tests ... OK

Three negative controls, each red before and green after:

* `test_zero_exit_child_reporting_failed_is_not_saved_as_completed` — new fake
  `self_failed.py` exits 0 and reports `failed`.
* `test_report_for_another_run_is_not_treated_as_this_runs_evidence` — new fake
  `wrong_identity.py` writes a schema-valid report carrying another `run_id`.
* `test_network_compliance_is_not_claimed_without_enforcement`.

The five pre-existing tests pass in both directions and were not modified.
`test_success_fake_agent` is the load-bearing positive control: an over-strict
first version of the identity check broke it, which is how the `base_commit`
bound above was found rather than shipped.

## Four defects in the verification probe, all found before it was trusted

The probe is the instrument these repairs are judged against, so its own defects
are recorded. Every one is a proxy standing in for the property it names.

1. `ROOT` was `parents[3]`, landing on `oracle/`. Six `PROBE ERROR` lines —
   loud, so cheap to find. Root is now asserted against `AGENTS.md`.
2. R03 guard predicate "inside any `If`/`Try` in the file" — true of nearly
   every statement. Reported **DOES NOT REPRODUCE** for a live defect.
3. Narrowed to "any `If`/`Try` between node and function" — called a broad
   wrapping `try:` a guard. **DOES NOT REPRODUCE** again.
4. **The dangerous one.** Widened to "any node mentioning `report['status']`",
   which counted the *write* as a read, because walking an `Assign` walks its
   target. The probe then reported the **original, defective** code as repaired.

The predicate now reads value positions only — the value side of an assignment,
the test of a branch, the arguments of a call, never a store target — and is
verified **in both directions**:

    original code (git HEAD)  ->  R03 REPRODUCES
    repaired code             ->  R03 DOES NOT REPRODUCE

A one-sided check would have accepted defect 4.

## Still open in this goal

R01, R02, R04 reproduce. R05 and R15 are static-only pending a JVM build.
The mode-1 contract decision is untouched.
