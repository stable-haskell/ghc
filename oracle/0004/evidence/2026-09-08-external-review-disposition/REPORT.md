<!-- SPDX-License-Identifier: Apache-2.0 -->
# External (Codex) codebase review — governor disposition

Catalogue: `docs/research/CODEBASE-REVIEW-2026-09-08.md` (43,768 bytes,
verified present). Evidence: `.agent-runs/codebase-review-2026-09-08/`.
Three isolated reviewers examined `f053b323`, with an addendum covering
`664f2b93` and `e000a8b7`.

Scoped to `f053b323`; HEAD has since moved. Each item is dispositioned
against the **current** tree, not against the commit reviewed. Nothing here
treats the catalogue as authority — each finding is re-checked or explicitly
marked not re-checked.

**Being outside Goal 0004's writer slice is not a disposition.** Every HIGH
gets an owner and a state, because repository-level completion is not safe
merely because a defect sits in another goal's code.

## The two that land in Goal 0004 — both repaired with controls

**R18 (gate evidence): `test_open_copy_leaks_a_planted_aws_secret` failed at
`env-count=45`.** Confirmed: the assertion was `assertGreaterEqual(n, 50)` —
a property of the developer's shell. It passed at ~170 names here and failed
for the reviewer under a sanitized environment. A gate whose result depends
on the ambient shell is not a gate.

Repaired by measurement, not by a new constant. Parent → child, three sizes:
`ambient 172→172 (delta 0)`, `minimal 5→6 (−1)`, `tiny 3→4 (−1)`. The child
never sees fewer names than the parent passed; a minimal environment gains
one the JVM supplies. The relation asserted is `child >= parent`, over two
explicitly constructed environments, with both arms — canary leaked
unfiltered, canary absent through `_child_env()`. An intermediate draft used
`len(env) - 2`; that tolerance was a guess and was removed after the delta
was actually measured.

**Clean loader soak defines but never executes.** Confirmed: `if (leak)`
guarded the invocation, so the clean arm measured reclamation after
*definition only* — weaker than the property AC8 claims.

Moving the invoke was **not sufficient**, and the external monitor was right
to say so: with an all-zero `Bank` the result is 0, so a skipped call is
indistinguishable from a call. The clean arm now runs the corpus `+#` over
non-zero inputs (7, 5) and accumulates; `invoked=N` and `witness=N*12` are
asserted. Mutation control: skipping the clean-arm invocation gives exactly
one failure, `'0' != '20'`, with the leak control and the reclamation test
still passing.

Three integration errors in the first draft were caught by the monitor and
fixed: a wrong `_soak` signature, `setLong(1)` on a fixture where
`PlantLeak` declares `SLOTS=1` (which threw before invocation and destroyed
the leak control), and `@SuppressWarnings("unchecked")` detaching from
`main` because constants were inserted between annotation and method. All
three tests now pass together.

## All seven, with owner and state — not dismissal

The table below lists **all seven** catalogue HIGHs. **All seven remain
OPEN.**

The two items repaired above are NOT among them: R18 (the ambient
`env-count` threshold) and the clean-arm soak finding are **MEDIUM**, and an
earlier draft of this heading said the seven "include the two already
repaired", which conflated the two severities. Repairing two MEDIUMs moves
no HIGH. An earlier heading also said "the five outside Goal 0004" over a
seven-row table; that was a miscount, not a scoping decision.

| id | area | owner | state |
|---|---|---|---|
| R01 | `agent_supervisor` reports success while a same-PGID child lives; `process_group_alive` checks only the leader | Goal 0000/0020 infrastructure | **OPEN, not re-checked here.** Independently reproduced by the reviewer. Affects the supervision this session's own delegation relies on |
| R02 | `sanitize_env` retains `NIX_CONFIG`, `NIX_TOKEN`, `LC_TOKEN`; `NIX_CONFIG` survives extra deny patterns | infrastructure | **OPEN, not re-checked.** Same defect class as this goal's F7: a denylist, not an allowlist. Goal 0004's own child env is an allowlist and is unaffected |
| R03 | `run_agent.run_once` overwrites a failed report with `completed` on exit 0 | infrastructure | **OPEN, not re-checked.** A delegate's failure could be recorded as success — which matters to every goal that delegates |
| R04 | legacy `build_native_ghc.sh` blocks in readline before checking its wall cap | Goal 0020 legacy route | **OPEN, not re-checked** |
| R08 | `run_agent` never enforces `network_policy`, yet `default_report` asserts `network_compliant=true` | infrastructure | **OPEN, not re-checked.** An assertion with no check behind it |
| R05 | `DeadlockPass` clears weak records before following wait-resource edges | Goal 0001 spike (complete) | **OPEN against a completed goal.** If sound, Goal 0001's deadlock joint rests on an instrument that mis-models delayed clearing. Reopening a completed goal's verdict is an operator decision |
| R15 | STACK-004 loses closure provenance through `Object identity(Object)` | Goal 0001 spike (complete) | **OPEN, same class as R05.** The reviewer states plainly this is a spike-instrument defect, not evidence of a backend safe-point violation |

R01, R03 and R08 share a shape worth naming: **a supervision and reporting
path can report success it did not verify.**

The scope of that claim needs care, and an earlier draft of this file
overreached. R03 is a finding about `run_agent.run_once` specifically. It
does **not** establish that Goal 0004's evidence was produced through that
runner. This session's delegation ran through a `tmux` pane driving the grok
CLI and through in-process subagents, and neither has been checked against
R03's call path. Whether any Goal 0004 evidence inherits R03 is an open
question requiring its own provenance check of those two routes — not a
conclusion, and not something to assert because the shape is suggestive.

What is fair to say without further work: any result this project accepted on
the strength of "the runner reported completed" is worth re-deriving from the
artifact rather than the report, and that principle already governs how
delegated work was integrated here — every delegate's gate was re-run in the
main checkout.

## Other observations

`swapTup` factory preserves `(0,1)` where the protected Haskell swaps
`(b,a)` — corpus fidelity, Goal 0004, **not re-checked, open**. Nested
`attachBound`/`detachBound` loses the outer FFI attachment — Goal 0001/0015.
Combined module constant-pool budget unchecked — already declared BOUND in
this goal's records, and the catalogue agrees it is declared rather than
undeclared.

**The ~3/N critique is accepted.** The catalogue notes that `~3/N` for
enumerated forms and review sweeps lacks a sampling model. That is correct:
the rule of three assumes independent draws from a fixed distribution, and an
enumerated fixture set is neither. Where this goal's records say `~3/N` over
enumerated forms, the honest statement is "N cases, chosen by construction,
all passed" — a coverage claim, not a rate bound. The N=20 determinism and
soak figures are closer to a sampling claim but vary only the dimensions
named. This wording is not corrected retroactively in every record; it is
recorded here and applies to the completion record.

## R20 — the stopping rule

The catalogue observes that unchanged-code reviews cannot count toward two
clean rounds, so progress requires changes, and that the rule must not
override unresolved critical/high findings or evidence requirements. Both are
correct readings and neither is a defect in the rule as written: clause 1
requires each round to cover the commits since the previous round, and clause
2 requires every MEDIUM closed or declared. A round with nothing to review is
not a clean round; it is not a round.
