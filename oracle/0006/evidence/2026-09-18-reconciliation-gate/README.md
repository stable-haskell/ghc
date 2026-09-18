<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 reconciliation gate, 2026-09-18

Recorded before activation, at `ea5fd3f9` on `master`, the commit that completed
Goal 0005 (tracked tree clean; pre-existing untracked files under
`agent-scratch/goal-0001/`, `goal-prompts/GOVERNOR-RESUME-2026-09-18.goal` and
`oracle/0003/evidence/2026-09-06-ac10-review-1[345]/` only).

## Step 1 — reading

AGENTS.md, GROK_HANDOFF.md (including its operator additions of 2026-09-16),
ADR 0012 in full (the execution ABI this goal extends, and whose section 7
defers thunks, function values, PAPs, black holes and indirections to this
goal), `docs/architecture/RTS-SEMANTICS.md`, the object model and thunk state
machine of `docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md`
§7, `docs/testing/ORACLE-POLICY.md`, `docs/roadmap/PHASE-GATES.md` gate D, this
goal's file and prompt, Goal 0005's completion record and AC-STATUS, and the
four groundwork documents under `docs/research/` that
`handoff/goal-0006/GROUNDWORK-POINTER.md` names. Those are research drafts and
are read as evidence, not as decisions (AGENTS.md rule 6).

## Step 2 — prerequisite

| Goal | `state/goal-state.json` | completion commit | ancestor of `ea5fd3f9` |
|---|---|---|---|
| 0005 | complete | `a1fe744e` | yes |

Artifact hashes, spot-checked against the prerequisite's own records rather
than read off them. Goal 0005's `make ready` log at its signing pin,
`oracle/0005/evidence/2026-09-18-completion-gate/ready.log`, has the SHA-256
its REPORT states,
`9c7197bacc9f58af8f432a7f39d903ed5669206adfd728073be6d6a1369a99f2`, and
`ready.exit` is 0. Two corpus programs were rebuilt at `ea5fd3f9` with
`scripts/goal0005_determinism.py`'s own `build` and `record`: P12CrossCall at
`-O1` (two JSTG documents, two classes, two link manifests, the JAR) and
P01Char at `-O0`. Each record equals, as a whole object, the clone-0 record of
`oracle/0005/evidence/2026-09-18-determinism/whole-clone0.json`. Control: the
same comparison of P01Char's 2026-09-18 record against its 2026-09-15 record
is false, as it must be, since every JSTG digest moved in between.

## Step 3 — gates from the clean checkout

| Command | Exit | Note |
|---|---|---|
| `make doctor` | 0 | `doctor.log` |
| `make review-status` | 0 | 34 commits since `review-1271`; not due (`review-status.log`) |
| `make resources` | 0 | 687.7 GiB free (`resources.log`) |
| `make ready` | 0 | at `ea5fd3f9`, which runs `make check`; "ready: scaffold gates and spike gates passed"; 27 unittest suites, 2,451 tests, 0 FAIL or ERROR lines; 1,363.29 s wall, 1,293.69 s user, largest single process 1,160,380,416 bytes resident; `ready.log` SHA-256 `b6583a396e7f1facac484b50d211dd4764c7a31fa97c112f9397877a50147678` |

`make ready` was launched detached from the agent harness, inside
`nix develop --impure --offline` with a 7,200 s wall limit; its output and exit
status were written outside the repository and copied here. It ran from
03:53:50Z to 04:16:33Z with no other gate of this repository running. The
Goal 0020/0021 supervisor test did not fail in this run; one clean run is a
sample, not a bound.

"Clean checkout" here is the main tree with a clean tracked state, as in Goal
0005's reconciliation. A fresh clone does not pass the whole gate: Goal 0005's
completion measured `make check-report` 19/21 on a clone of `a1fe744e`, the two
failures being four tests of other goals that read files git does not carry
(`oracle/0005/evidence/2026-09-18-clean-checkout/`). That is an open operator
decision, carried here unchanged.

## Step 4 — periodic review

Not due: 34 of 50. It will fall due inside this goal; it is planned at 45.

## Steps 5–7

The interface map, the freeze and the ADR this goal's memory-order commitments
need (INV-RTS-004) are drafted next and reviewed by fresh read-only rounds
before they are committed. Activation follows in its own commit, after the
operator decisions they raise.

## Incident: the first gate on this record's commit

The first `make check` on the staged tree of the commit that adds this directory
exited 2 in `d9c-attribution-probe-check`:
`test_identity_verification_failure_enriches_exact_proc`
(`tests/provenance/test_d9c_p0_slice2_stable_supervisor.py:4570`,
`False is not true`), Goal 0021's declared mode-1 failure. The staged change
touches only this directory and the manifest, and that test file never names
`oracle/0006`. During that gate the governor ran single-module frontend and
oracle compiles in its scratch directory, so the gate was not run alone. Run
alone on the staged tree afterwards, five times, the test failed twice. That is
a higher isolated rate than the earlier records measured (12 of 12 and 5 of 5
clean alone), on a host whose load and swap were high all day; five runs are a
count, not a rate. The gate was re-run in full with nothing else of the
governor's running. The operator-approved test-ordering repair that Goal 0022's
record names is still not applied, and the tree does not say what it changes;
it is raised with the operator, not guessed.
