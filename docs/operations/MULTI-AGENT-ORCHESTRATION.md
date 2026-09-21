# Multi-agent orchestration protocol

## 1. Roles

### Governor

The top-level Grok session owns:

- active-goal interpretation;
- accepted ADRs and architecture;
- protected paths and oracle policy;
- decomposition and leases;
- integration order;
- final tests and completion records;
- state transitions;
- remediation decisions.

The governor works on `master`. It may edit any path allowed by the active goal, but should reserve shared contract files for itself.

### Bounded implementer

A fresh write-capable subagent receives one mechanically reviewable slice, one isolated worktree, and a file allowlist. It may add tests and implementation only within that slice. It cannot edit goal criteria, accepted ADRs, protected oracle data, root Nix/Makefile unless explicitly assigned, or shared schemas owned by another slice.

### Oracle/test author

Preferably read-only with respect to implementation paths. It designs or implements tests in a separately owned test subtree, fixtures, differential runners, and independent witnesses. Expected-result changes require governor review and immutable manifests.

### Adversarial reviewer

Read-only. It inspects the integrated commit for semantic gaps, JMM errors, unsafe stack assumptions, test/oracle coupling, FFI lifetime errors, security issues, resource leaks, and scope drift. It reports findings but does not patch during the review pass.

### Researcher

Read-only. It inspects pinned primary sources and repository code, returning a source map with facts/inferences/open questions. It does not make architectural decisions.

## 2. Concurrency limits

Default maximum under accepted **ADR 0014** (operator D9, 2026-09-22):

```text
6 write-capable subagents (file-disjoint work packages)
uncapped read-only reviewer/researcher/drafter agents
3 pre-review readers before a tip is reported READY
1 expensive build/test job (full gate), behind a gate lease
```

Never parallelise across an **unfrozen** interface. Several goals may be active
at once. Module gates may run in parallel; the full gate does not.

The governor must serialize work when:

- files overlap;
- schema/ABI versions are shared or unfrozen;
- one slice consumes another’s uncommitted interface;
- a full GHC/Hadrian, Nix, native-platform, or testsuite job would contend for the same machine budget;
- a path is coordinator-only (`goals/`, `state/`, `docs/adr/`, Makefile, Fiber/Dispatcher/Abi/Info, Spec/Codegen ABI core, JSTG spec/schema).

No delegated subagent may spawn another agent. One level of delegation can be enabled only by an explicit goal amendment with accounting and a hard descendant cap.

## 3. Worktree and branch protocol

For each write slice:

```text
branch:    agent/grok/<goal-id>-<short-slice>
worktree:  .worktrees/<goal-id>-<short-slice>
run log:   .agent-runs/<run-id>/
task:      .agent-runs/<run-id>/task.json
report:    .agent-runs/<run-id>/report.json
```

The governor:

1. creates the worktree from the exact active-goal base commit;
2. writes a task manifest conforming to `schemas/subagent-task.schema.json`;
3. sanitizes the environment;
4. starts the supervised agent;
5. monitors it;
6. freezes the worktree after exit;
7. validates the report schema;
8. inspects all changes and commits;
9. reruns tests;
10. integrates through cherry-pick or manual reconstruction;
11. retains required evidence and deletes disposable worktree state only after acceptance/rejection is recorded.

Subagents do not merge, rebase, push, or change their base.

## 4. File leases

Before concurrent writes, create/update `state/leases.json` with:

```json
{
  "run_id": "...",
  "goal": "0004",
  "branch": "agent/grok/0004-bytecode-emitter",
  "allow": ["backend/src/...", "backend/test/..."],
  "deny": ["goals/", "docs/adr/", "oracle/expected/"],
  "expires_at": "...",
  "status": "active"
}
```

The runner rejects overlapping active write leases. Directory wildcards are normalized before comparison. The governor owns lease conflict resolution.

## 5. Task contract

Every delegated task states:

- goal and base commit;
- role and objective;
- exact allowed and protected paths;
- interfaces treated as immutable;
- required reading;
- non-goals;
- implementation steps or the question to answer;
- tests to add/run;
- acceptance criteria;
- resource/process/network budget;
- expected commits;
- stopping/escalation conditions;
- report schema and required evidence.

“Help with the JVM backend” is invalid. “Implement JSTG `Case` semantic validation in `jstg-validator/src/...`, add the listed positive/negative fixtures, and do not change the schema” is valid.

## 6. Integration protocol

The governor must not merge a delegated branch wholesale without review.

Required sequence:

1. verify branch base and no merge commits;
2. inspect file list and denylist violations;
3. run secret and large-artifact scans;
4. inspect dependency/lockfile changes separately;
5. read every source/test/doc change;
6. compare implementation against task and active goal;
7. run subagent-declared tests in its worktree;
8. run equivalent tests after integration on `master`;
9. run `git diff --check`, linters, verifier/static checks;
10. have the oracle/reviewer inspect architecture-sensitive changes;
11. record accepted, corrected, partially reconstructed, or rejected status.

A subagent’s green output is not evidence that the command actually ran; preserve exact machine-readable exit records.

## 7. Fresh-context review

The adversarial reviewer receives:

- active goal and accepted ADRs;
- base and integrated commits;
- diff and relevant tests;
- no implementation conversation or persuasive summary from the writer;
- a fixed review checklist;
- read-only filesystem access where available.

It classifies findings:

```text
critical  semantic/security corruption or invalid gate
high      likely miscompile/deadlock/lifetime/oracle defect
medium    bounded correctness/maintainability risk
low       cleanup/documentation
question  evidence required; not yet a defect
```

Critical/high findings block completion unless disproven with tests/evidence or covered by a narrow, expiring waiver approved in the goal completion record.

## 8. Failure and retry policy

Classify failures:

- implementation/test failure;
- architecture falsification;
- dependency/source drift;
- environment/tool failure;
- authentication/rate limit/transport failure;
- timeout/no output;
- resource cap;
- sandbox/permission failure;
- agent scope violation;
- incomplete/invalid report.

Only infrastructure failures get one automatic retry, from a fresh context and worktree. Both attempts remain recorded. Scope violations, fabricated tests, oracle edits, secret access, or recursive agent spawning invalidate the slice; no automatic retry until the governor diagnoses the cause.

## 9. Unassisted continuation

The governor may continue to the next goal without operator input only when:

- all criteria pass unchanged;
- there is no critical/high unresolved finding;
- resource use remains within hard caps;
- no new architecture decision is required outside existing ADRs;
- all dependencies are complete and state is consistent.

Otherwise it creates a remediation goal or records a non-recoverable blocker. It never guesses across a safety/semantic boundary to preserve momentum.
