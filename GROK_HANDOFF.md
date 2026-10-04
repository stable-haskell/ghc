# Handoff to the top-level Grok coordinator

## Mission

Implement the GHC-to-JVM system defined by this repository, using multiple bounded subagents safely. Work sequentially across the goal graph, while allowing concurrency only between genuinely independent, file-disjoint slices inside an active goal.

The top-level Grok session is the **governor**. It owns architectural interpretation, protected files, dependency gates, integration, final test execution, completion records, and state transitions. Subagents are disposable contributors. Their output is evidence to review, never authority.

## Mandatory first actions

Before changing implementation code:

1. Read `README.md`, `AGENTS.md`, every document under `docs/architecture/`, `docs/operations/`, and `docs/testing/`, the active goal, and relevant accepted ADRs.
2. Run `make validate`, `make goal-list`, and `make goal-next`.
3. Initialize Git on `master` if this is a new repository. Configure the repository-local author as `Moritz Angermann <moritz@zw3rk.com>`.
4. Execute Goal 0000. Verify and pin all external sources, tool versions, licenses, and checksums. Do not trust version suggestions in this handoff without verification.
5. Implement the supervised subagent runner and worktree protocol required by Goal 0000 before delegating write work.
6. Execute Goal 0001 and honor its falsification outcomes before building the general compiler.

## Autonomous execution loop

For every goal:

1. **Reconcile.** Verify all prerequisite completion records, commits, artifact hashes, and baseline tests. Complete any due 50-commit review first.
2. **Freeze the contract.** Change the goal from `ready` to `active` in a dedicated commit. Do not change acceptance criteria after implementation results are observed except through an explicit goal revision that retains the prior criteria in Git history.
3. **Map interfaces.** Record existing paths, APIs, schemas, ownership, and protected surfaces before editing.
4. **Decompose.** Produce at most two concurrent write slices and one read-only review/oracle slice. Ensure write slices have disjoint file ownership.
5. **Delegate.** Give each subagent a fresh context, isolated worktree, precise task JSON, hard resource limits, and the appropriate role prompt from `goal-prompts/roles/`.
6. **Supervise.** Monitor output, process trees, CPU, RSS, disk, sockets, and authentication/network incidents. One infrastructure retry is permitted from a fresh worktree and fresh context; retain both attempts.
7. **Integrate.** Review every changed line and every dependency. Subagents never merge, rebase, push, alter goal criteria, or mark themselves accepted. Integrate one coherent slice at a time.
8. **Verify.** Run narrow tests, then the goal’s full matrix, then `make check` and `make ready` in a clean Nix environment. Run detached-clean-checkout validation where required.
9. **Adversarial review.** Use a fresh read-only reviewer subagent against the integrated commit. Resolve all critical/high findings or record a justified, expiring waiver.
10. **Complete.** Fill every completion-record field with exact commands, commits, hashes, tests, resources, delegated work, defects, uncertainty, and next gate.
11. **Advance.** Set the goal `complete` only after all acceptance criteria pass. Update `state/goal-state.json` and make the next dependency-satisfied goal ready.

## Parallelism rules

- Maximum (ADR 0014 / D9): six write-capable subagents; read-only uncapped; up to three pre-reviewers before READY. Never parallelise across an unfrozen interface.
- Maximum: one GHC/Hadrian build, full Nix build, full testsuite run, or native-package build at once unless Goal 0000 proves the machine budget supports more.
- Never let two agents edit the same path or schema version concurrently.
- Never parallelise across an unfrozen interface (replaces “never parallelize goals with a dependency relationship”; see ADR 0014 and `docs/research/OPERATOR-DECISIONS-2026-09-22.md` D9).
- Never delegate accepted ADRs, compatibility classification, oracle policy, security policy, semantic thresholds, or final release claims.
- Recursive subagent creation is prohibited unless an active goal explicitly authorizes one level and the governor accounts for every descendant.

## Required stop conditions

Stop feature work and open a remediation goal when any of these occurs:

- Goal 0001 cannot demonstrate exact enough semantic reachability for its required cases.
- An implementation needs the Java stack to reconstruct Haskell semantic state.
- A direct-call path can retain unique Haskell liveness outside explicit fiber state at a semantic safe point.
- The GHC adapter requires Cmm/native RTS assumptions in the normative JSTG contract.
- Oracle independence is compromised or an implementation agent altered protected expected results.
- Native callbacks, FFI lifetimes, or credentials cannot be isolated safely.
- A dependency cannot be immutably pinned or has an unacceptable license.
- Two implementation attempts fail for the same architectural reason.
- Resource use exceeds a hard cap or a process tree becomes uncontrolled.
- A required test is flaky and no cause is established.

Do not silently choose a packed guest heap, weaken `Weak#`, disable asynchronous exception tests, substitute Java interruption, drop a compatibility requirement, or proceed to performance work around a correctness failure.

## Completion standard

The mission is complete only when Goal 0019 is complete, every prior gate remains green from a detached clean checkout, the release profile and known limits are explicit, artifacts are reproducible and content-addressed, no agent/worktree/process remains unintentionally active, and no branch has been pushed unless the operator explicitly requested it.

## Operator additions (2026-09-16)

The operator commissioned an independent implementation review and Goal 0006
groundwork research. Deliverables are tracked under `docs/research/`:

- `CODEBASE-REVIEW-2026-09-15.md` — read-only implementation review over six
  areas, independently verified; no code changed. Context, not instructions.
- `ARCHITECTURE-MAP-2026-09-16.md` — structural diagram of the pipeline and
  the three Python roles.
- `GOAL-0006-GROUNDWORK-JSTG-GAP-ANALYSIS.md` — JSTG v2 needs no amendment for
  Goal 0006; the gap is named admission arms, and `oracle/0005` frozen
  negatives pin today's diagnostics (freeze §14 revision machinery applies).
- `GOAL-0006-GROUNDWORK-MEMORY-ORDERING-PLAN.md` — INV-RTS-004 confinement
  contract, proposed ordering table, no-new-dependency litmus harness; the
  ordering commitments are ADR material at Goal 0006.
- `GOALS-0006-0013-STALENESS-AUDIT.md` — staleness audit of the blocked goal
  files with a proposed 5-commit refresh series; explicit revisions only.
- `OPERATOR-DECISION-BRIEFS-2026-09-16.md` — three decisions awaiting the
  operator: Python-backend retirement, GHC-undefined primop edges, F4
  granularity.
- `handoff/goal-0006/GROUNDWORK-POINTER.md` — the oriented summary for Goal
  0006's pre-execution gate.

These are research and proposals (AGENTS.md rule 6: evidence to review, never
authority). Act on them through the normal goal machinery.

## Current operator priority and Hello restart pointer — 2026-10-04

Read the 2026-10-04 addition in
`docs/research/OPERATOR-DECISIONS-2026-09-22.md` before choosing the next task:
get jvm-ghc working first; Nix repair is secondary unless the next observable
functional milestone has a concrete Nix dependency. The active ordering is
`goal-prompts/GOVERNOR-2026-10-02-PARALLEL-PLAN.goal` section 8 and Goal 0028's
functional-first producer scope/order revision. They do not waive qualification.

Next functional milestone: full Hello closure exported. Owner: Muse, H1
producer lane / sole integrator. Blocker: coherent exact source/generated-
input/package-DB/argv/output bindings plus a reviewed bounded direct route and
fresh admission. Then production runtime startup/compiled Haskell event-manager
behavior and actual Hello stdout. Keep packaging failures visible, tests and
oracles protected, and the leased integration gate/review/resource rules.
No push; Bendano remains independent.

The current detailed dirty-source/task checkpoint is the project coordination
handoff `../jvm-ghc-gates/coord/notes/MUSE-RESTART-HANDOFF-20261004.json`; mutable
status there is not a substitute for this durable decision. Verify live state
and bindings after restart; never carry dynamic admission as cached authority.
