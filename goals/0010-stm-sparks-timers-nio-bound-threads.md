# Goal 0010 — Implement STM, Sparks, Timers, NIO I/O, and Bound Threads

- **Status:** active
- **Mode:** concurrent RTS and IO implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009
- **Phase:** Phase D — concurrent runtime
- **Created:** 2026-08-20

## Context

The scheduler core is insufficient for modern `base`: STM, parallel sparks, timers, I/O waits, and OS-thread-bound Haskell execution introduce additional cancellation, wakeup, reachability, and FFI-facing state.

## Objective

Implement the remaining core concurrency and I/O substrate with explicit state machines, deterministic models, bounded native/platform integration, and no dependence on private GHC event-manager internals.

## Hypotheses or required outcomes

- TVars, transaction logs, validation/commit, retry watch sets, `orElse`, and async cleanup.
- Spark lifecycle and work-stealing deques.
- Timer manager and cancellation.
- NIO/Selector-backed wait/device substrate and encoding adapter boundaries.
- Bound Haskell threads on dedicated platform threads and thread-identity tests.
- Integration with scheduler events, safepoints, and later reachability metadata.

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing documents, this goal, prerequisite completion records, and relevant Git history.
2. Verify every prerequisite goal is complete in `state/goal-state.json` and its final commit/artifact hashes match its completion record.
3. Run `make doctor`, `make review-status`, `make resources`, `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Fill in and commit an interface/path/ownership map for existing relevant code before broad changes.
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses.
7. Mark this goal `active` in a dedicated commit. Do not alter its acceptance criteria after implementation results are visible except through an explicit invalidating revision.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No full high-level Handle/base port; Goal 0013.
- No ordinary C FFI implementation; Goal 0015.
- No private `GHC.Event` compatibility guarantee.
- No performance-first lock-free design without reference correctness.

## Protected surfaces

- STM reference model/expected traces.
- Scheduler/async invariants.
- Native thread identity fixtures.
- No broad network access in tests.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] STM runtime and independent small reference model.
- [ ] Spark/work-stealing structures and accounting.
- [ ] Timer service with deterministic virtual-time test mode.
- [ ] NIO selector/device abstraction and sandboxed pipe/socketpair fixtures.
- [ ] Bound-thread runtime and native thread-ID test helper.
- [ ] Cancellation/exception/close/wakeup/leak corpus.
- [ ] Observability and resource metrics.

## Implementation sequence

1. Freeze STM and I/O wait state machines plus reachability edge metadata.
2. Implement STM in deterministic one-capability mode, including retry/orElse.
3. Integrate async cancellation and multi-capability commit ordering; add stress.
4. Implement sparks and work stealing with deterministic accounting tests.
5. Implement virtual-time timers, then real timers.
6. Implement NIO wait/device abstraction and cancellation/close races.
7. Implement bound threads and native identity helper.
8. Run combined stress, shutdown/leak, and fresh concurrency/IO review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: STM/model/tests.
- Writer B: timers/NIO/bound threads after interfaces freeze; sparks may be a later sequential slice.
- Reviewer: read-only STM serializability, cancellation, selector lifecycle, and thread identity audit.
- Governor owns shared scheduler/reachability interfaces.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] STM commits are atomic/validated under the reference model; retry/orElse/wakeup cases match the selected profile.
- [ ] Async exceptions/cancellation remove retry watches and do not produce stale/double wakeups.
- [ ] Bounded randomized STM schedules preserve invariants and terminate under test budgets.
- [ ] Spark creation/conversion/fizzle accounting and work stealing preserve at-most-once evaluation obligations.
- [ ] Virtual-time timer tests are deterministic; real timer behavior stays within declared tolerances without timing-sensitive flakiness.
- [ ] NIO waits unblock/cancel/close cleanly and do not leak selectors/channels/threads.
- [ ] Bound Haskell actions observe stable native OS-thread identity for the promised scope.
- [ ] All new wait structures expose classified reachability metadata for Goal 0012.
- [ ] No unresolved critical/high serializability, cancellation, I/O lifecycle, thread identity, or JMM finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] STM model/property/stress.
- [ ] retry/orElse/async cleanup.
- [ ] Spark/work-steal deterministic and stress.
- [ ] Virtual/real timer tests.
- [ ] NIO pipe/socketpair wait/cancel/close.
- [ ] Bound native thread ID.
- [ ] Combined shutdown/leak/resource tests.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- STM behavior cannot be reconciled with selected semantics.
- NIO implementation requires private/unportable APIs for the baseline profile.
- Bound-thread identity cannot be maintained.
- Wait structures cannot expose sufficient safe reachability metadata.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze STM/wait/reachability interfaces.
2. Add deterministic STM/reference model.
3. Add multi-capability STM/async stress.
4. Add sparks/work stealing.
5. Add timers.
6. Add NIO device/wait.
7. Add bound threads and combined review.
8. Completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

**Status: REMEDIATION (active).** Prior signing at `e9c52b3f` is **voided** by
`oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`
(4 CRITICAL / 11 HIGH). Re-opened 2026-09-21. Prior text retained below for
audit:

~~Prior claim: Nine of nine criteria met at the signing pin `e9c52b3f`~~
(tree `d239d5f8c2a690e3d687231e71a168da0fb08cc3`). Authoritative evidence is
`oracle/0010/AC-STATUS.md`. The green gate is
`oracle/0010/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).

- **Outcome:** nine of nine criteria met. STM validate/commit/retry/orElse with
  an independent Python reference model; SparkPool work-stealing; virtual/real
  TimerService; NIO pipe waits; BoundThread native tid helper; WaitEdge metadata
  for Goal 0012. `StmCheck` records 182 cases.
- **Prerequisite commits/artifacts verified:** Goal 0009 complete at
  `16f1ebc8` (`oracle/0009/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0010/evidence/2026-09-20-reconciliation-gate/`.
- **Initial active-goal commit:** `daabe52c` "Activate Goal 0010."
- **Final commit:** the commit carrying this record. Signing pin: `e9c52b3f`.
- **Commits:** `71fa7d47` through `e9c52b3f`.
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0010-INTERFACE-MAP.md`,
  `docs/testing/GOAL-0010-FREEZE.md`. Acceptance criteria section
  byte-identical to activation (sha256 prefix `18686a1b774463dc`, heading
  included).
- **Delegated runs, branches, budgets, and integration verdicts:** implemented
  on `master` (prep worktree `jvm-ghc-wt-0010`). No push.
- **Independent reviewer and findings:** tag `review-1334` remains current;
  ready log reports review not due. No open CRITICAL/HIGH against the signing tip.
- **Exact commands and results:** `make ready` inside `nix develop --offline`
  (non-login shell) at `e9c52b3f`: spikes, `make check` (including
  `goal0010-tests`: `test_at_least_one_hundred_twenty_stm_cases` ok),
  review-status, resources. Log cited above.
- **Positive/negative/regression/differential/stress tests:** `StmCheck` 182
  cases; reference model unit test; Goal 0005–0009 suites green in the same
  `make check`.
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at the signing pin.
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  125.7 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** BoundThread initially used a forbidden
  Java interrupt API; fixed before signing (`e9c52b3f`). Earlier ready attempts
  hit unrelated flaky d9c probes under concurrent foreign-tree load.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** no new ADR; FFM/NIO only;
  Loom is not the semantic scheduler (ADR 0004).
- **Target-defined/unsupported behavior introduced:** multi-capability STM
  stress remains one-caller-thread stepping; BlockedIndefinitelyOnSTM delivery
  is Goal 0012.
- **Remaining uncertainty:** Goal 0011 memory substrate; Goal 0012 HRP
  classification over WaitEdge descriptors.
- **Detached clean-checkout result:** signing-pin `make ready` on this working
  tree at `e9c52b3f` with a clean index for tracked paths.
- **Next permitted goal or remediation:** Goal 0011, status `ready`.
