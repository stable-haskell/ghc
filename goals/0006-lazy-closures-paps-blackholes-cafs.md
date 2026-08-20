# Goal 0006 — Implement Lazy Closures, Sharing, PAPs, Black Holes, and CAFs

- **Status:** blocked
- **Mode:** runtime and codegen implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0005
- **Phase:** Phase C — sequential semantics
- **Created:** 2026-08-20

## Context

The vertical slice proves the compiler spine but not Haskell’s evaluation model. This goal introduces the closure forms and state transitions on which the rest of the RTS depends. Incorrect update/black-hole/CAF semantics would contaminate every later concurrency and exception result.

## Objective

Implement call-by-need closure entry, update/sharing, indirections, PAP/undersaturation/oversaturation, recursive/cyclic closure environments, contention-ready black holes, and RTS-owned CAFs with rigorous state-machine tests.

## Hypotheses or required outcomes

- Runtime closure/info/shape hierarchy and generated entry points.
- Updatable/non-updatable thunks, indirections, selector/function thunks as required by the profile.
- PAP representation-aware capture and generic apply paths.
- Black-hole owner/waiter state prepared for later scheduler integration.
- RTS static/CAF registry and evaluation/failure behavior independent of `<clinit>`.
- Laziness/sharing differential corpus.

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

- No full asynchronous exception delivery; Goal 0008.
- No multi-capability scheduler; contention can use deterministic harness/runtime wait abstraction.
- No weak/HRP behavior.
- No call-site performance specialization beyond required correctness.

## Protected surfaces

- Thunk/CAF state-machine contract and VarHandle order table.
- No `<clinit>` evaluation.
- No Java monitor/exception behavior silently exposed as Haskell semantics.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Closure/PAP/thunk/indirection/black-hole/CAF runtime implementation.
- [ ] Generated apply/entry paths with arity/RuntimeRep checking.
- [ ] Thunk and CAF state-machine specification plus transition event diagnostics.
- [ ] Static descriptor/CAF registration and deterministic module loading.
- [ ] Differential cases for sharing, recursive/cyclic data, bottoms, `seq`, partial/over application, black-hole contention, exception-ready update.
- [ ] Memory-order table and deterministic race harness.
- [ ] Forbidden `<clinit>`/unsafe API static checks.

## Implementation sequence

1. Freeze closure kinds, state transitions, field mutability, and memory order before implementation.
2. Implement evaluated values/functions and generic entry/apply.
3. Implement thunk claim/update/indirection and single-thread tests.
4. Implement PAP/oversaturation and representation-aware argument storage.
5. Implement black-hole wait abstraction and deterministic contention races.
6. Implement static/CAF registry and failure/retry policy from the selected profile.
7. Expand differential corpus and inject failures at every transition.
8. Run JMM/concurrency review even before full scheduler integration.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: closure/PAP/apply codegen/runtime paths.
- Writer B: thunk/black-hole/CAF state machines and tests in disjoint runtime paths after interfaces freeze.
- Reviewer: read-only JMM/update/CAF/Java-init audit.
- Governor owns state-machine and memory-order contracts.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Ordinary lazy expressions are evaluated only when entered and results are shared.
- [ ] Repeated force across deterministic contenders evaluates the thunk body once under the specified test harness.
- [ ] PAP undersaturation and oversaturation preserve argument order/representations and match native cases.
- [ ] Recursive/cyclic closure environments and black-hole detection do not overflow the host stack or wedge.
- [ ] Every thunk/black-hole/indirection/CAF transition has positive and injected-failure/race coverage.
- [ ] CAF state and failure behavior survives module loading without using `<clinit>` as evaluation/poisoning.
- [ ] Acquire/release/CAS choices are documented and pass litmus/stress review.
- [ ] At least 100 lazy/application differential source cases pass, including `seq`/bottom classification where safely observable.
- [ ] No unresolved critical/high update, sharing, JMM, apply, or CAF finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Closure/apply unit matrix.
- [ ] 100+ lazy differential cases.
- [ ] State-machine transition/fault injection.
- [ ] Deterministic black-hole contender races.
- [ ] CAF module order/failure/retry.
- [ ] Forbidden API/<clinit> audit.
- [ ] JMM litmus/stress subset.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Correct update recovery requires unimplemented explicit frames; implement the minimum frame substrate explicitly or revise dependency with Goal 0007, never hide state in Java frames.
- Memory-order behavior cannot be justified.
- CAF semantics depend on Java initialization failure/order.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze closure/state/memory-order contract.
2. Add closure/function/constructor entry.
3. Add thunk/update/indirection.
4. Add PAP/oversaturation.
5. Add black-hole wait/race harness.
6. Add CAF registry/failure behavior.
7. Expand differential/JMM tests and review.
8. Completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** pending
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending
