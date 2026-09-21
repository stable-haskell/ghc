# Goal 0006 — Implement Lazy Closures, Sharing, PAPs, Black Holes, and CAFs

- **Status:** complete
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

> **Evidence owed (D1 / 2026-09-22):** AC4 blackhole parking and update-frame behaviour must be re-proven under Goal 0023 Option-4 ownership + one-lock. Differential evidence for blackhole/update primops is owed to Goal 0024. Prior signing remains historically complete; this owed re-proof does not reopen 0006 until contradictory evidence appears.

**Status: complete.** Nine of nine criteria met at the signing pin `184075da`
(tree `7ee1261507cfcca3505db3c12c0ed4b821ca1a7d`). Authoritative evidence is
`oracle/0006/AC-STATUS.md`. The green gate is
`oracle/0006/evidence/2026-09-19-completion-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).

- **Outcome:** nine of nine criteria met. Sharing, single evaluation under
  contenders, PAP under/oversaturation, black-hole parking, CAF cells without
  `<clinit>`, ADR 0013 litmus L1–L5, and 102 differential programs are cited
  in `oracle/0006/AC-STATUS.md`.
- **Prerequisite commits/artifacts verified:** Goal 0005 complete at
  `a1fe744e` (`oracle/0005/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0006/evidence/2026-09-18-reconciliation-gate/`.
- **Initial active-goal commit:** `c57a339d` "Activate Goal 0006."
- **Final commit:** the commit carrying this record. Signing pin: `184075da`.
- **Commits:** `c57a339d` through `184075da`.
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0006-INTERFACE-MAP.md`,
  `docs/testing/GOAL-0006-FREEZE.md`, ADR 0013. Goal 0005 freeze §14
  Revisions 3–4 moved N01/N02; pin `91527fbc78717045`.
- **Delegated runs, branches, budgets, and integration verdicts:** thunk and
  PAP slices integrated onto `master` after worktree gates; corpus differential
  `GATE_DONE exit=0` before integration. No push.
- **Independent reviewer and findings:** periodic review
  `oracle/0006/evidence/2026-09-19-periodic-review-af4fa09e/` (0 CRITICAL,
  6 HIGH, not fit to tag). Repair re-review
  `oracle/0006/evidence/2026-09-19-periodic-review-eb73bde1/`. HIGHs closed
  before the green `make check` at tree `4ec7f93a`. Tag `review-1334`.
- **Exact commands and results:** `make ready` inside `nix develop --offline`
  (non-login shell) at `184075da`: spikes, `make check` (including
  `goal0006-tests`: 102 programs, `Ran 2 tests in 169.345s`, OK), review-status
  (1 commit since `review-1334`, not due), resources. Log cited above.
- **Positive/negative/regression/differential/stress tests:** SelfCheck 41
  lines; litmus L1–L5 including concurrent L3 and L5 `<clinit>` plant;
  `tests/goal0006/test_corpus_differential.py`; Goal 0005 corpus and e2e still
  green in the same `make check`.
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at the signing pin (9431 files after the preceding re-pin).
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  672.5 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** first `make ready` used a login shell
  and resolved `clang` to `/usr/bin/clang` (FFI artifact mismatch). Rerun with
  non-login `bash -c` passed. One `d9c-attribution-probe-check` failure
  (`test_identity_verification_failure_enriches_exact_proc`) on an earlier
  `make check` of the same tree passed on retry and in the green ready gate.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** ADR 0013 accepted (operator
  D1, 2026-09-18). No new dependency.
- **Target-defined/unsupported behavior introduced:** non-tail oversaturated
  calls of local known functions still fail closed at codegen. A bottom CAF
  is present and reachable from a dead `case` branch (`L01Bottom01`) and is
  not entered on the success path. CAF evaluation failure is black-hole park,
  not a separate poison/retry state.
- **Remaining uncertainty:** selector-thunk shortening (ADR 0013 L6) is
  optional and not separately implemented. Multi-capability scheduling is
  Goal 0009. Full segmented-stack productionization of UPDATE/APPLY is
  Goal 0007.
- **Detached clean-checkout result:** not re-run; the signing-pin `make ready`
  was on this working tree at `184075da` with a clean index.
- **Next permitted goal or remediation:** Goal 0007, status `ready`.
