# Goal 0005 — Compile a Strict, Prelude-Light Haskell Subset End to End

- **Status:** active
- **Mode:** vertical-slice implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0002, Goal 0003, Goal 0004, Goal 0021, Goal 0022
- **Phase:** Phase B — compiler spine
- **Created:** 2026-08-20

## Context

The pipeline pieces must be joined before the runtime grows. A deliberately strict, prelude-light corpus can validate source→GHC→JSTG→JVM lowering, linking, primitive results, and diagnostics without hiding failures behind a full lazy runtime or boot-library port.

Dependency revision, 2026-09-14: Goal 0022 was inserted before this goal. JSTG v1 carries no program bodies and the Goal 0004 backend has no call, frame or status, so Goal 0022 builds the JSTG v2 frontend and the dispatcher kernel (ADRs 0010–0012) that this goal widens. The acceptance criteria below are unchanged.

Carried from Goal 0022, operator decision 2026-09-14 (finding R2 of the periodic review at `c6d5c74d`): at `-O1` GHC's worker/wrapper removed the cross-module constructor from Goal 0022's S08, so that corpus exercises a constructor from another module only at `-O0`. This goal's positive corpus must include at least one program whose reachable code, at `-O0` and at `-O1`, builds and matches a constructor defined in another module, shown from the frontend's JSTG v2 documents before the corpus freezes. This adds a corpus requirement under the existing cross-module criterion; it does not change the acceptance criteria.

## Objective

Compile and execute a bounded source subset from actual Haskell through the pinned GHC frontend and JVM backend, with differential native results, deterministic artifacts, and precise rejection of unsupported lazy/runtime forms.

## Hypotheses or required outcomes

- End-to-end driver and launcher.
- Source fixtures using concrete unboxed/strict representations, functions, constructors, cases, local loops/SCCs, and selected pure primops.
- Known saturated calls, self recursion loops, flattened multiple results, and cross-module linking.
- Unsupported closure/effect forms diagnosed rather than miscompiled.
- Differential runner and minimized reproduction bundles.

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

- No general thunk entry, PAPs, exceptions, IO manager, concurrency, weak pointers, TH, FFI, or full `base`.
- No performance optimization beyond loop lowering required for host-stack safety.
- No support percentage claim.

## Protected surfaces

- Native-GHC expected results/normalizers.
- JSTG/RTS ABI and profile manifests.
- Unsupported-feature list cannot be reduced without tests.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] `ghc-jvm` end-to-end compile command and deterministic module/JAR output.
- [ ] Preludeless/minimal-source harness and launcher invocation protocol.
- [ ] Strict lowering for literals, constructor values, case, let/rec, self/local SCC loops, known calls, selected integer/word/float/double/char operations, and flattened returns.
- [ ] At least 60 positive source cases across modules and representations.
- [ ] At least 30 negative cases for unsupported/invalid/profile/link behavior.
- [ ] Native/JVM differential runner with protected normalizers.
- [ ] Reproduction bundle command and CI target.

## Implementation sequence

1. Freeze the allowed subset and expected unsupported diagnostics before adding lowering.
2. Join adapter, validator, backend, runtime launcher, and profile manifests in one Make target.
3. Add source cases incrementally by feature; preserve native/JVM raw outputs.
4. Implement self/local SCC loops and multiple-result consumption without generic thunk/apply.
5. Add cross-module/package-unit linking cases.
6. Add deliberate unsupported lazy/PAP/effect forms and ensure clear compile-time rejection.
7. Run deterministic clean builds and adversarial review for accidental Java-stack dependency.
8. Complete vertical-slice evidence before Goal 0006.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: source corpus/differential harness in oracle-owned public paths.
- Writer B: disjoint lowering feature group after governor freezes allowed subset.
- Reviewer: read-only end-to-end trace and unsupported-form audit.
- Governor owns integration and expected-result normalizer.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] At least 60 positive source cases compile with pinned GHC, emit validated JSTG, pass verifier, and match native normalized results.
- [ ] At least 30 negative/unsupported cases fail at the correct phase with stable diagnostics and no partial executable artifact.
- [ ] Self and local SCC recursion exceed normal Java stack depth without `StackOverflowError`.
- [ ] Flattened unboxed tuple/sum-style results are consumed without allocating a composite Haskell tuple solely for the ABI.
- [ ] Cross-module symbols and profile manifests link reproducibly.
- [ ] Repeated detached builds produce identical JSTG/class/JAR hashes.
- [ ] No general lazy semantics is accidentally approximated; unsupported thunk/PAP forms are explicit.
- [ ] Generated programs run in the bounded sandbox and cleanup succeeds after crash/timeout cases.
- [ ] No unresolved critical/high end-to-end, oracle, verifier, or stack finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] 60+ positive differential source cases.
- [ ] 30+ negative/unsupported diagnostics.
- [ ] Deep loop/recursion stress.
- [ ] Cross-module/profile/link cases.
- [ ] Determinism and detached build.
- [ ] Sandbox crash/timeout cleanup.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- The strict subset still requires unimplemented general thunk semantics; narrow explicitly or move required minimum into Goal 0006 through revision.
- Native/JVM comparison cannot be normalized without hiding semantic output.
- End-to-end driver bypasses validated JSTG or verifier.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze strict subset/corpus contract.
2. Join end-to-end driver/launcher.
3. Add first primitive/function/case cases.
4. Add loops/multiple results/cross-module linking.
5. Add negative/unsupported and sandbox cases.
6. Add determinism/reproduction tooling.
7. Review and completion record.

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
