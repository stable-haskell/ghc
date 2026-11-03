# Goal 0014 — Implement Template Haskell Worker, Interpreter Services, and GHCi Profile

- **Status:** blocked
- **Mode:** compiler tooling implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0013
- **Phase:** Phase E — compile-time execution
- **Created:** 2026-08-20

## Context

Source compatibility requires compile-time Haskell execution and frontend reification. Because GHC remains the frontend, the safest shape is an isolated JVM worker analogous to iserv, with a versioned protocol and controlled classloader/resource lifecycle.

## Objective

Implement staged JVM compilation/execution for Template Haskell, quasiquotation, annotations, dependent files, typed splices, module finalizers, and a qualified GHCi/incremental loading profile without leaking credentials or stale class state.

## Hypotheses or required outcomes

- Versioned frontend↔JVM worker protocol.
- Compile-time package/code loading and controlled classloader lifecycle.
- Q operations/reification requests served by matching GHC.
- Typed/untyped splices, quotes, quasiquotes, annotations, dependent files, finalizers.
- Native-source/addForeignFile integration through the selected platform profile.
- Incremental hidden/disposable class loading for GHCi statements.
- Worker crash/timeout/restart/reproducibility/security behavior.

## Pre-execution reconciliation gate

- Read current AGENTS, this goal, relevant contracts/source and existing evidence.
  Check the concrete data/interface prerequisites of the selected slice; whole
  prerequisite-goal completion is required for final claims where specified,
  not for independent preparation or implementation that does not consume it.
- Reconcile current owners and changed paths. Preserve pins, independent expected
  results and acceptance meaning. Keep a short existing status note.
- Use the focused check needed for the change. Reuse applicable results and run
  broader relevant checks once on an assembled batch. `make ready` and release
  matrices belong to explicit qualification, not routine BUILD preflight.
- No commit-count review clock, approval packet, compulsory clean-master reset
  or ritual doctor/resources/check suite. Use environment/resource checks when
  there is an actual uncertainty. Preserve user changes and hard resource limits.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No independent GHC reifier/frontend.
- No arbitrary persistent worker state as a semantic promise.
- No debugger feature parity unless explicitly accepted.
- No secret/network access for splice code beyond declared sandbox capabilities.

## Protected surfaces

- Frontend reification/expected TH outputs.
- Worker protocol version and sandbox policy.
- Classloader/profile manifests.
- No implementation slice may weaken splice resource/security limits.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] TH/iserv-like protocol schemas and frontend bridge.
- [ ] JVM compile-time worker with classloader isolation, cancellation, heartbeat, and sanitized environment.
- [ ] TH runtime/Q operation support for selected profile.
- [ ] Compile-time native artifact staging through Goal 0015 interface where available; otherwise precise profile diagnostics.
- [ ] TH corpus from simple quotes through typed splices/reification/annotations/finalizers/dependent files.
- [ ] GHCi statement compiler/loader and basic interaction tests.
- [ ] Worker lifecycle/soak/security/reproduction diagnostics.

## Implementation sequence

1. Freeze protocol, staging dependency graph, sandbox, and lifecycle contract.
2. Implement deterministic fake worker and protocol tests.
3. Implement JVM worker process/classloader loading and basic splice execution.
4. Add reification/Q requests and staged dependency handling.
5. Add typed splices, annotations, finalizers, dependent files, quasiquotes.
6. Integrate native-source path only through explicit platform profile.
7. Implement basic GHCi hidden/disposable class loading and symbol state.
8. Run crash/restart/soak/metaspace/security and fresh tooling review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: protocol/fake worker/frontend bridge.
- Writer B: JVM worker/classloader/Q runtime after protocol freeze.
- Later slice: GHCi loader.
- Reviewer: read-only staging correctness, classloader leak, credential, and protocol audit.
- Governor owns protocol and sandbox.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Worker protocol is versioned, schema-validated, cancellable, and rejects profile mismatches.
- [ ] Representative untyped/typed splices, reification, quasiquotes, annotations, dependent files, and finalizers compile and match native expected behavior.
- [ ] Each test can run in a fresh worker; controlled reuse cannot leak declarations/class state across isolation boundaries.
- [ ] Worker crash/hang triggers bounded restart/failure without corrupting compiler state or leaving processes.
- [ ] Splice code receives no provider/SSH/cloud/package credentials and obeys filesystem/network/resource policy.
- [ ] Native-source requests either use the selected native profile reproducibly or fail with a precise capability diagnostic.
- [ ] Basic GHCi statements can define/use values across the intended session and unload disposable sessions without unbounded metaspace growth.
- [ ] At least 100 TH and 50 GHCi/incremental cases pass.
- [ ] No unresolved critical/high staging, reification, classloader, security, or lifecycle finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Protocol/fake worker.
- [ ] 100+ TH cases.
- [ ] 50+ GHCi/incremental cases.
- [ ] Crash/hang/restart/cancel.
- [ ] Classloader/metaspace soak.
- [ ] Credential/network/filesystem negatives.
- [ ] Profile mismatch/native-source behavior.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Required reification cannot be served without unversioned private state leakage.
- Worker isolation cannot prevent credential/class state leakage.
- Staged code cannot link to the runtime/profile reproducibly.
- Classloader lifecycle grows unbounded under bounded soak.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze worker protocol/sandbox.
2. Add fake worker/frontend bridge.
3. Add JVM worker/basic splices.
4. Add reification/Q/staging.
5. Add typed/annotation/finalizer/dependent-file corpus.
6. Add native-source profile integration.
7. Add GHCi loader/soak/security.
8. Review and completion.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slice: BCO interpreter with `whereFrom#`/`unpackClosure#` and `Compact#` regions (`c82e833d9`)
- **Prerequisite commits/artifacts verified:** `c82e833d9`; artifacts `jvm/rts/src/ghcjvm/rts/Bco.java`, `WhereFromOps.java`, `UnpackClosureOps.java`, `CompactRegionOps.java`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `c82e833d9` (Phase 23 BCO interpreter, `whereFrom#`/`unpackClosure#`, `Compact#` regions)
- **Interfaces and protected paths reconciled:** BCO interpreter + inspection surface; no JSTG/RTS semantic change to pass
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; BCO/reflection qualification at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none in this turn
- **Remaining uncertainty:** TH worker/GHCi profile work beyond the BCO slice stays scheduled
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** TH worker and interpreter services on the admitted BCO surface
