# Goal 0015 — Implement Ordinary C FFI and Native Platform Profiles

- **Status:** blocked
- **Mode:** native interoperability implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0013
- **Phase:** Phase E — native ecosystem
- **Created:** 2026-08-20

## Context

The selected JDK profile provides standard foreign-function and memory facilities. Supporting ordinary C ABI calls substantially reduces package shims, but introduces native artifact, callback, owner/root, scheduler, bound-thread, layout, and supply-chain obligations.

## Objective

Implement profile-versioned ordinary C FFI downcalls/upcalls, dynamic/wrapper/export forms, CAPI shims, native memory/layouts, callbacks, stable roots, safe/unsafe/interruptible scheduling, and reproducible per-platform native artifacts.

## Hypotheses or required outcomes

- FFI declaration lowering and ABI layout generator.
- Downcall/dynamic call/upcall wrapper support.
- CAPI generated shim pipeline.
- Foreign export/native launcher bridge.
- Native callback thread attachment and bound-thread behavior.
- Safe/unsafe/interruptible scheduler integration and root/lifetime frames.
- Per-platform profile/manifests and fail-closed private-RTS/Cmm classification.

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

- No private GHC RTS ABI, `StgClosure *`, handwritten Cmm, `foreign import prim`, or assembly compatibility.
- No arbitrary native library loading from user-writable unverified paths.
- No JNI/Unsafe unless a new ADR proves standard FFM insufficient.

## Protected surfaces

- Native ABI oracle libraries/expected layouts.
- Source/profile/library allowlist.
- FFI lifetime and scheduler classification.
- No credentials or unrestricted host paths in native test processes.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] FFI lowering/runtime layer and versioned platform descriptors.
- [ ] Generated C shim compiler for CAPI and export bootstrap.
- [ ] Controlled native ABI test libraries built in Nix.
- [ ] Root/lifetime owner scopes, stable pointer callbacks, callback attachment/detachment.
- [ ] Safe/unsafe/interruptible and bound-thread scheduler transitions.
- [ ] Layout/struct/union/function-pointer/error/errno policies.
- [ ] Native artifact packaging, hashes, licenses, loader allowlist, and security tests.
- [ ] Scanner/diagnostics for private RTS/Cmm/prim/assembly boundaries.

## Implementation sequence

1. Freeze supported ABI types/calling conventions/profiles and negative boundary list.
2. Implement scalar/layout downcalls with controlled test library.
3. Add native memory owner scopes and pointer lifetime negatives.
4. Add dynamic calls and upcall wrappers, then reentrant/foreign-thread callbacks.
5. Integrate scheduler safe/unsafe/interruptible and bound-thread transitions.
6. Implement CAPI shim generation and reproducible native builds.
7. Implement foreign export/native launcher bridge.
8. Add package/scanner diagnostics and multi-platform qualification available to the environment.
9. Run native security/JMM/lifetime adversarial review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: FFI declaration/layout/downcall pipeline.
- Writer B: callbacks/root/lifetime/scheduler integration after ABI freeze.
- Later slice: CAPI/export/native packaging.
- Oracle/reviewer: read-only C ABI/layout/lifetime/security audit.
- Governor owns supported ABI/profile/allowlist and boundary classifications.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Supported scalar/layout downcalls match native C oracle values and memory layouts.
- [ ] Dynamic calls/upcall wrappers handle normal, reentrant, and foreign-native-thread callbacks with correct RTS attachment and roots.
- [ ] Use-after-close, callback-after-scope, wrong layout/alignment, stale stable pointer, and unallowlisted library cases fail safely.
- [ ] Safe calls release scheduler capacity as designed; unsafe calls retain it; interruptible behavior is explicitly tested/classified per platform.
- [ ] Bound-thread native identity remains stable where required.
- [ ] CAPI shims and foreign-export launchers build reproducibly with content-addressed native artifacts.
- [ ] Private RTS/Cmm/foreign-prim/assembly cases fail with precise port-required diagnostics.
- [ ] No JNI/Unsafe/private JVM dependency is introduced without ADR.
- [ ] At least two selected native platform profiles pass where infrastructure exists; unavailable platforms remain unclaimed, not simulated.
- [ ] No unresolved critical/high native crash, lifetime, root, scheduler, ABI, loader, or supply-chain finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Controlled C ABI scalar/layout corpus.
- [ ] Dynamic/upcall/reentrant/foreign-thread callbacks.
- [ ] Safe/unsafe/interruptible/bound-thread scheduler.
- [ ] Pointer/segment/stable-root lifetime negatives.
- [ ] CAPI/export build/reproducibility.
- [ ] Library allowlist/security.
- [ ] Private RTS/Cmm boundary scanner.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Standard FFM cannot express required ordinary ABI behavior for the selected profile.
- Callbacks cannot attach/register roots safely.
- Scheduler semantics require killing arbitrary native calls beyond the platform contract.
- Native artifacts cannot be pinned/reproduced/licensed.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze ABI/platform/boundary contract.
2. Add downcall/layout/native fixtures.
3. Add owner scopes/lifetime negatives.
4. Add dynamic/upcall/callback attachment.
5. Add scheduler/bound-thread behavior.
6. Add CAPI/export shims.
7. Add packaging/scanner/multi-platform tests.
8. Review and completion.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slice: 52-row `FFIAdmissionCheck` wiring (`4a607e004`)
- **Prerequisite commits/artifacts verified:** `4a607e004`; artifacts `jvm/compiler/test/ghcjvm/compiler/FFIAdmissionCheck.java`, `docs/release/RELEASE-MANIFEST.json` platform profiles
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `4a607e004` (Phase 22 52-row `FFIAdmissionCheck` wiring)
- **Interfaces and protected paths reconciled:** INV-FFI-001/002/003; FFM-only native path; private RTS headers never treated as ordinary C FFI
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; FFI admission qualification at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none; FFM path per INV-FFI-001, ordinary C FFI per INV-FFI-002
- **Remaining uncertainty:** full native platform qualification stays scheduled
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** native profile qualification on the admitted FFI surface
