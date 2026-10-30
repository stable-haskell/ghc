# Goal 0019 — Produce a Reproducible Release and Prove the Version-Adapter Maintenance Model

- **Status:** blocked
- **Mode:** release and maintenance qualification
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0018
- **Phase:** Phase F — release/upstreaming
- **Created:** 2026-08-20

## Context

A one-revision prototype would repeat the ecosystem-drift failure mode. The final goal must package the qualified profile reproducibly, document exact limits, establish upstream boundaries, and perform a controlled adapter drill against the next selected GHC release without destabilizing the release profile.

## Objective

Create reproducible source/binary/native/profile artifacts for the qualified release, publish machine-generated documentation and known limits, upstream or isolate patches, and demonstrate that a second GHC-version adapter can be assessed/implemented through JSTG without rewriting the backend/RTS.

## Hypotheses or required outcomes

- Reproducible release source/JAR/native/toolchain/package-overlay artifacts and SBOM/source manifests.
- Installation/use/build/porting/diagnostic documentation generated from qualified data.
- Explicit known limits and compatibility matrix.
- Upstream patch inventory and minimized long-lived fork surface.
- Next-GHC adapter diff inventory and at least a corpus export/validation drill.
- Release upgrade policy, support window, security/update process, and reproducibility verification.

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

- No silent switch of the release profile to the next GHC version.
- No publishing/pushing/signing without explicit operator authorization.
- No unsupported feature marketing.
- No removal of historical failing/qualification evidence.

## Protected surfaces

- Qualified Goal 0017/0018 commit and claims.
- Release version/profile/SBOM/checksums.
- Publishing/signing credentials remain outside autonomous environment.
- Upgrade adapter cannot change JSTG/RTS semantics merely to pass.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Versioned source release bundle, compiler/runtime JARs, platform native bundles, package overlay/index, profile manifests, SBOM/licenses, checksums.
- [ ] Reproducible build instructions and detached rebuild script.
- [ ] Machine-generated support matrix, known limits, diagnostics, migration/porting guides.
- [ ] Upstream/fork inventory with ownership and rebase burden.
- [ ] Next selected GHC release source diff/adapter plan and corpus export; full support only if separately qualified.
- [ ] Security response, dependency update, GHC adapter, deprecation, and support-window policy.
- [ ] Release candidate review and content-addressed archival manifest.

## Implementation sequence

1. Freeze release commit/profile/claims and verify full qualification/performance corpus.
2. Build release artifacts twice from detached clean environments and compare normalized hashes.
3. Generate SBOM/license/source/native/package manifests and scan artifact contents.
4. Generate docs/known limits directly from claim/status matrices.
5. Inventory all GHC/boot/package patches; upstream or isolate with owners.
6. Pin the next selected GHC release separately, map STG/primop/test changes, and implement/export a JSTG corpus adapter drill without changing release defaults.
7. Run independent release/security/reproducibility/claims review.
8. Prepare, but do not push/publish/sign, final artifacts unless explicitly instructed.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: reproducible packaging/SBOM/artifact manifest in release-owned paths.
- Writer B: next-GHC read-only diff then bounded adapter worktree after profile freeze.
- Reviewer: independent clean rebuild, claims/security/license audit.
- Governor owns release version, claims, checksums, and any publication action.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Two detached clean builds of the release profile produce matching normalized content-addressed artifacts; any unavoidable nondeterminism is documented and tested.
- [ ] Every artifact includes profile/source/JSTG/RTS/package/native manifests and complete license/SBOM information.
- [ ] Support and known-limit documentation is generated from the frozen claim matrix and contains no unsupported broad claim.
- [ ] Install/build/use examples work without undeclared global dependencies.
- [ ] All patches have an owner, purpose, upstream status, version scope, and rebase plan; the general backend/RTS remains GHC-internal-free.
- [ ] The next-GHC adapter drill exports/validates the canonical JSTG corpus or produces a bounded explicit incompatibility report without rewriting the backend/runtime.
- [ ] No publishing/signing credential enters the repository or agent environment; no push occurs without instruction.
- [ ] Independent release review finds no unresolved critical/high reproducibility, supply-chain, claim, security, or maintenance finding.
- [ ] All goals 0000–0019 have complete records, state is consistent, and no agent/worktree/process remains active.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Double detached reproducible build.
- [ ] Artifact/SBOM/license/source manifest verification.
- [ ] Install/use examples.
- [ ] Full qualified corpus on packaged artifacts.
- [ ] Next-GHC adapter corpus drill.
- [ ] No-secret/no-push checks.
- [ ] Final independent release review.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Release artifacts are not reproducible or source-complete.
- Claim docs cannot be generated from evidence.
- A patch lacks acceptable license/provenance/maintenance owner.
- Next-GHC drift demonstrates JSTG/backend coupling; record remediation rather than weakening the adapter contract.
- Publishing action requires operator authorization.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze release profile/claims.
2. Add reproducible packaging/artifact manifests.
3. Add SBOM/license/source/native/package manifests.
4. Generate docs/known limits/install guides.
5. Record upstream/fork inventory.
6. Add next-GHC adapter drill/results.
7. Independent release review/fixes.
8. Final completion/archive record.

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
