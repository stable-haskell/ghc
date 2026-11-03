# Goal 0026 — XUNIT build model, ABI gates, RTS roots, and prim routing

- **Status:** active
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0025 (linking mechanics); X0 frontend fix and library JSTG production (prerequisite slice)
- **Phase:** XUNIT remainder after linking mechanics; does not activate before X0
- **Drafted:** 2026-09-29 (operator OD-B split: Goal 0025 covers linking mechanics only; this draft owns the rest of XUNIT)
- **Activated:** 2026-09-30 (operator directive: early activation for the
  pre-X0 slices only — the Nix artefact derivation shell and the
  exception-roots slice need no library JSTG. The X0/library-JSTG gate
  stays in force for the packaging, ABI-hash, and prim-routing slices.
  Acceptance criteria unchanged and frozen at activation.)

## Context

The OD-B split narrowed Goal 0025 to linking mechanics (CAF-XMOD,
CX-123, X-statics, X-cycle, plus the Hello link milestone). The
remainder of XUNIT — the decided build model, the M4 ABI-hash gate,
the RTS root set with CP-2 retirement, and `foreign import prim` /
RTS-intrinsic `ccall` routing (operator items 2–4, XU-D1..D6) — had no
owning goal. This draft is that owner. It stays a draft until X0
lands: without library JSTG production there is nothing to package,
hash, root, or route against.

## Objective

Deliver the decided XUNIT remainder behind one goal: a prebuilt
ghc-internal Nix artefact per GHC pin × platform that programs link
against; Main's JSTG recording cross-unit import ABI hashes with a
linker refusal on mismatch; a versioned RTS root file in the
`rts_abi` / INV-COMP-003 tuple with CP-2 retired in the
exception-roots slice; and prim routing through a foreign-prim
registry section with ADR 0015 rows for C symbols and deterministic
target-defined failure where a feature is absent.

## Hypotheses or required outcomes

- One offline derivation per GHC pin × platform yields JSTG, classes,
  and manifests; two builds from the same inputs are identical.
- ABI hashes make cross-unit staleness a link-time refusal, never a
  silent mix.
- Every RTS root is tied to the RTS code that uses it; a root without
  a consumer is a gate failure, not dead weight.
- A reachable C symbol without the feature fails deterministically
  exactly as on a real platform without the feature; no
  fault-on-entry stub exists anywhere.

## Pre-execution reconciliation gate

- X0 frontend fix landed with library JSTG production (this draft
  does not activate before X0).
- Goal 0025 linking mechanics green on the fixtures this goal builds on.
- The protected JSTG schema revision for ABI hashes is drafted under
  the freeze rules before any writer starts.
- Oracle inputs, thresholds, seeds, expected outputs, and the
  INV-COMP-003 profile tuple this goal extends are frozen.
- This goal marked `active` in a dedicated commit; criteria frozen at
  activation.

## Non-goals

- Linking mechanics (SCC/CAF/statics/X-cycle): Goal 0025 scope.
- The X0 frontend fix itself (prerequisite slice, not this rule).
- Cross-host portability of JVM output: a later, separate goal
  (operator item 4 keeps this goal host-specific and named).
- A REPL or multi-program host: one-program-per-JVM stays the
  documented target-defined constraint until an ADR lifts it.
- New primop semantics beyond routing and the XU-D3 failure rule.

## Protected surfaces

- The JSTG schema and its freeze rules (`jstg_abi` bumps only through
  a protected schema revision).
- Native oracle expected outputs, thresholds, and normalizers
  (INV-TEST-001/003: never weakened to make a gate pass).
- The ADR 0015 body and its versioned allowlist (rows arrive per
  differential slice; the gate rule itself does not move here).
- Frozen Goal 0005–0007 corpora and the Goal 0006 share fixtures.
- The review-state tests and their clock baseline: governed by the OD-A
  batch, not by any single tag named here. No WP on this goal cuts a
  tag or moves a live test.

## Deliverables

- Prebuilt Nix artefact derivation (offline; JSTG, classes, manifests),
  two-build reproducibility gate, and the RESOURCE-BUDGETS.md budget line.
- M4 schema revision (protected) with the `jstg_abi` bump (XU-D6) and
  the linker hash-equality gate with deterministic refusal text.
- Versioned RTS root file in the `rts_abi` / INV-COMP-003 tuple
  (XU-D4, XU2-7 rule) and the exception-roots slice retiring CP-2
  (XU-D5; `flushStdHandles` moves to H3).
- Foreign-prim registry section (XU-D1), ADR 0015 C-symbol rows
  (XU-D2, per differential slice), and the XU-D3 deterministic-failure
  tests with profile labels.
- Completion record listing every operator item and XU-D decision
  closed or still open.

## Implementation sequence

1. M4 schema revision drafted under the freeze rules; `jstg_abi` bump.
2. Nix artefact derivation with the reproducibility gate and budget line.
3. Linker hash-equality gate with tampered-hash negatives.
4. Versioned RTS root file with the XU2-7 consumer tie; gate fails on
   consumer-less roots.
5. Foreign-prim registry section with ADR 0015 rows for the first
   reached C symbols; XU-D3 failure tests.
6. Exception-roots slice: CP-2 retires after the statics slice and the
   CAF fix; `flushStdHandles` moves to H3; piped-Hello output holds.

## Multi-agent decomposition

File-disjoint WPs under ADR 0014: the artefact derivation, the schema
revision, the linker gate, the root file, and prim routing are
separate slices with single owners; the schema revision lands before
any writer builds on it. No WP edits oracle expected outputs,
thresholds, pins, accepted ADR bodies, or the ADR 0017 draft area.

## Acceptance criteria

1. The prebuilt Nix artefact builds offline per GHC pin × platform;
   the two-build reproducibility gate passes; the budget line is
   recorded in `docs/operations/RESOURCE-BUDGETS.md`; a program links
   against the artefact.
2. Main's JSTG records cross-unit import ABI hashes under a protected
   schema revision with `jstg_abi` bumped (XU-D6); the linker refuses
   on mismatch against the installed `.hi` ABI and opt hashes with
   deterministic text; a tampered-hash negative refuses.
3. The versioned RTS root file joins the `rts_abi` / INV-COMP-003
   tuple; every root is tied to the RTS code using it (XU2-7 rule);
   a consumer-less root fails the gate.
4. CP-2 retires in the exception-roots slice after the statics slice
   and the CAF fix (XU-D5); `flushStdHandles` moves to H3; piped-Hello
   output holds against the native differential.
5. `foreign import prim` targets are declared in the foreign-prim
   registry section (XU-D1); ADR 0015 rows cover the reached C
   symbols, arriving per differential slice (XU-D2).
6. A reachable C symbol without the feature gets documented, tested,
   deterministic target-defined failure matching a real platform
   without the feature (XU-D3), labelled in the profile; no
   fault-on-entry stub exists (a stub-shaped entry fails the gate).
7. No CRITICAL/HIGH from the Goal 0026 adversarial review remains open.

## Test and evidence matrix

| Criterion | Test shape | Evidence |
|---|---|---|
| 1 (artefact) | offline derivation; two-build byte comparison | identical trees, budget line |
| 2 (M4) | hash-match positive; tampered-hash negative | deterministic refusal text |
| 3 (roots) | root-file version checks; consumer-tie gate | tuple entry, no orphans |
| 4 (CP-2) | exception-roots slice; piped-Hello differential | native/JVM transcripts |
| 5–6 (prims) | registry/allowlist positives; XU-D3 failure tests | profile labels, no stubs |
| 7 (review) | fresh adversarial review | finding ledger, all closed |

## Resource budget

Per `docs/operations/RESOURCE-BUDGETS.md`. Offline derivations only; one
heavy gate at a time; every WP run under `timeout` at or below 600s
(full gates such as `make check` / `make ready` run under their own
documented budgets). A hard-cap breach stops the WP for investigation,
never for a waiver.

## Escalation and stop conditions

Two failed attempts for the same packaging, hashing, rooting, or
routing reason → STOP and adversarial redesign. A residual XU-D3
divergence is a defect, never a classified filing — escalate to the
operator. Never weaken an oracle, threshold, or normalizer
(INV-TEST-003). A red freeze pin stops the batch until the pin and the
normative edit land together.

## Commit plan

One failing-first slice per WP in implementation-sequence order; freeze
re-pins land in the same batch as their normative edits; governor
integrates tip-exact with a verdict each. Small, coherent, buildable
commits authored by the owner with no tool attribution. Activation
freezes the criteria above; later changes need an explicit invalidating
revision.

## Progress: exception-roots minimal seam adopted 2026-10-13 (pre-X0)

Early-activation slice (per 2026-09-30 directive: exception-roots
needs no library JSTG; packaging NOT a prerequisite). AC4 UNCHANGED
(frozen); this slice delivers the MECHANISM + synthetic
qualification now; genuine-binding integration and full AC4 closeout
wait for the statics slice + CAF fix + X0/library-JSTG per the
criterion. Adopted seam (C7 CONTRACT 416 lines, Design A
RECOMMENDED, B blocked, C rejected): Linker resolves named roots +
injects genuine values into RtsExceptions (F2); Main forces roots on
a bootstrap fiber after link, before entry (F3a: bounded fuel,
fault mapping); schema v2 ADDITIVE linked entries (F1; v1
placeholders stay until their slices); uncaught rendering via NEW
TopHandler arms matching injected root identities with
natively-measured strings (F4c hybrid; no field-walk, no launcher
execution); trio + tagToEnum-ErrorCall together, remaining
placeholders interim untouched (F6); X-unit co-qualification OUT
(synthetic same-module fixtures only; F5 hard precondition
preserved); genuine program closure OUT (F0: prebuilt artefact +
FE export-roots, X0 terrain). Writer owns: RtsExceptions.java
(suppliers), TopHandler.java (arms), Linker.java (F2 resolve+retain),
Main.java (F2 wiring + F3 forcing), rts-roots.schema.json (v2),
rts-roots.json, RTS-ROOTS.md, test_rts_roots.py extension,
test_tagtoenum_typed_catch.py + TagEnumTypedCatch.hs rewrite,
RaiseCheck typed-positive extension + fixtures, new
conformance/exception/ (all disjoint from every active 0024 writer;
P8 is new-files-only). No-false-genuineness: absent root -> link
Refused, never silent placeholder. Coordinator owns integration +
counts + regen + differential. No push.

## Completion record

- **Outcome:** active implementation slices landed on master; goal status in state/goal-state.json is active; in-scope slices: multi-unit build model, ABI gates, RTS roots, and prim routing with the 0016 overlay (`ea23c7f7d`)
- **Prerequisite commits/artifacts verified:** `ea23c7f7d`; artifacts `jvm/rts/src/ghcjvm/rts/UnitPaths.java`, `MultiUnitPackageQualCheck.java`, `packages/status.json`
- **Initial commit:** `ea23c7f7d`
- **Final commit:** pending (status in state/goal-state.json is active); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `ea23c7f7d` (Phase 24 multi-unit `UnitPaths`, 3-unit `ghc-pkg` DAG, recompilation invalidation, `hs-boot`, 60-package overlay `packages/status.json`)
- **Delegated runs and review status:** none; direct single-writer turn, no subagent branches; Fable review owed; working tree left ready and uncommitted
- **Exact commands/results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; overlay/scanner qualification at delivery commit
- **Artifact/source/profile hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security review:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined behavior introduced:** none; Z-encoding rule documented in the matrix
- **Remaining uncertainty:** build-model follow-ons stay in the 0026 work queue
- **Next permitted goal:** remaining XUNIT qualification per the 0026 work queue; no new scope opened here

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). No ledger IDs are currently
owned here; pointer only. No product change.
