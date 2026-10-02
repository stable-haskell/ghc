# Goal 0028 — JSTG Exporter Local-Scope Remediation Prerequisite

- **Status:** draft
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0022 (complete; exporter surface owner), Goal 0020 (pinned oracle), Lane1 SCOPE-PTRREQ characterization receipt
- **Phase:** prerequisite remediation feeding Hello link milestone

## Context

The Full208 retained capture (`/tmp/hello-link/full208/`, read-only) shows
24 + 2 + 5 V4.1 out-of-scope findings on `GHC.Internal.Prim.PtrEq`,
`GHC.Internal.ArrayArray`, and `GHC.Internal.Bignum.WordArray`: outer
applications reference nested-closure etas (`eta#2`, `eta#3`) that have no
dominating binder entry. Lane1 (report `REVIEW-QUEUE.md` LANE1-SCOPE-DX;
verdict `HELLO-PRODUCER-SCOPE-DIAGNOSIS.md`, defect diagnosis ACCEPTED)
traced the mechanism to `frontend/src/GhcJvm/Frontend/Export.hs`: a flat
unique-keyed local map (`stLocal`, :121), an overwriting
`introLocal` (:319), and a per-top-bind reset (:310). A bounded
characterization (`coord/probes/lane1-scope-ptrreq/`, receipt +
corrective full-SHA receipt) executes the causal reproducer: a bare
levity-polymorphic primop alias exports the exact failing shape and trips
current V4.1 at identical paths while the adjacent `sameByteArray#`
control validates clean under both current and historical semantics.

The exact raw-GHC-Unique equality behind the collision remains INFERENCE
without trace (verdict), not established fact. The fix must therefore be
structural (lexical save/restore), never a guessed new identity
algorithm.

## Objective

Remediate the exporter local-scope defect with a lexical save/restore of
`stLocal` ONLY, proven by the failing-first reproducer plus guards and a
targeted re-export of the three affected documents.

## Hypotheses or required outcomes

- H1 (required): after the repair, the reproducer exports with zero V4.1
  findings and the adjacent control still validates clean.
- H2 (required): nested/sibling/rec/nonrec/case-alt/let scope shapes keep
  exact current validator semantics (guards green, no finding delta
  outside the three affected documents).
- H3 (required): re-export is deterministic (byte-identical across runs).

## Pre-execution reconciliation gate

- Goal 0022 completion record stands unmodified (this goal depends on it;
  it does not reopen it).
- Lane1 receipt + corrective receipt + frozen repro/control sources and
  JSTG bytes verified by hash before any code.
- Goal 0025 X0 exclusion, Goal 0013/0027 blocks confirmed intact.

## Non-goals

- The X0 frontend panic fix and full library JSTG production (remain
  excluded prerequisite scope; this goal covers ONLY the stLocal defect).
- Any V4.1 rule, header, profile/ABI tag, normalizer, or criterion change.
- Bulk 207-document re-export; landing; numeric dispatch.
- (Full `check`/`ready` integration is NOT excluded from completion: it
  belongs to the governor under a later ONE lease, not to the writer.)

## Protected surfaces

- `jstg2/validate.py` V4.1 rule text and header/profile gates (byte-identical).
- `jstg-2.x` profile/ABI identifiers.
- Retained capture `/tmp/hello-link/full208/` (read-only oracle; never
  overwritten, never used as its own oracle).
- Goal 0022 completion record and acceptance criteria (dependency only).
- Goal 0025 X0 exclusion; Goal 0013 and Goal 0027 blocked status.
- Existing acceptance criteria everywhere (no weakening).

## Deliverables

1. Lexical save/restore fix in `Export.hs` local handling ONLY
   (ordinal allocation, accumulated globals, error paths, and
   rec/nonrec visibility preserved exactly).
2. Committed failing-first fixtures: reproducer + adjacent valid control
   (exact paths: `frontend/test/scope/` fixtures `ReproAlias.hs`,
   `ControlSameBA.hs` + expected JSTG; writer copies from the frozen
   `coord/probes/lane1-scope-ptrreq/` sources, verified by hash).
3. Scope guards as unit tests at `frontend/test/scope/` (nested,
   sibling, rec, nonrec, case-alt, let, LNE) + determinism proof
   (repeat exports `cmp`-identical into scratch, never into the repo).
4. Targeted re-export of exactly the three affected documents under one
   lease into scratch; diff shows only scope-identity corrections.
5. Completion record with exact evidence per template.

Writer allowlist (frozen): `frontend/src/GhcJvm/Frontend/Export.hs`
(local-handling hunks only), `frontend/test/scope/` (new), scratch
re-export outputs (uncommitted). Writer MUST NOT edit: shared goals,
`MANIFEST.json`/`SHA256SUMS` (governor maintenance only), `Makefile`,
validator/schemas/profiles, or any oracle bytes.

Protected old oracles: `/tmp/hello-link/full208/` retained capture
(read-only); historical validator pin `565d3f42` (semantics-direct
comparison only); original corpus bytes (hash-preserved).

## Implementation sequence

1. Re-verify frozen receipts/hashes; failing-first red run of fixtures.
2. Implement save/restore; unit + scope-guard suite green.
3. Determinism proof (repeat export byte-identical).
4. Targeted 3-doc re-export under one bounded lease; diff review.
5. Neighboring gates green; completion record; independent review.

## Multi-agent decomposition

- Single writer (exporter surface is unfrozen during repair).
- Read-only reviewers: producer-surface + JSTG-semantics + evidence.
- Dispatch requires reviewed/adopted goal + frozen task manifest.
  The final fix is independently reviewed BEFORE integration
  (no cyclic fix-review prerequisite for dispatch itself).

## Acceptance criteria

- AC1: reproducer exports with zero V4.1 findings (current validator).
- AC2: adjacent control still zero findings (current + historical semantics).
- AC3: the exact bounded scope-guard suite green, all existing
  committed exporter tests green, and original corpus bytes preserved
  (verified by hash); wider coverage is explicitly recorded as
  UNQUALIFIED (no universal no-delta promise without broad re-export).
- AC4: targeted re-export diff contains only scope-identity corrections.
- AC5: determinism: repeat exports byte-identical.
- AC6: neighboring gates (adapter/validator suites) green, unweakened.
- AC7: protected surfaces byte-identical (verified by hash).

## Test and evidence matrix

| Check | Command / artifact | Pass |
|---|---|---|
| Failing-first red | fixtures on parent | repro trips V4.1, control clean |
| Fix green | same on tip | both clean |
| Scope guards | new unit tests | all pass |
| Historical agree | 565d3f42 semantics-direct | matches current on both |
| Determinism | two exports, `cmp` | identical |
| Targeted re-export | 3 docs under lease | diff reviewed, scope-only |
| No weakening | `git diff` on rules/criteria | empty |

## Resource budget

- One writer, bounded slices, commit every step. Writer runs narrow
  tests only; integration full `check`/`ready` belongs to the
  governor under a later ONE lease.
- Serial heavy slots (never overlap heavyweight jobs; only after the
  current full gate ends): (1) ONE bounded Nix frontend-only rebuild
  against the existing pinned GHC — never realize or rebuild GHC
  itself — under the Goal 0022 ≤1200s frontend-build cap (changed
  Export.hs cannot be verified with the old binary); (2) separate
  export lease ≤180s total, ≤45s per export. No bulk export.
- Sandboxed execution: strict filesystem profile (read-only pinned
  inputs/system libs + fixed probes; writes only fresh TMPDIR),
  network-disabled, stripped credentials.

## Escalation and stop conditions

- Any protected-surface byte change: stop, report, no silent fix.
- Reproducer does not go green with save/restore alone: stop; the
  inference (Unique equality) may be wrong — re-diagnose, do not
  guess a new identity algorithm.
- Any finding delta outside the three documents: stop and report.

## Commit plan

1. Fixtures + guards (failing-first red).
2. Save/restore fix (green).
3. Targeted re-export evidence + completion record.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** pending
- **Exact commands/results:** pending
- **Positive/negative/regression/differential tests:** pending
- **Artifact/source/profile hashes:** pending
- **CPU/RSS/disk/process/model use:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security review:** pending
- **Target-defined behavior introduced:** pending
- **Remaining uncertainty:** pending (notably: raw Unique-equality mechanism stays inference)
- **Next permitted goal:** pending
