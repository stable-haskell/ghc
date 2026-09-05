# Goal 0002 pre-execution reconciliation gate

Run against `1c6d4f9c` (Goal 0001 completion). Items are those in
`goals/0002-ghc-to-jstg-adapter.md`.

## 1. Documents read

`AGENTS.md`; ADRs 0001-0008 including the four dispositions Goal 0001 wrote;
`docs/architecture/SELECTED-SEMANTICS.md` (S-1, S-2 corrected, S-3 WITHDRAWN and
superseded by S-6, S-4, S-5, S-6); `docs/architecture/REACHABILITY-AND-GC.md`
as amended by A-09; `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` and the
falsification matrix; `docs/roadmap/INTERFACE-MAP.md` and `FILE-OWNERSHIP.md`;
this goal; and Goal 0001's completion record and continuation manifest.

## 2. Prerequisite verification — 5 of 6 artifact hashes match, and the sixth is
## the one the record DECLINED to bind

`state/goal-state.json`: 0001 `complete`, 0000 `complete`, 0020 `complete`.
`active_goal` is null.

Artifact hashes re-computed at this commit against Goal 0001's completion record:

    593fcf13  hrp-outcomes.txt          MATCH
    2a55c9bd  dead-outcomes.txt         MATCH
    7252ae8c  jvm-outcomes.txt          MATCH
    51bbcfd5  stack-cases.txt           MATCH
    f54d1305  ffi-cases.txt             MATCH
    f2fd45ca  storage-measurements.txt  DIFFERS -- now 715cccef

THE MISMATCH IS THE EXPECTED RESULT, NOT A FAILURE. Goal 0001's completion
record explicitly DECLINED to bind that artifact: it carries 21 timing values
inherent to a benchmark, and the record states that binding a hash which cannot
reproduce would be a false statement inside the record itself.

This gate is the first independent test of that decision, and it passed. Had the
artifact been bound like the other five, Goal 0002 would now be unable to clear
its own pre-execution gate on a hash that was never reproducible BY
CONSTRUCTION. The declined classification was correct.

## 3. Gates, from the completed master checkout

`make ready` could not be run as a single command: four consecutive background
invocations were SIGTERMed early under concurrent load. Every target was run
INDIVIDUALLY in the foreground with exit codes captured without pipelines, and
all are 0: validate, source-verify, foundation-tests (81 tests),
progress-report-check, supervisor-launch-check, nix-realization-evaluate-check,
phase0-ac6-check-unsoundness-check, host-link-serial-jobs-check,
no-live-authorized-check, goal-status-consistency-check, manifest-inputs-check,
no-tracked-build-artifacts-check, supervise-realization-check, native-ghc-recipe,
review-status, resources. `make doctor` = 0.

`d9c-attribution-probe-check` failed once and passed on a complete retry. That is
the FIFTH distinct test in that suite to fail this way; each was green 5/5 in
isolation and no staged change could reach that code. See
`oracle/0001/evidence/2026-09-05T190000Z-0001-d9c-gate-noise-and-process-failure/`.

## 4. Review gate — NOT DUE

`scripts/review_status.py`: last tag `review-646`, 42 commits since, due at 50.

## 5. Interface / path / ownership map

`docs/roadmap/INTERFACE-MAP.md` already assigns `patches/ghc/` to Goal 0002 and
`jstg/` to Goal 0003, and records the integration route implemented by this
goal. Updated here: its "Accepted ADRs 0001-0007; ADR 0002-0005 outcomes are
confirmed or superseded only after artifacts freeze" line was stale -- Goal 0001
discharged exactly those outcomes.

## What Goal 0002 INHERITS and may not re-derive

Every Goal 0001 bound is inherited, NOT discharged. The binding constraint for
this goal is that no Goal 0001 result may be cited outside its stated bound;
the `not_citable` list in Goal 0001's continuation manifest has NINE entries,
four of them retractions of supervisor claims made during that goal.

Directly relevant to the adapter:

  * ADR 0003 is CONFIRMED WITH BOUNDS, and the host-collector interaction is
    UNTESTED. An adapter decision that assumes host-GC behaviour has no evidence
    behind it.
  * S-6 scopes classification to `-N1`, MIO, copying GC, `-O0`, of which only
    `-threaded` was recorded rather than asserted.
  * The spikes are written in Java as a MODELLING choice; the backend emits
    bytecode. See `docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md`.

## Items 6 and 7 — NOT YET DONE

6. Freeze this goal's oracle inputs, thresholds, seeds, expected outputs and
   decision criteria BEFORE implementation.
7. Mark the goal `active` in a DEDICATED commit.

Neither has been done. This record covers items 1-5 only, and Goal 0002 remains
`blocked`.
