<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0020: Amend ADR 0015 — admit allowlist v3 data, stage the Goal-0027-owned performGC row

- **Status:** Proposed (draft for its own ADR-event review per OF-R3; not part of the ADR 0019 event)
- **Date:** 2026-10-01
- **Goal:** prerequisite to Goal 0027 (reachability pull-ahead)
- **Amends:** ADR 0015 only — executes the "Governor follow-up" in
  `docs/adr/0015-allowlist-v3.json` (`note`): the versioned allowlist
  DATA for version 3 lives in that file, and the freeze pin moves from
  the ADR 0015 text to that file's `rows[]` on acceptance
- **Does not amend in place:** the accepted ADR 0015 body
  (`docs/adr/0015-hello-device-layer.md`, frozen pin `31afcee7f0868adc`
  at `693ab7fb`); this document is the sole normative admission of
  version 3 once Status is accepted
- **Implements operator decisions:** F-D in
  `coord/verdicts/ADR-0019-aa637a42.md:13-14` (route `performGC` via an
  ADR 0015 allowlist row owned by Goal 0027; fold the `jstg-2.1-draft`
  residual in the same event) as re-scoped by OF-R3 in
  `coord/verdicts/GOAL0027-REVISIONS-87c56cbb.md:12-13` (this amendment
  is a SEPARATE prerequisite with its own ADR-event review, not part
  of the ADR 0019 event)
- **ADR number note:** 0019 is reserved by the in-flight Goal 0027
  reachability contract (`docs/adr/0019-goal-0027-reachability-contract.md`
  on the ADR-0019 branch, `20ef2859`); no `docs/adr/0020*` exists on any
  branch at `693ab7fb`. The governor renumbers at integration if needed.
- **Row staging basis:** the 0027-owned `performGC` row text staged at
  `858ff9b6` (branch-only, part of the ADR 0019 event there); this
  amendment re-homes that row text under its own event with its own
  re-verification. The row object is carried unchanged; the file `note`
  names this event instead of the 0019 event.

**Labels.** FACT = read from the tree at `693ab7fb` or the cited
commit. Every tree claim cites `file:line` or `commit:path`.

## Context

ADR 0015 §Decision item 6 (FACT — `0015:29-35`) requires a versioned
symbol allowlist: each row names the C symbol, convention, C signature,
Java behaviour, errno mapping, and test; an unlisted symbol is a
link-time refusal; a Java-behaviour or errno change bumps the version.
Allowlist version 2 is one row in the ADR text (FACT — `0015:40-53`).

The version-3 DATA file (`docs/adr/0015-allowlist-v3.json`) exists at
`693ab7fb` with 9 `rows[]` (the v2 H1 `write` row carried unchanged
plus the `hPutStr`/`runMainIO` device rows) but its own `note` says no
row is admitted by any reader until the amendment lands (FACT —
`0015-allowlist-v3.json:4`). The v2 freeze pin is still the ADR text.

F-D routes `performGC` via an ADR 0015 allowlist row owned by Goal 0027
(keeps OF-4; not a Goal 0024 primop-ABI item — `performGC`/
`performMajorGC` are `foreign import ccall` symbols and
`Admission.java:72` refuses other labels). OF-R3 separates this
admission from the ADR 0019 event.

## Decision

### 1. The admitted instrument (exact supersession)

On acceptance, the ADR 0015 sentence "A foreign symbol that is not on
the allowlist is a link-time refusal" (`0015:32-34`) reads against
`docs/adr/0015-allowlist-v3.json` `rows[]` as the version-3 allowlist,
and the freeze pin for the allowlist moves from the ADR 0015 text to
that file. The historical ADR 0015 file stays byte-identical as an
audit trail. The v2 H1 `write` row stays pinned via `carried: true`
plus `test_h1_row_carried_unchanged` (§4 item 5).

### 2. Admission scope

1. **Admitted now:** the v3 file as the versioned data, with row-level
   admission still gated per row. The carried H1 row is admitted (label
   pinned, `ghczuwrapperZC0ZCmainZCMainZCwrite`). Each v3 device row
   self-gates: `jstg_label: null` with `pending-D-census` status — no
   reader admits such a row until its label is pinned. This amendment
   admits no unlabelled device row.
2. **Staged, NOT admitted:** the `performGC` row under
   `rows_owned_by_goal_0027` (exact text in §3). It is Goal-0027-owned,
   pending, `admitted: false`, label `null`, test pending. No reader
   admits it. It joins `rows[]` when Goal 0027 lands, in one batch,
   with: the pinned JSTG label, the `Scheduler.requestGc` seam, the
   routing test `tests/conformance/test_hrp_perform_gc.py::PerformGcRouting`,
   and the §4 test-pin moves.
3. **`performMajorGC`** shares the `performGC` routing (major-vs-minor
   is target-defined under the HRP until Goal 0012 says otherwise). No
   separate row.
4. **Readers** match `rows[]` only. `rows_owned_by_goal_0027` is
   invisible to every reader until a row joins `rows[]`.

### 3. Exact staged row text

The row object below is the staged content (carried unchanged from the
`858ff9b6` staging; verified identical in this event's JSON commit):

```json
{
  "symbol": "performGC",
  "convention": "ccall",
  "safety": "unsafe",
  "c_signature": "void performGC(void)",
  "c_defined_in": "native RTS symbol performGC (rts/; exact header pinned by the Goal 0027 D-census)",
  "haskell_module": "GHC.Internal.System.Mem",
  "haskell_name": "performGC",
  "haskell_type": "IO ()",
  "jstg_label": null,
  "jstg_label_status": "pending-D-census (Goal 0027): run the pinned frontend over GHC.Internal.System.Mem; no reader admits this row until the label is pinned and the row joins rows.",
  "java": "ghcjvm.rts.Scheduler.requestGc() (seam owned by Goal 0027; pending, no implementation at the freeze commit)",
  "java_behaviour": "Routes to the Haskell reachability pass (ADR 0019): the calling fiber suspends (bounce, BLOCK-resume; ADR 0019 G-6a) and the pass runs from the scheduler at the next completed global safe point, with every live value on the explicit stack; the pass never runs inside the call. performMajorGC shares this routing (major-vs-minor is target-defined under the HRP until Goal 0012 says otherwise).",
  "errno_mapping": "No effect (C sets nothing; device errno preserved).",
  "test": "tests/conformance/test_hrp_perform_gc.py::PerformGcRouting (Goal 0027; pending -- row not admitted until the test lands)",
  "version_added": 3,
  "carried": false,
  "owner": "Goal 0027",
  "admitted": false,
  "test_note": "F-D (verdict ADR-0019-aa637a42): performGC is a ccall symbol, not a Goal 0024 primop-ABI item; routing owned by Goal 0027 per OF-4."
}
```

Staging (not `rows[]`) is load-bearing: at `693ab7fb`
`jvm/rts/src/ghcjvm/rts/Scheduler.java` exists but contains zero
`requestGc` occurrences, and
`tests/conformance/test_hrp_perform_gc.py` does not exist — so joining
`rows[]` now would trip the §4 pins. The `java`/`test` parentheticals
are staging annotations; Goal 0027 finalizes both fields to their bare
forms when the row joins (see §4 items 8 and 11).

### 4. The `jstg-2.1-draft` residual (re-verified, no change)

F-D folds the tracked stale-profile residual of the v3 file into this
event. Re-verified in THIS event at `693ab7fb` (FACT):

- `jvm/rts/src/ghcjvm/rts/Abi.java:13-14`:
  `JSTG_ABI = "jstg-2.1-draft"`, `RTS_ABI = "ghc-jvm-rts-0.3-draft"`.
- `profiles/initial-profile.json:5,25`: `jstg_abi` / `rts_abi` agree
  exactly.
- `docs/adr/0015-allowlist-v3.json:7-8` (`profile`): agrees exactly.

The embedded values are CURRENT, not stale: no value changes in this
event (`profile` byte-identical to base). The live INV-COMP-003 claim
stays in `profiles/`; the tracked SHOW-A1 residual (re-point this copy
when the 2.2 bump lands) is carried, recorded in the file `note`.

### 5. Tests that pin `rows[]`, and how they move

`tests/conformance/test_device_v3_allowlist.py` is the sole pin on the
v3 file (FACT: the only `0015-allowlist` reference under `tests/`,
`scripts/`, or `Makefile` besides itself). This event changes no
`rows[]` byte, so every pin below stays green as-is. This amendment
names the pins; it does NOT edit `tests/` (outside the allowlist).
When Goal 0027 moves the row into `rows[]`, the pins move as follows,
in the same 0027 batch:

1. `test_version_is_3` (`:84-86`) — version/adr fields. No move.
2. `test_profile_names_every_inv_comp_003_axis` (`:88-91`) — profile
   axes present. No move (`profile` untouched).
3. `test_every_row_has_the_six_required_fields` (`:93-104`) — sorted
   `(symbol, convention, safety)` triples equal `EXPECTED_TRIPLES`
   (`:32-42`, 9 rows). Move: append
   `("performGC", "ccall", "unsafe")`.
4. `test_c_signatures_match_the_pinned_ghc_source` (`:106-112`) —
   `EXPECTED_C_SIGNATURES` (`:44-51`). Move: add
   `"performGC": "void performGC(void)"`.
5. `test_h1_row_carried_unchanged` (`:114-121`) — exactly one carried
   row. No move (`carried: false` on the new row).
6. `test_new_rows_point_at_device_shims_and_pending_census_labels`
   (`:123-130`) — non-carried rows: `version_added == 3`,
   `EXPECTED_JAVA_CLASS[symbol]` substring of `java`, label `None`
   with `pending-D-census`. Move: add
   `"performGC": "ghcjvm.rts.Scheduler"` to `EXPECTED_JAVA_CLASS`
   (`:54-61`); the 0027 batch finalizes the label/field per §2 item 2
   (a pinned non-`None` label needs this test's label rule revisited
   in that batch).
7. `test_java_classes_exist` (`:132-140`) — each row's dotted class
   source exists. No move needed: `Scheduler.java` exists at base.
8. `test_java_field_pins_the_full_method_signature_per_row`
   (`:142-159`) — `len(rows) == len(EXPECTED_JAVA)` (9) plus exact
   `(symbol, safety, carried)` → `java` strings (`:66-76`) plus the
   method text present in the named source. Move: add
   `("performGC", "unsafe", False)` with the finalized bare
   `ghcjvm.rts.Scheduler.requestGc()` string, and 0027 implements the
   seam (absent at base — the current staging parenthetical cannot
   satisfy the exact-equality/source-text checks, which is why the
   row stays staged).
9. `test_write_rows_name_the_dv6_buffer_dependency` (`:161-165`) —
   write rows only. No move.
10. `test_boundthreads_row_names_the_threaded_path_closure`
    (`:167-171`) — boundThreads row only. No move.
11. `test_test_fields_name_real_tests` (`:173-184`) — each row's `test`
    path imports and resolves. Move: 0027 lands
    `tests/conformance/test_hrp_perform_gc.py::PerformGcRouting`
    (absent at base) and finalizes the `test` field to the bare path
    (the staging parenthetical would fail the `hasattr` check).

### 6. Freeze-pin implications

- ADR 0015 `.md` stays byte-identical (accepted ADR, never rewritten
  in place; this instrument carries the change). Its
  `test_normative_documents_frozen.py` pin is untouched.
- The v3 JSON file is not `.md`, so it sits outside the normative
  freeze derivation; its freeze is the §5 exact `rows[]` pins. This
  event moves the allowlist freeze pin from the ADR text to that file
  while changing no `rows[]` byte: the pin move itself is behaviorless
  for `make check`'s allowlist suite.
- THIS file is new normative Markdown under `docs/adr/`, so it enters
  the derived frozen set: `test_the_frozen_set_IS_the_derived_set` goes
  red until the governor adds the `NORMATIVE_DOCS` pin in the same
  integration batch (the ADR 0016 precedent — "a batch that adds or
  changes a normative document re-pins it in the same batch"). That
  re-pin is governor-owned (cf. R-10); this branch is `docs/adr/`-only
  and does not touch `tests/`.

### 7. Explicit non-goals

- No `rows[]` admission of `performGC` (Goal 0027 batch, §2 item 2).
- No device-row label pins (D-census, separate work).
- No reader change: readers match `rows[]` only (§2 item 4).
- No profile value change (§4: current, carried).
- No renumbering of the in-flight ADR 0019 (header note).
- No `tests/` edits (named in §5, moved by 0027/the governor).
