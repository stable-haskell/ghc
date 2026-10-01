<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0020: Amend ADR 0015 — admit allowlist v3 data, stage the Goal-0027-owned Mem GC rows

- **Status:** Proposed (draft for its own ADR-event review per OF-R3; not part of the ADR 0019 event)
- **Date:** 2026-10-01
- **Goal:** prerequisite to Goal 0027 (reachability pull-ahead)
- **Amends:** ADR 0015 only — executes the "Governor follow-up" in
  `docs/adr/0015-allowlist-v3.json` (`note`): the versioned allowlist
  DATA for version 3 lives in that file, and the freeze pin moves from
  the ADR 0015 text to that file's `rows[]` on acceptance
- **Does not amend in place:** the accepted ADR 0015 body
  (`docs/adr/0015-hello-device-layer.md`, frozen pin `31afcee7f0868adc`
  at `cfa569b8`); this document is the sole normative admission of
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
  branch at `cfa569b8`. The governor renumbers at integration if needed.
- **Row staging basis:** the pinned GHC source itself —
  `libraries/ghc-internal/src/GHC/Internal/System/Mem.hs:37-54` at
  ghc-src rev `2c2ebfa8` (`flake.lock` + `sources/manifest.json`,
  narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`):
  `performGC = performMajorGC` (`:37-38`, not a foreign import) plus
  three `ccall` imports with no safety keyword, hence `safe` —
  `"performMajorGC"` (`:43`), `"performBlockingMajorGC"` (`:49`),
  `"performGC"` bound by `performMinorGC` (`:54`). C declarations at
  `rts/include/rts/storage/GC.h:290-292`. This SUPERSEDES the
  `858ff9b6` staging (branch-only, part of the ADR 0019 event there),
  whose single `performGC`/`unsafe` row named the wrong C symbol,
  Haskell name, and safety (A3-1; ADR 0019 verdict D-4). Nothing is
  carried from it.

**Labels.** FACT = read from the tree at `cfa569b8` or the cited
commit. Every tree claim cites `file:line` or `commit:path`.

## Context

ADR 0015 §Decision item 6 (FACT — `0015:29-35`) requires a versioned
symbol allowlist: each row names the C symbol, convention, C signature,
Java behaviour, errno mapping, and test; an unlisted symbol is a
link-time refusal; a Java-behaviour or errno change bumps the version.
Allowlist version 2 is one row in the ADR text (FACT — `0015:40-53`).

The version-3 DATA file (`docs/adr/0015-allowlist-v3.json`) exists at
`cfa569b8` with 9 `rows[]` (the v2 H1 `write` row carried unchanged
plus the `hPutStr`/`runMainIO` device rows) but its own `note` says no
row is admitted by any reader until the amendment lands (FACT —
`0015-allowlist-v3.json:4`). The v2 freeze pin is still the ADR text.

F-D routes the `GHC.Internal.System.Mem` GC family via ADR 0015
allowlist rows owned by Goal 0027 (keeps OF-4; not a Goal 0024
primop-ABI item — the three symbols are `foreign import ccall`, and
`Admission.java:699-704` refuses every label but the v2 H1 one).
OF-R3 separates this admission from the ADR 0019 event.

## Decision

### 1. The admitted instrument (exact supersession)

On acceptance, the ADR 0015 sentence "A foreign symbol that is not on
the allowlist is a link-time refusal" (`0015:32-34`) reads against
`docs/adr/0015-allowlist-v3.json` `rows[]` as the version-3 allowlist,
and the freeze pin for the allowlist moves from the ADR 0015 text to
that file. The historical ADR 0015 file stays byte-identical as an
audit trail. The v2 H1 `write` row stays pinned via `carried: true`
plus `test_h1_row_carried_unchanged` (§5 item 5).

### 2. Admission scope

1. **Admitted now:** the v3 file as the versioned data, with row-level
   admission still gated per row. The carried H1 row is admitted (label
   pinned, `ghczuwrapperZC0ZCmainZCMainZCwrite`). Each v3 device row
   self-gates: `jstg_label: null` with `pending-D-census` status — no
   reader admits such a row until its label is pinned. This amendment
   admits no unlabelled device row.
2. **Staged, NOT admitted:** the three GC rows under
   `rows_owned_by_goal_0027` (exact text in §3). Each is
   Goal-0027-owned, pending, `admitted: false`, label `null`, test
   pending. No reader admits any of them. They join `rows[]` when
   Goal 0027 lands, in one batch, as allowlist **version 4** (the
   ADR 0015 item 6 bump — v3 `rows[]` is frozen on acceptance of
   this amendment, so the join cannot land as v3; this matches
   Goal 0027's "version bump" requirement), with: the pinned JSTG
   labels, the `Scheduler.requestGc` / `requestBlockingGc` seams,
   the routing test
   `tests/conformance/test_hrp_perform_gc.py::PerformGcRouting`,
   and the §5 test-pin moves.
3. **One row per C symbol** (header basis above): `performMajorGC`
   (Haskell `performMajorGC`, reached by `performGC`), `performGC`
   (Haskell `performMinorGC`, sharing the major seam —
   major-vs-minor is target-defined under the HRP until Goal 0012
   says otherwise), and `performBlockingMajorGC` (own provisional
   seam, blocking resumption semantics). All `ccall` `safe`.
4. **No reader exists yet** (FACT: no compiler code reads the JSON;
   `Admission.java:74` hard-codes the single v2 H1 label, checked at
   `Admission.java:699-704` and re-checked at `Codegen.java:2983`).
   Readers match `rows[]` only. `rows_owned_by_goal_0027` is
   invisible to every reader until a row joins `rows[]`. Any future
   JSON reader MUST refuse: rows with `jstg_label: null`, rows with
   `admitted: false`, and every top-level key other than `rows`.

### 3. Exact staged row text

The three row objects below are the staged content (staged from the
pinned GHC source per the header basis; verified identical to this
event's JSON commit):

```json
[
  {
    "symbol": "performMajorGC",
    "convention": "ccall",
    "safety": "safe",
    "c_signature": "void performMajorGC(void)",
    "c_defined_in": "rts/include/rts/storage/GC.h:291 (native RTS symbol performMajorGC)",
    "haskell_module": "GHC.Internal.System.Mem",
    "haskell_name": "performMajorGC",
    "haskell_type": "IO ()",
    "jstg_label": null,
    "jstg_label_status": "pending-D-census (Goal 0027): run the pinned frontend over GHC.Internal.System.Mem; no reader admits this row until the label is pinned and the row joins rows. Haskell performGC reaches this symbol (Mem.hs:38).",
    "java": "ghcjvm.rts.Scheduler.requestGc() (seam owned by Goal 0027; pending, no implementation at the freeze commit)",
    "java_behaviour": "Routes to the Haskell reachability pass (ADR 0019): the calling fiber suspends (bounce, BLOCK-resume; ADR 0019 G-6a) and the pass runs from the scheduler at the next completed global safe point, with every live value on the explicit stack; the pass never runs inside the call. The safe ccall may suspend its caller, so the suspension is consistent with the safety class.",
    "errno_mapping": "No effect (C sets nothing; device errno preserved).",
    "test": "tests/conformance/test_hrp_perform_gc.py::PerformGcRouting (Goal 0027; pending -- row not admitted until the test lands)",
    "version_added": 4,
    "carried": false,
    "owner": "Goal 0027",
    "admitted": false,
    "test_note": "F-D (verdict ADR-0019-aa637a42): performMajorGC is a ccall symbol, not a Goal 0024 primop-ABI item; routing owned by Goal 0027 per OF-4. One routing test covers the three staged GC rows."
  },
  {
    "symbol": "performBlockingMajorGC",
    "convention": "ccall",
    "safety": "safe",
    "c_signature": "void performBlockingMajorGC(void)",
    "c_defined_in": "rts/include/rts/storage/GC.h:292 (native RTS symbol performBlockingMajorGC)",
    "haskell_module": "GHC.Internal.System.Mem",
    "haskell_name": "performBlockingMajorGC",
    "haskell_type": "IO ()",
    "jstg_label": null,
    "jstg_label_status": "pending-D-census (Goal 0027): run the pinned frontend over GHC.Internal.System.Mem; no reader admits this row until the label is pinned and the row joins rows.",
    "java": "ghcjvm.rts.Scheduler.requestBlockingGc() (seam owned by Goal 0027; pending, no implementation at the freeze commit; seam name provisional -- Goal 0027 finalizes it at join)",
    "java_behaviour": "Routes to the Haskell reachability pass (ADR 0019) with blocking semantics: the calling fiber suspends (bounce, BLOCK-resume; ADR 0019 G-6a) and resumes only after the pass completes at a global safe point, with every live value on the explicit stack; the pass never runs inside the call. The safe ccall may suspend its caller, so the suspension is consistent with the safety class.",
    "errno_mapping": "No effect (C sets nothing; device errno preserved).",
    "test": "tests/conformance/test_hrp_perform_gc.py::PerformGcRouting (Goal 0027; pending -- row not admitted until the test lands)",
    "version_added": 4,
    "carried": false,
    "owner": "Goal 0027",
    "admitted": false,
    "test_note": "F-D (verdict ADR-0019-aa637a42): performBlockingMajorGC is a ccall symbol, not a Goal 0024 primop-ABI item; routing owned by Goal 0027 per OF-4. One routing test covers the three staged GC rows."
  },
  {
    "symbol": "performGC",
    "convention": "ccall",
    "safety": "safe",
    "c_signature": "void performGC(void)",
    "c_defined_in": "rts/include/rts/storage/GC.h:290 (native RTS symbol performGC)",
    "haskell_module": "GHC.Internal.System.Mem",
    "haskell_name": "performMinorGC",
    "haskell_type": "IO ()",
    "jstg_label": null,
    "jstg_label_status": "pending-D-census (Goal 0027): run the pinned frontend over GHC.Internal.System.Mem; no reader admits this row until the label is pinned and the row joins rows.",
    "java": "ghcjvm.rts.Scheduler.requestGc() (seam owned by Goal 0027; pending, no implementation at the freeze commit)",
    "java_behaviour": "Routes to the Haskell reachability pass (ADR 0019) through the performMajorGC seam: the calling fiber suspends (bounce, BLOCK-resume; ADR 0019 G-6a) and the pass runs from the scheduler at the next completed global safe point, with every live value on the explicit stack; the pass never runs inside the call. Major-vs-minor is target-defined under the HRP until Goal 0012 says otherwise.",
    "errno_mapping": "No effect (C sets nothing; device errno preserved).",
    "test": "tests/conformance/test_hrp_perform_gc.py::PerformGcRouting (Goal 0027; pending -- row not admitted until the test lands)",
    "version_added": 4,
    "carried": false,
    "owner": "Goal 0027",
    "admitted": false,
    "test_note": "F-D (verdict ADR-0019-aa637a42): performGC is a ccall symbol, not a Goal 0024 primop-ABI item; routing owned by Goal 0027 per OF-4. The C symbol is bound by Haskell performMinorGC (Mem.hs:54), not by performGC. One routing test covers the three staged GC rows."
  }
]
```

Staging (not `rows[]`) is load-bearing: at `cfa569b8`
`jvm/rts/src/ghcjvm/rts/Scheduler.java` exists but contains zero
`requestGc`/`requestBlockingGc` occurrences, and
`tests/conformance/test_hrp_perform_gc.py` does not exist — so joining
`rows[]` now would trip the §5 pins. The `java`/`test` parentheticals
are staging annotations; Goal 0027 finalizes both fields to their bare
forms when the rows join (see §5 items 8 and 11).

### 4. The `jstg-2.1-draft` residual (re-verified, no change)

F-D folds the tracked stale-profile residual of the v3 file into this
event. Re-verified in THIS event at `cfa569b8` (FACT):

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
names the pins; its one `tests/` edit is the verdict-ordered item 12
below (F3). When Goal 0027 moves the rows into `rows[]` and bumps
`allowlist_version` to 4, the pins move as follows, in the same 0027
batch:

1. `test_version_is_3` (`:84-86`) — version/adr fields. Move: 0027
   bumps `allowlist_version` to 4 and this test pins 4 (renamed).
2. `test_profile_names_every_inv_comp_003_axis` (`:88-91`) — profile
   axes present. No move (`profile` untouched).
3. `test_every_row_has_the_six_required_fields` (`:93-104`) — sorted
   `(symbol, convention, safety)` triples equal `EXPECTED_TRIPLES`
   (`:32-42`, 9 rows). Move: append `("performMajorGC", "ccall",
   "safe")`, `("performBlockingMajorGC", "ccall", "safe")`, and
   `("performGC", "ccall", "safe")`.
4. `test_c_signatures_match_the_pinned_ghc_source` (`:106-112`) —
   `EXPECTED_C_SIGNATURES` (`:44-51`). Move: add `"performMajorGC":
   "void performMajorGC(void)"`, `"performBlockingMajorGC": "void
   performBlockingMajorGC(void)"`, and `"performGC": "void
   performGC(void)"`.
5. `test_h1_row_carried_unchanged` (`:114-121`) — exactly one carried
   row. No move (`carried: false` on the new rows).
6. `test_new_rows_point_at_device_shims_and_pending_census_labels`
   (`:123-130`) — non-carried rows: `version_added == 3`,
   `EXPECTED_JAVA_CLASS[symbol]` substring of `java`, label `None`
   with `pending-D-census`. Move: add `"performMajorGC"`,
   `"performBlockingMajorGC"`, and `"performGC"` (each
   `"ghcjvm.rts.Scheduler"`) to `EXPECTED_JAVA_CLASS` (`:54-61`);
   the 0027 batch finalizes the labels/fields per §2 item 2 (pinned
   non-`None` labels and `version_added == 4` need this test's label
   and version rules revisited in that batch).
7. `test_java_classes_exist` (`:132-140`) — each row's dotted class
   source exists. No move needed: `Scheduler.java` exists at base.
8. `test_java_field_pins_the_full_method_signature_per_row`
   (`:142-159`) — `len(rows) == len(EXPECTED_JAVA)` (9) plus exact
   `(symbol, safety, carried)` → `java` strings (`:66-76`) plus the
   method text present in the named source. Move: add
   `("performMajorGC", "safe", False)` and `("performGC", "safe",
   False)` with the finalized bare
   `ghcjvm.rts.Scheduler.requestGc()` string, and
   `("performBlockingMajorGC", "safe", False)` with the finalized
   bare `ghcjvm.rts.Scheduler.requestBlockingGc()` string; 0027
   implements the seams (absent at base — the current staging
   parentheticals cannot satisfy the exact-equality/source-text
   checks, which is why the rows stay staged).
9. `test_write_rows_name_the_dv6_buffer_dependency` (`:161-165`) —
   write rows only. No move.
10. `test_boundthreads_row_names_the_threaded_path_closure`
    (`:167-171`) — boundThreads row only. No move.
11. `test_test_fields_name_real_tests` (`:173-184`) — each row's `test`
    path imports and resolves. Move: 0027 lands
    `tests/conformance/test_hrp_perform_gc.py::PerformGcRouting`
    (absent at base; one routing test covers the three rows) and
    finalizes the `test` fields to the bare path (the staging
    parentheticals would fail the `hasattr` check).
12. `test_profile_versions_equal_abi_java_and_profiles` (`:186-208`)
    — the JSON `profile.jstg_abi`/`rts_abi` values equal
    `Abi.java` (`JSTG_ABI`/`RTS_ABI`) and
    `profiles/initial-profile.json` (`jstg_abi`/`rts_abi`). Added by
    THIS event (F3); green as-is, red on any stale copy. No move at
    the 0027 join (values unchanged); the SHOW-A1 2.2 bump updates
    all three sources in one batch.

### 6. Freeze-pin implications

- ADR 0015 `.md` stays byte-identical (accepted ADR, never rewritten
  in place; this instrument carries the change). Its
  `test_normative_documents_frozen.py` pin is untouched.
- The v3 JSON file is not `.md`, so it sits outside the normative
  freeze derivation; its freeze is the §5 exact `rows[]` pins. This
  event moves the allowlist freeze pin from the ADR text to that file
  while changing no `rows[]` byte: the pin move itself is behaviorless
  for `make check`'s allowlist suite.
- At integration the governor adds `docs/adr/0015-allowlist-v3.json`
  to a hash-frozen set (F4), so a later `java_behaviour`/`errno_mapping`
  edit trips a gate even though the §5 pins check those fields for
  presence only. Digests prepared in THIS event from the final file
  bytes (foundation `_normalise` + `sha256[:16]`, recomputed, never
  copied): whole-file `242b906c93d514d1` (full sha256
  `8036d38ba6fa7c121995c4d992bd53196b0a835ebfdc2b3f4eee0611639df425`).
  The pin update itself is governor-owned; this branch does not touch
  the freeze test.
- THIS file is new normative Markdown under `docs/adr/`, so it enters
  the derived frozen set: `test_the_frozen_set_IS_the_derived_set` goes
  red until the governor adds the `NORMATIVE_DOCS` pin in the same
  integration batch (the ADR 0016 precedent — "a batch that adds or
  changes a normative document re-pins it in the same batch"). That
  re-pin is governor-owned (cf. R-10); this branch is `docs/adr/`-only
  and does not touch `tests/`.

### 7. Explicit non-goals

- No `rows[]` admission of the three GC rows (Goal 0027 batch as v4,
  §2 item 2).
- No device-row label pins (D-census, separate work).
- No reader exists yet, and no reader is added here (§2 item 4 states
  the fact and the future-reader refusal rules).
- No profile value change (§4: current, carried).
- No renumbering of the in-flight ADR 0019 (header note).
- No `tests/` edits beyond the verdict-ordered item-12 pin (named in
  §5, moved by 0027/the governor).
