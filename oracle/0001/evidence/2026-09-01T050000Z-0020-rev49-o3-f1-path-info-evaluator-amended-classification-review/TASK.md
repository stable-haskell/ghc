<!-- SPDX-License-Identifier: Apache-2.0 -->
# TASK — Independent read-only review (050000Z)

Author of this request (untrusted writer): coordinator for Goal 0020.

Reviewer is **not** the 049 TDD writer and **not** the 047/048 harvest
writer. Re-check every claim. Labels: **FACT**, **INFERENCE**,
**HYPOTHESIS**, **DECISION**.

## Ask

Independent adversarial review of three questions:

**(a)** Reusable evaluator, tests, and 049 RED+GREEN evidence.

**(b)** Raw 047 byte identity and strict INVALID-as-recorded status.

**(c)** Whether a **distinct** amended-classification record may
validate the existing `nix_exit=0` realization of
`/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14`
**without rebuild**.

Do **not** mark Goal 0020 complete. Do **not** claim AC6. Do **not**
edit files. Do **not** create the amended classification. Do **not**
edit `docs/progress`. Return a structured verdict only.

## Hard forbids (this review and any later work it authorizes)

Must remain **false**:

- raw 047 edits (including `outcome.json`, `supervise_nix_build.py`,
  `reattach_supervise.py`, harvest blobs)
- `nix-build` / `nix build` / `--rebuild`
- same-drv `--check`
- push / force-push
- AC6
- history rewrite / reset / rebase of `master`
- wiring `nix_realization_evaluate` into raw 047 supervisors
- treating raw `outcome.json` `success=true` / `path_info_ok=true`

## Governing

1. `Agents.md` Rule 14; INV-TEST-001 / INV-TEST-002 / INV-TEST-003
2. `docs/operations/RESOURCE-BUDGETS.md`
3. `goals/0020-native-ghc-reproducible-oracle-provenance.md`
4. Sibling-supervisor/control correction (non-operator). **Operator
   authority is absent.** Raw 047 JSON fields `success`,
   `path_info_ok`, and `valid_realization` are JSON `false` — that is
   a **FACT** from `outcome.json` bytes, not an operator override.
   Preserve `outcome.json`. Do not rewrite those fields to `true`.
   Do not call raw 047 SUCCESS. 048 `valid_realization=true` is a
   prior harvest-review classification, not operator authority.
   The reviewer must decide amended-classification permission from
   repository facts and invariants (INV-TEST-001/002/003), not from
   any attributed operator override. Discard any verdict that relied
   on false Operator attribution in an earlier TASK.md draft.
5. Production `path_info_ok` must call configured/default store
   directly, exactly `['nix','path-info',EXPECTED]`. Do not probe
   `--store local` first or fall back. Keep `--store local` only in
   `legacy_path_info_ok` characterization.

## Subject (uncommitted; HEAD `a685b12`)

| Path | Coordinator-claimed SHA-256 (recompute) |
| --- | --- |
| `scripts/nix_realization_evaluate.py` | `032b759ff1defe516726ea93e9efaa08d3f211e33e2afa649e9051caf192cbb2` |
| `tests/provenance/test_nix_path_info_store_local_049000Z.py` | `f3efd12062f5f2a1491a2410f5522e64db5c40d535e677c0ddae130cf8241cad` |
| `Makefile` (diff vs HEAD) | `11c0a6af22eed3cf300d5c0ddb323feb91691d1b993158abd9b46013348f28d9` |
| 049 `red-unittest.log` | `4882018b08bdd6d1c224a0df56fc7ebaf2b7db424a8e21c99e9f0dbe132b3bf4` |
| 049 `green-unittest.log` (frozen 19-test GREEN; **do not overwrite**) | `3facdb15fd10b315edea4eaede1c9cb11d2b6440d132c5b7d53b960909cc7699` |
| 049 `green-unittest-nix-develop-19-rerun.log` (exact-command corroboration) | `d81b83b244e1707100b8340a39a2e073c3748911f69e2d27dfee2a27ab99201a` |
| 049 `preserved-nix_realization_evaluate.py` | `89cda90452b84c604127fdbed90e65f737fd75669997c7b29cd7fdd18e1b8f6d` |
| 047 `outcome.json` | `e5c696007d3e5934563f42910005571222e892644dc2d719b86a2110dc94f253` |
| 047 `supervise_nix_build.py` | `157df7eb64868b85b21bae2afc078df376a9a297048572ce3feb698a618d57dd` |
| 047 `reattach_supervise.py` | `b76a24e63ab1f16ac6698d2c048826e14460b85275c7e089fc46392f91ebb3de` |
| `docs/progress/index.html` (HEAD, **must stay unmodified this review**) | `d22c1933fca250e1ce861601fb08c17cc33ffa71f4fade85f74e64a204cde617` |

049 dir:
`oracle/0001/evidence/2026-09-01T049000Z-0020-rev49-o3-f1-path-info-evaluator-tdd/`

047 dir:
`oracle/0001/evidence/2026-09-01T047000Z-0020-rev49-o3-f1-first-realization-standing-auth-package/`

048 (prior harvest review; classified `valid_realization=true`;
that is **not** operator authority; reviewer re-decides from facts):
`oracle/0001/evidence/2026-09-01T048000Z-0020-rev49-o3-f1-first-realization-harvest-review/`

## Required independent checks

1. `git rev-parse HEAD` is `a685b12f054880185816d12296399200f311d092`.
2. Recompute SHA-256 of the three raw 047 execution files; match pins.
3. Parse 047 `outcome.json`: `path_info_ok` is JSON `false`, `success`
   is JSON `false`, `valid_realization` is JSON `false`, `nix_exit` is
   `0`, `bin_ghc_ok` is `true`, stderr contains `Permission denied`.
4. 047 supervisors do not contain `nix_realization_evaluate`.
5. `git diff` for 047 package vs HEAD is empty.
6. `docs/progress/index.html` vs HEAD is empty (unmodified).
7. Read production `path_info_ok`: argv is exactly
   `["nix","path-info",expected_out]`; no `--store local`; no call to
   `legacy_path_info_ok`; exception fail-closed.
8. `legacy_path_info_ok` is exclusive `--store local`.
9. Production evaluator SHA ≠ preserved fallback SHA `89cda904…`.
10. 049 `red-unittest.log` SHA matches; contains
    `ModuleNotFoundError: No module named 'nix_realization_evaluate'`
    and `FAILED (errors=4)` — genuine RED before the module existed.
    Do not overwrite it.
11. Confirm frozen GREEN artifact `049/green-unittest.log` SHA-256
    `3facdb15fd10b315edea4eaede1c9cb11d2b6440d132c5b7d53b960909cc7699`
    (`Ran 19 tests` / `OK`). **Do not overwrite it.** Independently
    re-run the suite (no nix-build). A sibling-supervisor 12-test
    `timeout 120 nix develop -c python3 -m unittest …` corroboration
    is a **separate** earlier-suite record, not the frozen GREEN.
12. Optional read-only: `nix path-info` of EXPECTED out **without**
    `--store local` and **without** `nix-build`/`--check`/`--rebuild`.
    If you query, record argv exactly.
13. **Classify two gaps before any accept** (do not fix them in this
    review; see `FINDINGS-REQUIRED.md`):
    (1) `test_047_outcome_json_remains_invalid_as_recorded` lacks
    `raw["valid_realization"] is False`; also
    `raw["bin_ghc_ok"] is True` if that field is used as an amended
    fact. Do not edit raw 047.
    (2) `MakefileWiringTests` only checks two substrings; exact
    parse must later prove `nix-realization-evaluate-check` is a
    prerequisite of `check`.
    Characterization is **after** this review. If hashes then change,
    record errata and require post-fix read-only closure before
    integration. Do not accept 050 as integration-complete while
    these gaps remain unclassified or unfixed.
14. Docs facts (do not edit HTML): last tag `review-596`, commits
    since review `28`, gate not due, describe
    `review-596-28-ga685b12` via `scripts/review_status.py` and
    `git describe --tags --match 'review-*'`. Qualify/remove stale
    “261 technical commits through c7abca0”; never guess 261.

## Question (c) criteria

A later distinct amended-classification record is permitted only if
you independently find that:

- raw 047 remains INVALID as recorded and stays byte-identical;
- the existing out is the bound NEW out `frvy7jwa…` of drv `q4gx04np…`
  at semantic `7edd4e1` / helper `92511ff4…`;
- `nix_exit=0`, `bin/ghc` present, harvest daemon path-info/hash are
  corroboration — **not** a rewrite of `outcome.json`;
- INV-TEST-001/003 are not violated (no oracle/threshold weaken; no
  silent correction of the raw record);
- first realization ≠ AC6; 34+88 remain uncovered;
- same-drv `--check` stays a separate later clearance.

If permitted, name the **exact** later wording allowed for
`docs/progress` (coordinator wording candidate only, **not**
operator-authorized, not pre-authorized:
“nix exit 0; daemon-backed corrected harvest valid”). If you reject
that wording, say so. Decide from repository facts/invariants.

If you REJECT (c), still decide (a) and (b) separately.

## Report schema

Return **one** JSON object in the final message (and a short prose
summary). Required keys:

```
kind, not_an_oracle, goal_id, revision, review_id, reviewer,
subject_head, author, verdict,
evaluator_accepted, tests_accepted, red_record_accepted, green_accepted,
raw_047_byte_identity_ok, raw_047_invalid_as_recorded,
amended_classification_record_permitted,
docs_progress_update_permitted, serial_gates_after_accept_permitted,
permitted_progress_wording_or_null,
raw_047_edits_permitted, wiring_evaluator_into_047_permitted,
rule14_permitted, build_permitted, retry_permitted,
first_realization_permitted, same_drv_check_permitted,
ac6, push, history_rewrite_permitted, root_frontier_closed,
explicit_noncoverage, independent_checks, commands, unittest,
p0, p1, p2, blockers, did_not_* flags, recorded_at_utc
```

`verdict` ∈ {`ACCEPT`,`ACCEPT-WITH-ERRATA`,`REJECT`}.

Also required in the JSON:

```
gap_1_valid_realization_assert (severity, blocks_c, notes),
gap_2_makefile_prereq_parse (severity, blocks_c, notes),
characterization_after_review_required,
post_fix_hash_closure_required,
docs_review_window ({last_tag, commits_since, gate_due, describe})
```

Do **not** emit a clean ACCEPT that ignores the two gaps. Prefer
`ACCEPT-WITH-ERRATA` if (a)/(b)/(c) otherwise hold, with the gaps as
errata and characterization/post-fix closure required. Do not
integrate.

You do not integrate. You do not mark yourself the completion of
Goal 0020. Coordinator records your report after inspecting it.
