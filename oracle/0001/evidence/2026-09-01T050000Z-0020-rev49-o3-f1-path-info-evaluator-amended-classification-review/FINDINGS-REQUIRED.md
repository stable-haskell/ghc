<!-- SPDX-License-Identifier: Apache-2.0 -->
# Required independent findings (classify before any 050 accept)

Coordinator request. Treat as untrusted; re-check in the tree.
Do **not** edit tests in this review. Characterization is **after**
review. Do **not** edit raw 047. Do **not** edit `docs/progress`.

## Gap 1 — raw 047 invalid-as-recorded test is incomplete

FACT: `tests/provenance/test_nix_path_info_store_local_049000Z.py`
`test_047_outcome_json_remains_invalid_as_recorded` asserts:

- `raw["path_info_ok"] is False`
- `raw["success"] is False`
- `raw["nix_exit"] == 0`
- `"Permission denied"` in `path_info_stderr`

It does **not** assert `raw["valid_realization"] is False`.

FACT: 047 `outcome.json` has `"valid_realization": false` and
`"bin_ghc_ok": true` (parse with `json.load`).

If a later distinct amended-classification record uses `bin_ghc_ok`
as a corroborating fact, the characterization test must also assert
`raw["bin_ghc_ok"] is True` without rewriting the raw file.

Classify this gap (severity + whether it blocks (c)). Do not add the
assert in this review.

## Gap 2 — Makefile wiring test is substring-only

FACT: `MakefileWiringTests.test_check_runs_this_suite` only
`assertIn("nix-realization-evaluate-check", text)` and
`assertIn("tests.provenance.test_nix_path_info_store_local_049000Z", text)`
on the whole Makefile.

Separated substrings can pass without `nix-realization-evaluate-check`
being a prerequisite of `check`.

After review, add exact parsing/assertion that
`nix-realization-evaluate-check` is among the `check:` prerequisites
(comment-stripped RHS split), so a later recipe-only or help-text
mention cannot pass.

Classify this gap. Do not add the parser in this review.

## Hash / integration rule

If those characterization edits change test/Makefile hashes after
this review, record **errata** and require a **post-fix read-only
closure** before integration. Do not treat this 050 pass as
integration-complete if characterization is still pending.

## Docs reconciliation (facts only; do not edit HTML this review)

Established project methods:

- `python3 scripts/review_status.py`
- `git describe --tags --match 'review-*'`
- 50-commit gate reviews historically also record
  `git rev-list --count HEAD`

Authoritative **current** values (recompute):

- last review tag: `review-596`
- commits since review: `28`
- review gate: **not due**
- describe: `review-596-28-ga685b12`

HTML text “261 technical commits” / “Through `c7abca0`” is **stale**.
Do **not** guess a replacement “technical” count. When docs are later
updated (only after ACCEPT + characterization + post-fix closure),
either use the established review-status/describe values or
remove/qualify the 261 clause. Never invent 261’s original method.

`git rev-list --count HEAD` at `a685b12` is a FACT only if you
recompute it. Do not substitute a guessed number for 261.

## Hard forbids (unchanged)

No raw 047 edits, nix-build, same-drv `--check`, AC6, reset/rewrite,
or push.
