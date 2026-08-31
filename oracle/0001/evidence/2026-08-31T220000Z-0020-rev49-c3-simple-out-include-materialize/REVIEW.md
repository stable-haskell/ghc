<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review request — 220000Z simple `$out/include` materialize

## Scope

Production diff:
- `nix/optp_out_stable.py` (`_is_simple_out_include_suffix` + materialize on rewrite)
- `tests/provenance/test_optp_simple_out_include_materialize_210000Z.py`
- `Makefile` (wire test)
- this evidence package + `docs/progress/index.html`

Parent: `f8516e9` (210000Z lever package).

## Ask

ACCEPT / ACCEPT-WITH-ERRATA / REJECT for the minimal production fix only.
Keep `build_permitted` / `retry_permitted` / `rule14_permitted` / `push` /
`ac6` false unless explicitly justified.

## Review status

**ACCEPT-WITH-ERRATA** — `review.json` recorded.
Production diff is the 210000Z F2-authorized minimal fix (exact `$out/include`
via existing `materialize_include_tree`; Rev44 `foo/include` bound preserved).
`commit_production_fix_permitted=true` for helper + test + Makefile wire +
this evidence + progress index.
`build_permitted` / `retry_permitted` / `rule14_permitted` / `push` / `ac6`
remain **false**. Errata F1 dirty-tree gates closed by green
`post-review-*-FINAL.log`; F2–F4 remain (package-db open; no Rule-14/AC6).
