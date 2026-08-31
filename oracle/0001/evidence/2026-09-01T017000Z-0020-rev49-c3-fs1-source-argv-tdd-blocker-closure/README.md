<!-- SPDX-License-Identifier: Apache-2.0 -->
# 017000Z — FS1 TDD blocker closure

Closes `016000Z` TDD blockers without production edit.

## Preferred minimal edit (for review only)

**Option (a):** relative basename + `exec_cwd` = module directory, surviving both
absolutize sites. See `design.json` / `conclusion.json`.

## Evidence

- `controls/cabal-find-module-*.log` + `cabal-find-module-summary.json`
- `controls/parent-dual-absolutize-probe.json` (parent `46397aa` fails FS1 at all sites)
- Tests: `tests/provenance/test_optp_fs1_source_argv_tdd_017000Z.py`
- Makefile: `native-ghc-recipe` (column 0)

## Permissions

`implementation_permitted=false` until fresh review.
