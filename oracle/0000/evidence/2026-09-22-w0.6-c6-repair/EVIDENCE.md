<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.6 C6-1..C6-5 repair evidence

Branch: `agent/grok/w0.6-conformance`
Parent tip (partial C6-2): `72102315`
Independent review (committed unchanged aside from this sibling note):
`oracle/0000/evidence/2026-09-22-w0.6-independent-review/REVIEW.md`

## Must-precede items

| ID | Status | Evidence |
|----|--------|----------|
| C6-1 | done | `cmd_capture` calls `validate_cases` before mkdir/write; `test_capture_refuses_unobservable_and_writes_nothing` |
| C6-2 | done | Output-centric `observes`; comment strip; `bottom`/`stack`/`partial`/`lazy` refused until output patterns defined; capture re-checks captured bytes |
| C6-3 | done | Importer denominator = `all.T` entries; `admitted=0` with pipeline reason; separate refused/compile_fail/run_diff/pass; `--emit` refused |
| C6-4 | deferred to W0.3 | `conformance-check` already recorded in `coord/W0.3-OBLIGATION-N10-1-bench-gate.md` addendum; Makefile not edited here |
| C6-5 | done | `--validate` returns 1 on zero cases; `test_validate_zero_cases_returns_one` |

## Follow-ups landed on this tip

- Transcript written before expected file (atomic temp+rename); transcript fields include `command`, `exit_code`, `oracle_manifest_sha256`
- Census prefers `*.jstg` when present; else non-Main Haskell (Main only for single-module)
- Hand-rolled TOML parser removed; `tomllib` required (Python ≥3.11 / nix)
- `--check-native` name; `--check` kept as deprecated alias (native oracle only, no JVM)

## Commands

```text
python3 -m unittest discover -s tests/conformance -v
# Ran 29 tests, OK (skipped=1 when GHC_JVM_SRC unset)
python3 scripts/run_conformance.py --validate --features harness
# validated 1 cases
python3 scripts/run_conformance.py --validate --features nosuchfeature
# REFUSED: no cases discovered → exit 1
```
