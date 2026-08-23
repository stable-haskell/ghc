<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture supervision adversarial review (108000Z)

Fresh read-only operations/correctness adversarial review of the aborted
107000Z H2010 probe+shadow-rel diagnostic capture (`e7c20a7`).

**Subject:** supervision failure abort — not a capture semantic outcome.

## Verdict summary

| Question | Answer |
|----------|--------|
| Capture retry blocked until supervisor fixed? | **YES** — `may_retry_capture=false` until `supervise_nix_build.py` delegates to `scripts/agent_supervisor.run_supervised`, descendant reap matches `agent_supervisor` class, and `tests/foundation/test_evidence_supervise_no_output.py` passes |
| Semantic wire blocked? | **YES** — `may_wire_semantic=false`; H2010 ord=1 gate unnamed (`h2010_falsifier_evaluated=false`); 106000Z chain unchanged |
| Critical/high evidence integrity defects? | **NO** — 107000Z artifacts, hashes, and diagnosis are internally consistent and correctly classify supervision vs semantics |

## Evidence reviewed

- `oracle/0001/evidence/2026-08-23T107000Z-…/diagnosis.md`
- `measurements.json`, `abort-record.md`, `orphan-cleanup.md`
- Attempt 1: supervisor python 31207, nix child 31218 (wrapper header logs 31218)
- Attempt 2 unauthorized: supervisor 47855, nix child 47861
- `supervise_nix_build.py` (`d604afa5…`), `wrapper.attempt1.log`, `nix-build.attempt1.log`
- Live recipe vs `prev_*` (restored)
- `scripts/agent_supervisor.py`
- `tests/foundation/test_evidence_supervise_no_output.py` (fails on current 107000Z script)

## MAY (retry, only after supervisor fix)

- One new supervised NEW-drv `.#native-ghc-capture-cabal-syntax-h2010` under 106000Z diagnostic scope (helper `594d9b63…`, probe+shadow-rel+V2 capture env, resume `pxnbg7z82…`, no `--rebuild`)
- Operator `AUTHORIZED` in a **new** evidence slice (not silent resume)
- Supervision via non-blocking poll (`run_supervised` or equivalent) with verified descendant reap

## MUST NOT

See `report.json` `must_not`.
