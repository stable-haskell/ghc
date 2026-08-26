# D9c bounded sampler + comm normalization design

Design-and-failing-tests from baseline `3e6bbb4`. **No implementation.**

## Red evidence (reconciled 102500Z)

| | Value |
|---|-------|
| Command | `PYTHONDONTWRITEBYTECODE=1 python3 -m unittest tests.provenance.test_d9c_bounded_sampler_design -v` |
| Exit status | **1** |
| Test methods | 36 (all red) |
| Runner events | **12 failures + 24 errors** |

Prior summary recorded 11+25 before `test_sampler_detects_uid_identity_mismatch_refused` gained an upfront `hasattr` guard (one error → one failure). See `consistency-review.json`.

Artifacts: `red-test-output.txt` (includes `exit_code=1` footer), `red-test-summary.json`.

## Adversarial review

- `101800Z` (`review-101800Z.json`): bounded impl permitted; complete-tree coverage adequate; launch forbidden.
- `102500Z` (`consistency-review.json`): red evidence reconciled with final test file.

## Hard false

implementation / launch / live proof / build / commit / retry / wire20
