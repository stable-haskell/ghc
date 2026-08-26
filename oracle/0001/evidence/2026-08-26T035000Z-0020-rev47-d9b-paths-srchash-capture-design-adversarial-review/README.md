# 035000Z — D9b Paths src-hash capture design+tests adversarial review

## Scope

Design+tests only for 034000Z-authorized D9b instrumentation. No oracle build, no realization, no commit, no push, no Wire20.

## Deliverables reviewed

| Path | Role |
|------|------|
| `nix/paths_srchash_capture.py` | Opt-in protocol + `apply_downsweep_capture_hook` |
| `tests/provenance/test_paths_srchash_capture_d9b_034000Z.py` | Failing-first then green characterization (13 tests) |
| `…/diagnostics-d9b/d10-wrapper-paths-census.json` | Optional D10 read-only wrapper census |

## Verdict

- **d9b_design_tests_accepted:** true
- **launch_permitted_now:** false
- **fix / retry / wire20:** false

See `review.json`, `findings.json`, and `launch-contract.md`.

## 041000Z addendum

RG48-P1-01 closed: typed-lambda `SomeException` pattern replaced by named let-bound handler (`ignorePathsSrcHashCaptureExc :: Control.Exception.SomeException -> IO ()`). No new LANGUAGE pragma. Characterization: `test_hook_exception_handler_avoids_scoped_type_variables`. See `addendum-041000Z-rg48-p1-remediation.json`.

## Test evidence

`python3 -m unittest tests.provenance.test_paths_srchash_capture_d9b_034000Z` → OK (14).
