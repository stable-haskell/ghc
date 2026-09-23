<!-- SPDX-License-Identifier: Apache-2.0 -->
# Identity re-capture report (threaded)

**Method:** `scripts/run_conformance.py --check-native` after wiring `-threaded`
into `native_capture`. Compares freshly built+run stdout/status to frozen
`expected/` without writing. Adapter oracle trees remain protected (no
re-freeze). Any DIFFERENT would be a finding; none observed.

| Corpus | Cases | Levels | Expected files | Same | Different | Findings |
|--------|------:|-------:|---------------:|-----:|----------:|----------|
| `conformance/exception` | 4 | 2 | 8 | 8 | 0 | none |
| adapter `strict` (oracle/0005) | 69 | 2 | 138 | 138 | 0 | none |
| adapter `laziness` (oracle/0006) | 102 | 2 | 204 | 204 | 0 | none |
| adapter `stack` (oracle/0007) | 80 | 2 | 160 | 160 | 0 | none |
| **Total** | **255** | | **510** | **510** | **0** | **none** |

Logs:

- `identity-exception.log` (exit 0)
- `identity-adapters.log` (exit 0; 502 `: same` lines)

`conformance/harness/ValuePrint` has no `expected/` yet — not in this identity pass.

## Refuse tests (module gate)

`python3 -m unittest tests.conformance.test_harness` — 38 OK (1 skipped).
New `RtsFlavourTests`:

- default `rts` is `threaded`
- non-threaded `rts` refused at validate and at capture
- `runtime_flags` parse for later BoundThread*/RegisterDelay
- transcript records `rts` + `runtime_flags`; build argv contains `-threaded`
