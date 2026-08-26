# D9c live Darwin attribution probe design (113500Z rev2)

Design-and-failing-tests from baseline `d29d8f0`. Closes **P1-06 planning gap only** — **`D9C-IMPL-P1-06` remains open** (blocks launch).

## Red evidence (expected failing-first)

| | Value |
|---|-------|
| Command | `PYTHONDONTWRITEBYTECODE=1 python3 -m unittest tests.provenance.test_d9c_live_attribution_probe_design tests.provenance.test_d9c_live_attribution_probe_stimulus_design -v` |
| Exit status | **1** |
| Original design | **9** methods (**7** pass, **2** errors) |
| Stimulus design | **10** methods (**8** pass, **2** errors) |
| **Combined** | **19** methods (**15** pass, **4** errors) |
| Capture | `set -o pipefail`; recorded `exit_code=1` |

Cap assertions in original file corrected operator-approved: **180/180** (not 1200/900).

Artifacts: `red-test-output.txt`, `red-test-summary.json`.

## Finding IDs (rev2)

| ID | Severity | Status |
|----|----------|--------|
| D9C-PROBE-P1-01 | P1 | planning_closed |
| D9C-PROBE-P1-02 | P1 | open_blocks_execution |
| D9C-PROBE-P1-03 | P1 | open_blocks_execution |
| D9C-PROBE-P2-01 | P2 | accepted_residual |

**Not closed:** `D9C-IMPL-P1-06` (193000Z launch blocker).

## Hash manifest

Authoritative set **excludes** `SHA256SUMS` and `artifact-hashes.json`.

## Reviews

- `review.json`: probe design permitted; execution forbidden; planning gap closed; P1-06 open.
- `commit-consistency-review.json`: design commit gate.

## Hard false

implementation / execution / launch / live proof / Rev47 build / probe run / retry / wire20
