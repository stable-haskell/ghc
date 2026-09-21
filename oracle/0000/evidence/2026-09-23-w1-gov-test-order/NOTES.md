<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.GOV-TO TO-1 — instrumented `order_report` baseline on master `d026d413`

**Host tip:** `d026d413` (worktree `jvm-ghc-wt-w1-gov-test-order`, branch `agent/grok/w1-gov-test-order`).  
**Command:** `ORDER_REPORT_TIMING=1 python3` invoking `tests.goal0005.test_order.order_report(ROOT)`.  
**Artifacts:** `baseline-timing.stderr`, `baseline-report.json`.

## Timing (FACTS, VERIFIED-BY-EXECUTION)

| Phase | Seconds |
|---|---|
| wall_total | 525.886 |
| commits_since_freeze | 116.123 |
| walk_oracle / path_at (236 calls) | 45.965 / 45.915 |
| merge_base known-loop | 360.751 |
| merge_base uncounted-loop | 3.044 |
| merge_base total (8079 subprocesses) | 363.484 |
| counted_summary | ~0 |
| `/usr/bin/time` real / user / sys | 528.19 / 106.47 / 122.76 |

Progress lines every 500 `git merge-base --is-ancestor` calls are in `baseline-timing.stderr`.

## Result fields (unchanged rule)

```json
{"failures": [], "uncounted": ["N02Lambda","N02Partial","N02RecursiveApply","N02Stored","N10StaleConstructor","N10StaleType","P10LocalRefLoop"], "counted_positive": 68, "counted_negative": 31}
```

Matches the post-hoc reviewer's fast-path counts (P68 / N31 / uncounted 7 / failures []).

## Instrumentation

Env flag `ORDER_REPORT_TIMING=1` prints phase timings and merge-base call counts on stderr. Default unit tests do not set the flag.

## TO-2 — ancestry map (FACTS, VERIFIED-BY-EXECUTION)

One `git rev-list --parents HEAD` builds the parent map; 8079 ancestry queries are answered in-process (same predicate as `merge-base --is-ancestor`).

| Phase | Before (TO-1) | After (TO-2) |
|---|---|---|
| wall_total_s | 525.886 | 34.235 |
| ancestry / merge-base hot path | 363.484 s (8079 subprocesses) | ancestry_map 0.037 s + queries 0.041 s (8079 in-memory) |
| commits_since_freeze_s | 116.123 | 21.369 |
| walk / path_at | 45.965 | 12.783 |

Artifacts: `after-fix-timing.stderr`, `after-fix-report.json`.  
Report fields **byte-identical** to baseline for `failures` / `uncounted` / `counted_positive` / `counted_negative`.  
`python -m unittest discover -s tests/goal0005 -p test_order.py -v` → **7/7 OK** (64.367 s including the repository test).
