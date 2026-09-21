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

## Next (TO-2)

Replace the 8079 per-pair `git merge-base --is-ancestor` subprocesses with one `git rev-list --parents` ancestry map; keep failures / uncounted / counts identical; wall << 1500 s.
