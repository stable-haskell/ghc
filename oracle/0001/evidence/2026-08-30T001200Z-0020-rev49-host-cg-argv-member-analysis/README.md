# 001200Z — Host CG live argv vs residual flag hashes

Read-only. No build. No code change.

## Verdict

**Exact causal member: not named.**

Host harvest from `3h1j8bps…` maps to the D12 tuple (`-I`/outdir → includePaths;
`-optP` → `opt_P_signature`; `picPOpts` absent). Host flag hash on this out is a
**fourth** distinct value `e1be0f64…` (ABI still `9917dcef…`). Build remains
`f2e34e3e…` across all four outs.

## Remaining gap

`cross_realization_host_componentsgraph_live_argv_comparison` — one host live
argv cannot disambiguate which D12 member (if any) differs among
`b43d8aa3` / `13aa0237` / `b839a31c` / `e1be0f64`.

See `analysis.json`.
