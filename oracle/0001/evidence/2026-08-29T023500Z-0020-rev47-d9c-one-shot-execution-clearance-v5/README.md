# 2026-08-29T023500Z-0020-rev47-d9c-one-shot-execution-clearance-v5

Fresh deny-only one-shot clearance package for the corrected `.drv^out` surface after
boundary+harness correction `758d2f5`.

- `client_argv_exact` ends with `/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv^out`
- `live_probe_permitted` / `clearance_granted` / `launchable` false until independent ACCEPT
- Do **not** reuse `2026-08-29T014500Z-0020-rev47-d9c-one-shot-execution-clearance-v5` for live execution
- `014500Z` remains the immutable accepted boundary-correction package
- `2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5` capture+diagnosis remain immutable

## Post-capture (2026-08-29)

- One rule-14 attempt consumed: `attribution-probe-result.json` outcome `probe-refused` / `attribution-refused` (`token_association_failure`, `pid_reuse_detected`); client ~4.8s; `.drv^out` installable; out path remained absent.
- Deny restored; AUTHORIZED removed; `attempt-consumed.json` + `supervised-capture-outcome.json`.
- Serial post-capture gates: check `024832Z` EXIT 0; ready `025218Z` EXIT 0 (numeric harness). Manifest-lag check `024707Z` invalidated.
- Same-package retry forbidden.
