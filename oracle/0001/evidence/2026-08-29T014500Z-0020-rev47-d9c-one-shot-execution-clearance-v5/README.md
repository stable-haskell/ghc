# 2026-08-29T014500Z-0020-rev47-d9c-one-shot-execution-clearance-v5

Deny-only append-only successor after consumed `2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5` bare-`.drv` fast exit.

- `client_argv_exact` ends with `/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv^out`
- `live_probe_permitted` / `clearance_granted` / `launchable` false
- No AUTHORIZED; no live until fix ACCEPT then a later clearance
- `2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5` capture facts and diagnosis remain immutable
- Regression: `invalidated-package-make-check-20260829T014325Z-resolve-output-selector.log` (CHECK:2, errors=20) preserved after output-selector was wrongly placed in generic `resolve_pinned_client_argv`; enforcement belongs on schema-6 AUTHORIZED preflight / pre-Popen only
- Harness defect: `invalidated-package-make-check-20260829T015900Z-harness-marker-literal-exit.*` and `invalidated-package-make-ready-20260829T020316Z-harness-marker-literal-exit.*` preserve green underlying logs with void sidecars (`check_exit=CHECK_EXIT` / `ready_exit=READY_EXIT` from `rg -n`+`cut -d: -f2`); not usable as gates. Fixed by `scripts/d9c_serial_gate_harness.py` (numeric exit only).
