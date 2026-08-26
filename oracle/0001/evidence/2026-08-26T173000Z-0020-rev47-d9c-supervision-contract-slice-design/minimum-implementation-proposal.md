# Minimum implementation proposal (wiring slice — not authorized)

## Red acceptance tests (must pass without weakening)

| Test | Current stub gap |
|------|------------------|
| `test_run_supervised_d9c_uses_complete_tree_for_process_cap` | `D9C_PROCESS_CAP_METRIC = "client_pgid_only"` |
| `test_run_supervised_d9c_check_wires_complete_tree_process_cap` | no `process_cap_metric` passed to poll loop |
| `test_run_supervised_d9c_default_no_output_is_1200` | `effective_d9c_no_output_seconds()` returns 3600 |
| `test_pre_launch_manifest_uses_schema_required_name` | writes `manifest.sha256.json` |
| `test_pre_launch_fail_closed_on_missing_required_artifact` | `fail_closed=False` |

## Wiring plan (bounded slice)

### `effective_d9c_no_output_seconds`

Return `d9c_caps_from_schema().no_output_seconds` (1200) when omitted; validate on all paths.

### `run_supervised_d9c_check`

- Inject ps sampler into poll loop calling `observe_nix_build_tree(client_pid, rows, drv_token=…)`.
- Process cap uses `peak_nproc_complete_tree`; on `REFUSED`/`UNAVAILABLE`/`ERROR` → structured stop.
- Pass `process_cap_metric="complete_tree"` (test hook) or set `D9C_PROCESS_CAP_METRIC = "complete_tree"`.
- Cancellation via existing `terminate_process_group(client_pgid)` only.

### `preserve_pre_launch_first_pass`

- Call `copy_allowlisted_paths(..., manifest_name=PRE_LAUNCH_MANIFEST_NAME, fail_closed=True)`.
- Map schema `required_pre_launch_artifacts` to first-out relative paths.

## Explicitly deferred

- Darwin `lstart` identity re-verify (065000Z held).
- RSS/disk caps, network preflight, argv launcher.
