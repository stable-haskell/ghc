# Minimum implementation proposal (probe slice rev2)

**Permitted only after adversarial review.** No execution until `probe_execution_permitted: true` **and** P1-03 stimulus pin closed.

## New symbols (future)

| Symbol | Module | Role |
|--------|--------|------|
| `load_probe_contract` | `scripts/d9c_live_attribution_probe.py` | Parse `probe-contract.json` v2 |
| `preflight_probe_output_absent` | same | Fail-closed: prove drv output not in store |
| `preflight_probe_launch` | same | Closure/offline/AUTHORIZED/output-absent |
| `resolve_pinned_client_argv` | same | Substitute `@probe_drv_hash@` in exact argv |
| `classify_builder_window` | same | `no_builder_window` vs `token_association_failure` |
| `run_supervised_attribution_probe` | same | Wrap `run_supervised_d9c_check` |
| `write_attribution_probe_result` | same | Sidecar with classification fields |
| `d9c-attribution-probe-stimulus` | `nix/d9c-attribution-probe-stimulus.nix` | `sleep 45` + output file |

## Stimulus drv (normative)

```nix
# Conceptual — not implemented until authorized
runCommand "d9c-attribution-probe-stimulus" {} ''
  sleep 45
  echo probe-stimulus > $out/probe-stimulus.txt
''
```

Pin `pinned_drv_path` and `pinned_drv_token` in `probe-contract.json` after flake eval.

## Preflight output absent

1. `nix-store -q --outputs "$drv"` → out path
2. If `nix path-info "$out"` succeeds → **HOLD_OUTPUT_PRESENT**
3. If path resolution fails → **HOLD_PREFLIGHT_INCONCLUSIVE**
4. Else record `output_absent_proven: true` in preflight artifact

## Out of scope

- Rev47 `native-ghc.nix` recipe
- `d9c_launch_contract.py` full launch
- Changes to existing `test_d9c_bounded_sampler_design.py` methods

## Design tests

- `tests/provenance/test_d9c_live_attribution_probe_design.py` — original 9 methods (unchanged)
- `tests/provenance/test_d9c_live_attribution_probe_stimulus_design.py` — rev2 stimulus/preflight/caps (new)

## Wiring

```text
preflight_probe_output_absent → preflight_probe_launch →
run_supervised_d9c_check(exact argv, drv_token, wall=no_output=180) →
classify_builder_window → write attribution-probe-result.json
```
