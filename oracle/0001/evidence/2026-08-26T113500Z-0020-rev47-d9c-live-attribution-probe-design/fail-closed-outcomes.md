# Probe fail-closed outcomes

| outcome | meaning |
|---------|---------|
| `probe-success` | P1-06 success criteria met; live association validated during stimulus window |
| `no-builder-window` | Client exited or build completed before observable poll window (`builder_window_classification`) |
| `token-association-failure` | Polls while alive but daemon/token/attribution failed |
| `probe-unavailable` | Attribution unavailable entire run with window observed |
| `probe-refused` | Ambiguity, decoy, PID reuse, or identity drift during probe |
| `probe-error` | Parse/OSError/incomplete bounded sample |
| `preflight-hold` | AUTHORIZED absent |
| `preflight-output-present-hold` | Probe output already in store; cached run would falsify stimulus |
| `preflight-inconclusive-hold` | Output absence cannot be proven |
| `supervisor-stop` | wall/no-output/log/process cap |
| `builder-failure` | Nix/builder exit unrelated to attribution |
| `network-preflight-failure` | Closed closure or offline denial not satisfied |

Launch, Rev47 build, retry, and wire20 remain **forbidden** regardless of probe outcome.
